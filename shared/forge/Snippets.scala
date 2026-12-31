package forge

/** A place in a snippet that the user fills in. */
case class SnippetField(name: String, value: String)
object SnippetField:
  def valid(name: String): Boolean = name.matches("[A-Za-z_][A-Za-z0-9_]*") && name != "END"

/** A snippet ready to insert: the text with first values, and where its fields are. */
case class SnippetText(text: String, places: Vector[SnippetPlace], end: Int)
case class SnippetPlace(name: String, start: Int, end: Int):
  def length: Int = end - start

object SnippetText:
  private val mark = "\\$([A-Za-z_][A-Za-z0-9_]*)?\\$".r

  /** `$$` is one dollar sign. A name that is no field stays as it was written. `indent` is added to every line but the
    * first.
    */
  def apply(text: String, fields: Vector[SnippetField], indent: String = ""): SnippetText =
    val values = fields.map(field => field.name -> field.value).toMap
    val source = text.replace("\r\n", "\n").replace("\n", "\n" + indent)
    val result = StringBuilder()
    val places = Vector.newBuilder[SnippetPlace]
    var end = Option.empty[Int]
    var last = 0
    mark.findAllMatchIn(source).foreach { found =>
      result ++= source.substring(last, found.start)
      last = found.end
      Option(found.group(1)) match
        case None                                => result += '$'
        case Some("END")                         => if end.isEmpty then end = Some(result.length)
        case Some(name) if values.contains(name) =>
          val start = result.length
          result ++= values(name)
          places += SnippetPlace(name, start, result.length)
        case Some(_) => result ++= found.matched
    }
    result ++= source.substring(last)
    SnippetText(result.toString, places.result(), end.getOrElse(result.length))

/** Walks through the fields of an inserted snippet. It follows every change of the text and knows nothing of the
  * editor.
  */
final class SnippetSession(at: Int, snippet: SnippetText, order: Vector[String]):
  private var places = snippet.places.map(place => place.copy(start = place.start + at, end = place.end + at))
  private var end = snippet.end + at
  private val names = order.filter(name => places.exists(_.name == name))
  private var index = 0

  def current: Option[SnippetPlace] = names.lift(index).flatMap(name => places.find(_.name == name))
  def finish: Int = end

  /** False when the change is outside the field, so the walk is over. */
  def changed(position: Int, removed: Int, inserted: Int): Boolean = current.exists { active =>
    val inside = position >= active.start && position + removed <= active.end
    if inside then
      val by = inserted - removed
      places = places.map(place =>
        if place eq active then place.copy(end = place.end + by)
        else if place.start >= active.end then place.copy(start = place.start + by, end = place.end + by)
        else place
      )
      if end >= active.end then end += by
    inside
  }

  /** The other places of this field, from the last to the first, so that each replacement leaves the rest where they
    * are.
    */
  def mirrors: Vector[SnippetPlace] = current.toVector.flatMap(active =>
    places.filter(place => place.name == active.name && !(place eq active))
  ).sortBy(-_.start)

  /** One of the mirrors got a new text of this length. */
  def mirrored(place: SnippetPlace, length: Int): Unit =
    val by = length - place.length
    places = places.map(other =>
      if other.name == place.name && other.start == place.start then other.copy(end = other.end + by)
      else if other.start >= place.end then other.copy(start = other.start + by, end = other.end + by)
      else other
    )
    if end >= place.end then end += by

  /** False after the last field: then the cursor belongs to `finish`. */
  def move(forward: Boolean): Boolean =
    val next = index + (if forward then 1 else -1)
    if next < 0 then true
    else
      index = next
      names.isDefinedAt(index)
