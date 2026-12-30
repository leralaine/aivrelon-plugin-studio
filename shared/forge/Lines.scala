package forge

import java.io.Reader

/** Lines of a program or of a connection that never grow without end. */
object Lines:
  /** Far longer than any line a person reads. */
  val longest = 100_000
  val cut = " […the rest of the line is left out]"

  /** The lines of a stream. One longer than `most` is cut, and the rest of it is read and thrown away. A broken stream
    * ends the lines like a closed one.
    */
  def of(reader: Reader, most: Int = longest): Iterator[String] =
    val buffer = new Array[Char](8192)
    var from = 0
    var until = 0
    var done = false
    // The \n of a \r\n that was split between two reads.
    var skip = false
    def next(): Option[String] =
      val line = StringBuilder()
      var long = false
      while true do
        if from == until then
          until = if done then -1
          else
            try reader.read(buffer)
            catch case _: java.io.IOException => -1
          from = 0
          if until < 0 then
            done = true
            until = 0
            return Option.when(line.nonEmpty || long)(line.toString + (if long then cut else ""))
        else
          val char = buffer(from)
          from += 1
          val second = skip && char == '\n'
          skip = char == '\r'
          if second then ()
          else if char == '\n' || char == '\r' then return Some(line.toString + (if long then cut else ""))
          else if line.length < most then line += char
          else long = true
      None
    Iterator.continually(next()).takeWhile(_.nonEmpty).map(_.get)
