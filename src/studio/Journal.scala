package studio

import com.google.gson.{JsonObject, JsonParser}
import scala.collection.mutable
import scala.util.Try

/** What an AI says while it works, turned into short lines for the person. `heard` comes from other threads. */
final class Journal(name: String, sent: Int, now: () => Long = () => System.currentTimeMillis()):
  private val begun = now()
  private var last = begun
  private var reported = begun
  private var characters = 0L
  private val pending = Vector(new StringBuilder, new StringBuilder)
  private val answer = new StringBuilder
  private var named = 0
  private val lines = mutable.Queue(f"Sent $sent%,d characters to $name. Waiting for the answer.")

  private def say(line: String): Unit = lines.enqueue(line.take(300))
  if name == "Kimi" then say("Kimi sends its answer in one piece, so nothing is received until it has finished.")

  def heard(chunk: String, error: Boolean): Unit = synchronized {
    last = now()
    val buffer = pending(if error then 1 else 0)
    buffer ++= chunk
    var end = buffer.indexOf("\n")
    while end >= 0 do
      line(buffer.substring(0, end).trim, error)
      buffer.delete(0, end + 1)
      end = buffer.indexOf("\n")
  }

  private def line(text: String, error: Boolean): Unit =
    // Claude and Kimi speak JSON, one step per line; Codex speaks plain text.
    Option.when(text.startsWith("{"))(Try(JsonParser.parseString(text).getAsJsonObject).toOption).flatten match
      case Some(json) => step(json)
      case None =>
        if text.startsWith("ERROR") || text.toLowerCase.startsWith("warning") then say(text)
        else if !error then words(text + "\n")

  private def step(json: JsonObject): Unit =
    def text(of: JsonObject, key: String) = Try(of.get(key).getAsString).toOption
    text(json, "type") match
      case Some("stream_event") => Try(json.getAsJsonObject("event").getAsJsonObject("delta")).toOption.flatMap(text(_, "text")).foreach(words)
      case Some("system") if text(json, "subtype").contains("api_retry") =>
        say(s"The service did not answer (${text(json, "error").getOrElse("error")}). Trying again, ${text(json, "attempt").getOrElse("?")} of ${text(json, "max_retries").getOrElse("?")}.")
      case Some(_) => ()
      case None => if text(json, "role").contains("assistant") then text(json, "content").foreach(words)

  private def words(more: String): Unit =
    characters += more.length
    if answer.length < 4 * 1024 * 1024 then answer ++= more
    val files = "=== FILE: (.+?) ===".r.findAllMatchIn(answer).map(_.group(1)).toVector
    files.drop(named).foreach(file => say("Writing " + file))
    named = files.size

  private def time(millis: Long): String = f"${millis / 60000}%d:${millis / 1000 % 60}%02d"

  /** The heartbeat: how long it has been, what has come, and how long it has been quiet. */
  def status: String = synchronized {
    val quiet = (now() - last) / 1000
    f"$name is working · ${time(now() - begun)} · $characters%,d characters received" + (if quiet >= 10 then s" · quiet for ${time(quiet * 1000)}" else "")
  }

  /** The lines not shown yet. Every half a minute one says that the work goes on. */
  def take(): Vector[String] = synchronized {
    if now() - reported >= 30000 then
      reported = now()
      say(status)
    val result = lines.toVector
    lines.clear()
    result
  }
