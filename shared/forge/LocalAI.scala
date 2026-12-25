package forge

import com.google.gson.{JsonObject, JsonArray, JsonParser}
import java.net.{HttpURLConnection, Proxy, URI}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.CompletableFuture
import java.util.prefs.Preferences
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}
import scala.util.control.NonFatal

trait AiRequest:
  def result: CompletableFuture[CliResult]
  def cancel(): Unit

case class LocalModel(name: String, base: String, model: String):
  def validate(): Unit =
    require(name.nonEmpty && name.length <= 48 && !CliKind.values.exists(_.displayName.equalsIgnoreCase(name)), "Choose a unique profile name")
    require(model.nonEmpty && model.length <= 512,"Enter a model ID")
    LocalAI.url(base,"models")

object LocalAI:
  val qwen = LocalModel("Qwen 4","http://127.0.0.1:8080/v1","unsloth/Qwen4-35B-A3B-GGUF:UD-IQ4_XS")
  def load(p: Preferences): Vector[LocalModel] =
    if p.getInt("count",-1) < 0 then Vector(qwen)
    else Vector.tabulate(p.getInt("count",0))(i => LocalModel(p.get("name"+i,""),p.get("base"+i,""),p.get("id"+i,"")))
  def save(p: Preferences, models: Vector[LocalModel]): Unit =
    models.foreach(_.validate())
    models.zipWithIndex.foreach { case (m,i) =>
      p.put("name"+i,m.name)
      p.put("base"+i,m.base)
      p.put("id"+i,m.model)
    }
    (models.size until p.getInt("count",0)).foreach(i => List("name","base","id").foreach(k => p.remove(k+i)))
    p.putInt("count",models.size)
    p.flush()

  def url(base: String, path: String): URI =
    val uri = URI.create(base.trim.stripSuffix("/") + "/" + path)
    require(Set("http","https").contains(uri.getScheme) && Set("localhost","127.0.0.1","[::1]").contains(uri.getHost)
      && uri.getUserInfo == null && uri.getQuery == null && uri.getFragment == null && base.length < 1024,
      "Use a local URL such as http://127.0.0.1:8080/v1")
    uri
  private def request(uri: URI, body: Option[String], register: HttpURLConnection => Unit): JsonObject =
    val c = uri.toURL.openConnection(Proxy.NO_PROXY).asInstanceOf[HttpURLConnection]
    register(c)
    try
      c.setInstanceFollowRedirects(false)
      c.setConnectTimeout(3500)
      c.setReadTimeout(if body.isEmpty then 7000 else 180000)
      c.setRequestProperty("Accept","application/json")
      body.foreach { text =>
        c.setRequestMethod("POST")
        c.setDoOutput(true)
        c.setRequestProperty("Content-Type","application/json; charset=utf-8")
        val bytes = text.getBytes(UTF_8)
        c.setFixedLengthStreamingMode(bytes.length)
        Using.resource(c.getOutputStream)(_.write(bytes))
      }
      val status = c.getResponseCode
      if status < 200 || status >= 300 then
        throw java.io.IOException("HTTP " + status + " · Check the server, base URL and model ID.")
      val data = Using.resource(c.getInputStream)(_.readNBytes(4194305))
      require(data.length <= 4194304,"Server response too large")
      JsonParser.parseString(new String(data,UTF_8)).getAsJsonObject
    catch case _: java.net.ConnectException => throw java.io.IOException("Local server unavailable at " + uri.getAuthority + ". Start it and check the port.")
    finally c.disconnect()
  def models(base: String): Vector[String] =
    request(url(base,"models"),None,_ => ()).getAsJsonArray("data").iterator().asScala
      .map(_.getAsJsonObject.get("id").getAsString).toVector.distinct
  def content(data: JsonObject): String =
    val text = Try(data.getAsJsonArray("choices").get(0).getAsJsonObject.getAsJsonObject("message").get("content").getAsString.trim).getOrElse("")
    require(text.nonEmpty,"Expected a chat completion with message.content")
    text

  def prompt(profile: LocalModel, text: String): AiRequest = new AiRequest:
    @volatile private var connection: HttpURLConnection = null
    @volatile private var stopped = false
    val result = CompletableFuture[CliResult]()
    Thread.ofVirtual().start(() =>
      try
        val payload = JsonObject()
        payload.addProperty("model",profile.model)
        payload.addProperty("stream",false)
        val msg = JsonObject()
        msg.addProperty("role","user")
        msg.addProperty("content",text)
        val messages = JsonArray()
        messages.add(msg)
        payload.add("messages",messages)
        val data = request(url(profile.base,"chat/completions"),Some(payload.toString), c =>
          connection = c
          if stopped then throw java.io.IOException("Cancelled")
        )
        result.complete(CliResult(0,content(data),"",false,false))
      catch case NonFatal(e) => result.completeExceptionally(e)
      ()
    )
    def cancel(): Unit =
      stopped = true
      result.complete(CliResult(-1,"","",false,true))
      Thread.ofVirtual().start(() => if connection != null then connection.disconnect())

