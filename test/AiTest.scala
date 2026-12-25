package studio

import com.google.gson.JsonParser
import com.sun.net.httpserver.HttpServer
import forge.LocalAI
import java.net.InetSocketAddress
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicReference
import java.util.prefs.Preferences

class AiTest extends munit.FunSuite:
  private final class Memory extends Secrets:
    var keys = Map.empty[String, String]
    def read(address: String): Option[String] = keys.get(address)
    def write(address: String, key: String): Boolean = { keys += address -> key; true }
    def forget(address: String): Unit = keys -= address

  /** A server that wants the key `right` and remembers the last request. */
  private def served(answer: String => (Int, String))(work: (String, AtomicReference[String]) => Unit): Unit =
    val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
    server.setExecutor(java.util.concurrent.Executors.newVirtualThreadPerTaskExecutor())
    val seen = AtomicReference("")
    server.createContext("/v1/", exchange =>
      val body = String(exchange.getRequestBody.readAllBytes(), "UTF-8")
      val key = Option(exchange.getRequestHeaders.getFirst("Authorization")).getOrElse("")
      seen.set(key + "\n" + body)
      val (status, text) = if key == "Bearer right" then answer(exchange.getRequestURI.getPath) else 401 -> "{}"
      if status == 302 then exchange.getResponseHeaders.add("Location", text)
      val data = text.getBytes("UTF-8")
      exchange.sendResponseHeaders(status, data.length)
      exchange.getResponseBody.write(data)
      exchange.close())
    server.start()
    try work(s"http://127.0.0.1:${server.getAddress.getPort}/v1", seen) finally server.stop(0)
  private def outcome(ai: Ai, secrets: Secrets) =
    scala.util.Try(Ai.ask(ai, "Привет \"мир\"", secrets).fold(fail(_), _.result.get(8, TimeUnit.SECONDS))).toEither.left.map(forge.InBackground.message)

  test("A server of the person answers with its key and model") {
    served(path => 200 -> (if path.endsWith("models") then """{"data":[{"id":"small"},{"id":"large"}]}""" else """{"choices":[{"message":{"content":"Да"}}]}""")) { (base, seen) =>
      val secrets = Memory()
      secrets.write(base, "right")
      assertEquals(LocalAI.remoteModels(base, Some("right")), Vector("small", "large"))
      assertEquals(outcome(Ai.Server("Mine", base, "large"), secrets).map(_.stdout), Right("Да"))
      val Array(key, body) = seen.get.split("\n", 2): @unchecked
      assertEquals(key, "Bearer right")
      val sent = JsonParser.parseString(body).getAsJsonObject
      assertEquals(sent.get("model").getAsString, "large")
      assertEquals(sent.getAsJsonArray("messages").get(0).getAsJsonObject.get("content").getAsString, "Привет \"мир\"")
    }
  }
  test("A wrong key, a wrong model and a redirect are explained, and nothing follows the redirect") {
    val secrets = Memory()
    served(_ => 404 -> "{}") { (base, _) =>
      assert(outcome(Ai.Server("Mine", base, "x"), secrets).left.exists(_.contains("asks for a key")))
      secrets.write(base, "wrong")
      assert(outcome(Ai.Server("Mine", base, "x"), secrets).left.exists(_.contains("did not accept the key")))
      secrets.write(base, "right")
      assert(outcome(Ai.Server("Mine", base, "x"), secrets).left.exists(_.contains("model ID")))
    }
    served(_ => 200 -> """{"data":[]}""") { (other, seen) =>
      served(_ => 302 -> (other + "/chat/completions")) { (base, _) =>
        secrets.write(base, "right")
        assert(outcome(Ai.Server("Mine", base, "x"), secrets).isLeft)
        assertEquals(seen.get, "")
      }
    }
  }
  test("Stop ends the waiting at once") {
    served { _ => Thread.sleep(3000); 200 -> "{}" } { (base, _) =>
      val secrets = Memory()
      secrets.write(base, "right")
      val asked = Ai.ask(Ai.Server("Mine", base, "x"), "?", secrets).toOption.get
      Thread.sleep(200)
      asked.cancel()
      assert(asked.result.get(1, TimeUnit.SECONDS).cancelled)
    }
  }
  test("Only encrypted addresses and this computer are allowed") {
    def problem(base: String, name: String = "Mine", model: String = "m") = Ai.checked(name, base, model, Vector(Ai.Server("Old", "http://127.0.0.1:1/v1", "m")))
    for bad <- Vector("http://example.com/v1", "ftp://example.com", "https://user:pass@example.com/v1", "https://example.com/v1?a=b", "", "not an address", "http://127.0.0.1.example.com/v1") do
      assert(problem(bad).isLeft, bad)
    assert(problem("https://example.com/v1", name = "claude").left.exists(_.contains("already")))
    assert(problem("https://example.com/v1", name = "old").isLeft)
    assert(problem("https://example.com/v1", model = " ").isLeft)
    Ai.known.foreach((name, base) => assertEquals(problem(base), Right(Ai.Server("Mine", base, "m")), name))
    assertEquals(problem("https://example.com/v1/").map(_.place), Right("Mine (example.com)"))
    assertEquals(problem("http://localhost:11434/v1").map(_.place), Right("Mine on this computer"))
  }
  test("Settings keep names and addresses, never keys") {
    val prefs = Preferences.userRoot.node("test-studio-ai-" + java.util.UUID.randomUUID())
    try
      assertEquals(Ai.load(prefs), Vector.empty)
      val servers = Vector(Ai.Server("Моя \"модель\"", "https://example.com/v1", "a/b:c"))
      Ai.save(prefs, servers)
      assertEquals(Ai.load(prefs), servers)
      prefs.put("servers", "broken")
      assertEquals(Ai.load(prefs), Vector.empty)
    finally prefs.removeNode()
  }
  test("Every program says how to get it") {
    forge.CliKind.values.foreach(kind => assert(Ai.install(kind).contains("sign in"), kind))
    assert(!Secrets.valid("a b") && !Secrets.valid("a\"b") && !Secrets.valid("") && Secrets.valid("sk-proj_A1.b"))
  }
  /** Writes one entry to the real store of the system and removes it: AIVRELON_REAL_KEYS=1. */
  test("The store of the system keeps a key") {
    assume(sys.env.contains("AIVRELON_REAL_KEYS"), "Only on demand")
    val prefs = Preferences.userRoot.node("test-studio-keys-" + java.util.UUID.randomUUID())
    val address = "https://test-" + java.util.UUID.randomUUID() + ".invalid/v1"
    val secrets = Secrets.system(prefs)
    try
      assertEquals(secrets.read(address), None)
      assert(secrets.write(address, "sk-first_1"))
      assert(secrets.write(address, "sk-second.2"))
      assertEquals(Secrets.system(prefs).read(address), Some("sk-second.2"))
      assert(!prefs.keys.exists(key => prefs.get(key, "").contains("second")))
      secrets.forget(address)
      assertEquals(Secrets.system(prefs).read(address), None)
    finally
      secrets.forget(address)
      prefs.removeNode()
  }
