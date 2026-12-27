package studio

class JournalTest extends munit.FunSuite:
  test("files, retries and the heartbeat are told in plain lines") {
    var at = 0L
    val journal = Journal("Claude", 1200, () => at)
    assertEquals(journal.take().size, 1)
    journal.heard("""{"type":"system","subtype":"api_retry","attempt":1,"max_retries":10,"error":"authentication_failed"}""" + "\n", false)
    journal.heard("""{"type":"stream_event","event":{"delta":{"text":"=== FILE: plugin.json ===\n{}"}}}""" + "\n", false)
    assertEquals(journal.take(), Vector("The service did not answer (authentication_failed). Trying again, 1 of 10.", "Writing plugin.json"))
    at = 95000
    assert(journal.take().head.startsWith("Claude is working · 1:35 · "))
    assert(journal.status.endsWith("quiet for 1:35"))
  }

  test("Codex and Kimi are followed too") {
    val journal = Journal("ChatGPT", 1, () => 0)
    journal.take()
    journal.heard("thinking\nERROR: You’ve hit your usage limit.\n", true)
    journal.heard("=== FILE: main.py ===\n", false)
    journal.heard("""{"role":"assistant","content":"=== FILE: other.py ==="}""" + "\n", false)
    assertEquals(journal.take(), Vector("ERROR: You’ve hit your usage limit.", "Writing main.py", "Writing other.py"))
  }

  test("the reason of a refusal comes first") {
    val text = Ai.refusal(Ai.Program(forge.CliKind.ChatGPT), "--------\nworkdir: x\nERROR: You’ve hit your usage limit. Try again at 4:30 PM.\nERROR: You’ve hit your usage limit. Try again at 4:30 PM.")
    assertEquals(text, "ChatGPT could not answer: You’ve hit your usage limit. Try again at 4:30 PM.")
    assert(Ai.refusal(Ai.Program(forge.CliKind.Claude), "Failed to authenticate. API Error: 401 OAuth access token has expired.").contains("/login"))
  }
