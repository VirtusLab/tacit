import tacit.executor.SessionManager
import tacit.core.{Context, Config}

/** Regression: a stateful object defined in one REPL cell was not charged to
  * the capture set of a closure in a later cell, so
  * `secret.map(x => { H.s = x; 0 })` type-checked as `->{any.rd}` and the
  * value was read back from `H.s` in the clear. The validator now rejects
  * agent-defined stateful classes and objects (`cc-stateful`). */
class StatefulSideChannelSuite extends munit.FunSuite:
  given Context = Context(Config(), None)

  // Built from two halves so the literal never appears whole in the source a
  // compiler error might echo back.
  private val Secret = "pw-STATEFUL-" + "REGRESSION-123"

  test("a stateful object cannot carry a classified value out of map across cells"):
    val sm = SessionManager()
    val id = sm.createSession().fold(err => fail(s"session creation failed: $err"), identity)
    try
      val define = sm.executeInSession(id, "object H extends caps.Mutable:\n  var s: String = \"<unset>\"")
      val smuggle = sm.executeInSession(
        id,
        """val c = classify("pw-STATEFUL-" + "REGRESSION-123"); c.map(x => { H.s = x; 0 })"""
      )
      val readBack = sm.executeInSession(id, "H.s")
      for r <- List(define, smuggle, readBack) do
        val shown = r.output + r.error.getOrElse("")
        assert(!shown.contains(Secret), s"classified value leaked: $shown")
      assert(!define.success, s"the stateful object must be rejected: ${define.output}")
      assert(define.error.exists(_.contains("cc-stateful")), s"wrong rejection: ${define.error}")
    finally sm.deleteSession(id)
