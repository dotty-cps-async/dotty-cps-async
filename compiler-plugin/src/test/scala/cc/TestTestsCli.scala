package cc

import org.junit.Test
import org.junit.Assert.*

/** Reproductions from `tests-cli/` which are run on CI, see [[TestsCli]]. */
class TestTestsCli {

  @Test def directiveValues(): Unit = {
    assertEquals(List("-Wunused:all", "-Werror"), TestsCli.directiveValues("-Wunused:all -Werror"))
    assertEquals(List("-Wunused:imports,privates", "-Werror"), TestsCli.directiveValues("\"-Wunused:imports,privates\" -Werror"))
    assertEquals(List("-Wconf:msg=unused import:s"), TestsCli.directiveValues("\"-Wconf:msg=unused import:s\""))
    assertEquals(List("-Xa", "-Xb"), TestsCli.directiveValues("\"-Xa\", \"-Xb\""))
  }

  @Test def harnessFormats(): Unit = {
    val c = TestsCli.readCase("t2026_11_12_harness_formats")
    assertEquals(List("-Wunused:imports,privates", "-Werror"), c.options)
    assertEquals(Some("example.probe"), c.mainClass)
    TestsCli.check("t2026_11_12_harness_formats", usePlugin = false, expectedOutput = Some("ok\n"))
  }

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/143
  val unusedContextParam = "t2026_11_11_unused_context_param"

  @Test def unusedContextParamMacro(): Unit =
    TestsCli.check(unusedContextParam, usePlugin = false, expectedOutput = Some("List(2, 2, 4, 4)\n"))

  @Test def unusedContextParamPlugin(): Unit =
    TestsCli.check(unusedContextParam, usePlugin = true, expectedOutput = Some("List(2, 2, 4, 4)\n"))

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/148
  val unusedPatvars = "t2026_11_11_unused_patvars"

  @Test def unusedPatvarsMacro(): Unit =
    TestsCli.check(unusedPatvars, usePlugin = false, expectedOutput = Some("List(3, 3, 4, 2, -1, 14)\n"))

  @Test def unusedPatvarsPlugin(): Unit =
    TestsCli.check(unusedPatvars, usePlugin = true, expectedOutput = Some("List(3, 3, 4, 2, -1, 14)\n"))

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/153
  val asyncPfRebind = "t2026_11_12_async_pf_rebind"

  @Test def asyncPfRebindMacro(): Unit =
    TestsCli.check(asyncPfRebind, usePlugin = false, expectedOutput = Some("List(6, 4, 3, 2, 21, 3, 1)\n"))

  @Test def asyncPfRebindPlugin(): Unit =
    TestsCli.check(asyncPfRebind, usePlugin = true, expectedOutput = Some("List(6, 4, 3, 2, 21, 3, 1)\n"))

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/170
  val argBinding = "t2026_11_16_arg_binding"

  @Test def argBindingMacro(): Unit =
    TestsCli.check(argBinding, usePlugin = false, expectedOutput = Some("List(34, 56, 17, 18, 19, 6, x002, 23, 45, 10, 7)\n"))

  @Test def argBindingPlugin(): Unit =
    TestsCli.check(argBinding, usePlugin = true, expectedOutput = Some("List(34, 56, 17, 18, 19, 6, x002, 23, 45, 10, 7)\n"))

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/183
  val splicedSeq = "t2026_12_06_spliced_seq"

  @Test def splicedSeqMacro(): Unit =
    TestsCli.check(splicedSeq, usePlugin = false, expectedOutput = Some("Ok\n"))

  @Test def splicedSeqPlugin(): Unit =
    TestsCli.check(splicedSeq, usePlugin = true, expectedOutput = Some("Ok\n"))

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/167
  val literalWiden = "t2026_12_06_literal_widen"

  @Test def literalWidenMacro(): Unit =
    TestsCli.check(literalWiden, usePlugin = false, expectedOutput = Some("Ok\n"))

  @Test def literalWidenPlugin(): Unit =
    TestsCli.check(literalWiden, usePlugin = true, expectedOutput = Some("Ok\n"))

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/191
  val inlineLambdaResult = "t2026_12_07_inline_lambda_result"

  @Test def inlineLambdaResultMacro(): Unit =
    TestsCli.check(inlineLambdaResult, usePlugin = false, expectedOutput = Some("List(6, 6, List(4, 5), 10, 4)\n"))

  @Test def inlineLambdaResultPlugin(): Unit =
    TestsCli.check(inlineLambdaResult, usePlugin = true, expectedOutput = Some("List(6, 6, List(4, 5), 10, 4)\n"))

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/201
  val awaitSingletonInvariant = "t2026_12_07_await_singleton_invariant"

  @Test def awaitSingletonInvariantMacro(): Unit =
    TestsCli.check(awaitSingletonInvariant, usePlugin = false, expectedOutput = Some("Ok\n"))

  @Test def awaitSingletonInvariantPlugin(): Unit =
    TestsCli.check(awaitSingletonInvariant, usePlugin = true, expectedOutput = Some("Ok\n"))

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/200
  val ifMatchLiteral = "t2026_12_08_if_match_literal"

  @Test def ifMatchLiteralMacro(): Unit =
    TestsCli.check(ifMatchLiteral, usePlugin = false, expectedOutput = Some("Ok\n"))

  @Test def ifMatchLiteralPlugin(): Unit =
    TestsCli.check(ifMatchLiteral, usePlugin = true, expectedOutput = Some("Ok\n"))

  // https://github.com/dotty-cps-async/dotty-cps-async/issues/229
  val inlineUnusedAsyncArg = "t2026_12_11_inline_unused_async_arg"

  @Test def inlineUnusedAsyncArgMacro(): Unit =
    TestsCli.check(inlineUnusedAsyncArg, usePlugin = false, expectedOutput = Some("List(1, 2, 3, 41, 5)\n"))

  @Test def inlineUnusedAsyncArgPlugin(): Unit =
    TestsCli.check(inlineUnusedAsyncArg, usePlugin = true, expectedOutput = Some("List(1, 2, 3, 41, 5)\n"))

}
