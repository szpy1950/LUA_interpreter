// Created with the assisstance from Claude AI


import java.io.File
import scala.io.Source

/**
 * Coverage runner for testing against the official Lua 5.4.8 test suite.
 * Categorizes test results based on the error hierarchy.
 */
object CoverageRunner {

  // Result categories (prefixed to avoid collision with error types)
  sealed trait TestResult
  case object ResultSuccess extends TestResult
  case class ResultParseError(msg: String) extends TestResult
  case class ResultNotImplemented(feature: String) extends TestResult
  case class ResultRuntimeError(msg: String) extends TestResult

  case class TestOutcome(file: String, result: TestResult)

  def main(args: Array[String]): Unit = {
    val testDir = if (args.nonEmpty) args(0) else "official_tests/lua-5.4.8-tests"
    val dir = new File(testDir)

    if (!dir.exists() || !dir.isDirectory) {
      println(s"Directory not found: $testDir")
      System.exit(1)
    }

    val luaFiles = dir.listFiles().filter(_.getName.endsWith(".lua")).sortBy(_.getName)
    println(s"Found ${luaFiles.length} Lua test files in $testDir\n")

    val results = luaFiles.map(f => TestOutcome(f.getName, runTest(f)))

    // Print results
    printResults(results.toList)
  }

  def runTest(file: File): TestResult = {
    try {
      val source = Source.fromFile(file)
      val code = source.mkString
      source.close()

      // Phase 1: Parse
      val parser = Parser()
      val ast = parser.parse(code)

      // Phase 2: Execute
      val env = Eval.makeGlobalEnv()
      Eval.execBlock(ast.block, env)

      ResultSuccess
    } catch {
      // Tokenizer errors
      case e: TokenizerError => ResultParseError(e.getMessage)

      // Parser errors
      case e: UnexpectedToken => ResultParseError(e.getMessage)
      case e: UnexpectedEndOfInput => ResultParseError(e.getMessage)
      case e: InvalidSyntax => ResultParseError(e.getMessage)

      // Not implemented features
      case e: NotImplemented => ResultNotImplemented(e.feature)
      case e: NotAFunction => ResultNotImplemented("missing builtin/function")

      // Runtime errors
      case e: NotATable => ResultRuntimeError(e.getMessage)
      case e: TypeError => ResultRuntimeError(e.getMessage)
      case e: ArithmeticError => ResultRuntimeError(e.getMessage)
      case e: ComparisonError => ResultRuntimeError(e.getMessage)
      case e: UserError => ResultRuntimeError(e.getMessage)

      // Other exceptions
      case e: Exception => ResultRuntimeError(e.getClass.getSimpleName + ": " + e.getMessage)
    }
  }

  def printResults(results: List[TestOutcome]): Unit = {
    val successCount = results.count(_.result == ResultSuccess)
    val parseErrorCount = results.count(_.result.isInstanceOf[ResultParseError])
    val notImplCount = results.count(_.result.isInstanceOf[ResultNotImplemented])
    val runtimeCount = results.count(_.result.isInstanceOf[ResultRuntimeError])
    val total = results.length

    println("=" * 80)
    println("COVERAGE REPORT")
    println("=" * 80)
    println()

    // Summary table
    println(f"${"Category"}%-25s ${"Count"}%8s ${"Percentage"}%12s")
    println("-" * 45)
    println(f"${"SUCCESS"}%-25s $successCount%8d ${percentage(successCount, total)}%12s")
    println(f"${"PARSE_ERROR"}%-25s $parseErrorCount%8d ${percentage(parseErrorCount, total)}%12s")
    println(f"${"NOT_IMPLEMENTED"}%-25s $notImplCount%8d ${percentage(notImplCount, total)}%12s")
    println(f"${"RUNTIME_ERROR"}%-25s $runtimeCount%8d ${percentage(runtimeCount, total)}%12s")
    println("-" * 45)
    println(f"${"TOTAL"}%-25s $total%8d ${"100.0%"}%12s")
    println()

    // Detailed results by category
    println("=" * 80)
    println("DETAILED RESULTS")
    println("=" * 80)

    if (successCount > 0) {
      println("\n[SUCCESS]")
      results.filter(_.result == ResultSuccess).foreach(r => println(s"  ${r.file}"))
    }

    if (parseErrorCount > 0) {
      println("\n[PARSE_ERROR]")
      results.collect { case TestOutcome(f, ResultParseError(msg)) => (f, msg) }
        .foreach { case (f, msg) => println(s"  $f: ${truncate(msg, 60)}") }
    }

    if (notImplCount > 0) {
      println("\n[NOT_IMPLEMENTED]")
      results.collect { case TestOutcome(f, ResultNotImplemented(feature)) => (f, feature) }
        .foreach { case (f, feature) => println(s"  $f: $feature") }
    }

    if (runtimeCount > 0) {
      println("\n[RUNTIME_ERROR]")
      results.collect { case TestOutcome(f, ResultRuntimeError(msg)) => (f, msg) }
        .foreach { case (f, msg) => println(s"  $f: ${truncate(msg, 60)}") }
    }

    // Feature breakdown for NOT_IMPLEMENTED
    println("\n" + "=" * 80)
    println("NOT_IMPLEMENTED BREAKDOWN")
    println("=" * 80)
    val notImplFeatures = results.collect { case TestOutcome(_, ResultNotImplemented(f)) => f }
    notImplFeatures.groupBy(identity).toList.sortBy(-_._2.length).foreach {
      case (feature, occurrences) => println(f"  ${occurrences.length}%3d x $feature")
    }
  }

  def percentage(count: Int, total: Int): String = {
    if (total == 0) "0.0%"
    else f"${count * 100.0 / total}%.1f%%"
  }

  def truncate(s: String, maxLen: Int): String = {
    val cleaned = s.replace("\n", " ").trim
    if (cleaned.length <= maxLen) cleaned
    else cleaned.take(maxLen - 3) + "..."
  }
}