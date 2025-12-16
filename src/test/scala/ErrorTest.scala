/**
 * SPDX-License-Identifier: MIT
 * Created with the assistance from Claude AI
*/

import org.scalatest.funsuite.AnyFunSuite
import scala.collection.mutable

/**
 * Tests for error handling - verifies that errors are thrown correctly.
 * These tests improve branch coverage by testing error paths.
 */
class ErrorTest extends AnyFunSuite {

  // Helper to run Lua code through the full pipeline
  def runLua(code: String): Unit = {
    val parser = new Parser()
    val ast = parser.parse(code)
    val env = Eval.makeGlobalEnv()
    Eval.execBlock(ast.block, env)
  }

  // ==========================================================================
  // TOKENIZER ERRORS
  // ==========================================================================

  test("TokenizerError: unexpected character throws") {
    val tokenizer = new Tokenizer("@")
    assertThrows[TokenizerError] {
      tokenizer.getNextToken()
    }
  }

  test("TokenizerError: backtick throws") {
    val tokenizer = new Tokenizer("`")
    assertThrows[TokenizerError] {
      tokenizer.getNextToken()
    }
  }

  test("TokenizerError: dollar sign throws") {
    val tokenizer = new Tokenizer("$")
    assertThrows[TokenizerError] {
      tokenizer.getNextToken()
    }
  }

  // ==========================================================================
  // PARSER ERRORS
  // ==========================================================================

  test("UnexpectedEndOfInput: unclosed if") {
    assertThrows[UnexpectedEndOfInput] {
      val parser = new Parser()
      parser.parse("if true then")
    }
  }

  test("UnexpectedEndOfInput: unclosed function") {
    assertThrows[UnexpectedEndOfInput] {
      val parser = new Parser()
      parser.parse("function foo()")
    }
  }

  test("UnexpectedEndOfInput: unclosed while") {
    assertThrows[UnexpectedEndOfInput] {
      val parser = new Parser()
      parser.parse("while true do")
    }
  }

  test("UnexpectedToken: comma at statement level") {
    assertThrows[UnexpectedToken] {
      val parser = new Parser()
      parser.parse("foo(), bar = 1, 2")
    }
  }

  // ==========================================================================
  // EVAL ERRORS - NotAFunction
  // ==========================================================================

  test("NotAFunction: call number") {
    assertThrows[NotAFunction] {
      runLua("x = 5\nx()")
    }
  }

  test("NotAFunction: call string") {
    assertThrows[NotAFunction] {
      runLua("x = 'hello'\nx()")
    }
  }

  test("NotAFunction: call nil") {
    assertThrows[NotAFunction] {
      runLua("x = nil\nx()")
    }
  }

  test("NotAFunction: call boolean") {
    assertThrows[NotAFunction] {
      runLua("x = true\nx()")
    }
  }

  // ==========================================================================
  // EVAL ERRORS - NotATable
  // ==========================================================================

  test("NotATable: index assign to number") {
    assertThrows[NotATable] {
      runLua("x = 5\nx[1] = 2")
    }
  }

  test("NotATable: dot assign to number") {
    assertThrows[NotATable] {
      runLua("x = 5\nx.foo = 2")
    }
  }

  test("NotATable: index assign to string") {
    assertThrows[NotATable] {
      runLua("x = 'hello'\nx[1] = 2")
    }
  }

  // ==========================================================================
  // EVAL ERRORS - TypeError
  // ==========================================================================

  test("TypeError: add string to number") {
    assertThrows[TypeError] {
      runLua("x = 'abc' + 1")
    }
  }

  test("TypeError: subtract from string") {
    assertThrows[TypeError] {
      runLua("x = 'abc' - 1")
    }
  }

  test("TypeError: multiply string") {
    assertThrows[TypeError] {
      runLua("x = 'abc' * 2")
    }
  }

  test("TypeError: negate string") {
    assertThrows[TypeError] {
      runLua("x = -'hello'")
    }
  }

  test("TypeError: length of number") {
    assertThrows[TypeError] {
      runLua("x = #5")
    }
  }

  test("TypeError: length of boolean") {
    assertThrows[TypeError] {
      runLua("x = #true")
    }
  }

  test("TypeError: concatenate nil") {
    assertThrows[TypeError] {
      runLua("x = 'hello' .. nil")
    }
  }

  test("TypeError: toNum with non-numeric string") {
    assertThrows[TypeError] {
      Eval.toNum(LuaStr("not a number"))
    }
  }

  test("TypeError: toNum with nil") {
    assertThrows[TypeError] {
      Eval.toNum(LuaNil)
    }
  }

  test("TypeError: toNum with boolean") {
    assertThrows[TypeError] {
      Eval.toNum(LuaBool(true))
    }
  }

  test("TypeError: toStr with nil") {
    assertThrows[TypeError] {
      Eval.toStr(LuaNil)
    }
  }

  test("TypeError: toStr with boolean") {
    assertThrows[TypeError] {
      Eval.toStr(LuaBool(false))
    }
  }

  // ==========================================================================
  // EVAL ERRORS - ComparisonError
  // ==========================================================================

  test("ComparisonError: compare number to string") {
    assertThrows[ComparisonError] {
      runLua("x = 5 < 'hello'")
    }
  }

  test("ComparisonError: compare string to number") {
    assertThrows[ComparisonError] {
      runLua("x = 'hello' > 5")
    }
  }

  test("ComparisonError: compare number to nil") {
    assertThrows[ComparisonError] {
      Eval.compare(LuaNum(5), LuaNil)
    }
  }

  test("ComparisonError: compare table to number") {
    assertThrows[ComparisonError] {
      Eval.compare(LuaTable(mutable.Map()), LuaNum(1))
    }
  }

  // ==========================================================================
  // EVAL ERRORS - NotImplemented
  // ==========================================================================

  test("NotImplemented: goto statement") {
    assertThrows[NotImplemented] {
      runLua("goto myLabel")
    }
  }

  test("NotImplemented: label statement") {
    assertThrows[NotImplemented] {
      runLua("::myLabel::")
    }
  }

  // ==========================================================================
  // EVAL ERRORS - UserError
  // ==========================================================================

  test("UserError: error() function") {
    assertThrows[UserError] {
      runLua("error('something went wrong')")
    }
  }

  test("UserError: error() with no message") {
    assertThrows[UserError] {
      runLua("error()")
    }
  }

  // ==========================================================================
  // EVAL ERRORS - ArithmeticError
  // ==========================================================================

  test("ArithmeticError: unknown unary operator") {
    assertThrows[ArithmeticError] {
      Eval.evalUnop("??", LuaNum(5))
    }
  }

  // ==========================================================================
  // ADDITIONAL COVERAGE TESTS
  // ==========================================================================

  test("evalUnop: bitwise not on string (via arithmetic coercion)") {
    // Bitwise not converts string to number first
    val result = Eval.evalUnop("~", LuaStr("15"))
    assert(result == LuaNum(-16))
  }

  test("setVar: IndexVar with table works") {
    val env = new Env(mutable.Map(), None)
    val table = LuaTable(mutable.Map[LuaVal, LuaVal]())
    env.define("t", table)
    Eval.execStat(AssignStat(List(IndexVar(VarExp(NameVar("t")), Numeral("1"))), List(Numeral("42"))), env)
    assert(table.map(LuaNum(1)) == LuaNum(42))
  }

  test("setVar: DotVar with table works") {
    val env = new Env(mutable.Map(), None)
    val table = LuaTable(mutable.Map[LuaVal, LuaVal]())
    env.define("t", table)
    Eval.execStat(AssignStat(List(DotVar(VarExp(NameVar("t")), "foo")), List(Numeral("99"))), env)
    assert(table.map(LuaStr("foo")) == LuaNum(99))
  }

  test("evalVar: IndexVar on non-table returns nil") {
    val env = new Env(mutable.Map("x" -> LuaNum(5)), None)
    val result = Eval.evalVar(IndexVar(VarExp(NameVar("x")), Numeral("1")), env)
    assert(result == LuaNil)
  }

  test("evalVar: DotVar on non-table returns nil") {
    val env = new Env(mutable.Map("x" -> LuaNum(5)), None)
    val result = Eval.evalVar(DotVar(VarExp(NameVar("x")), "foo"), env)
    assert(result == LuaNil)
  }

  test("LuaFunc show returns function") {
    val func = LuaFunc(List(), false, Block(List(), None), new Env(mutable.Map(), None))
    assert(func.show == "function")
  }

  test("LuaBuiltin show returns function") {
    val builtin = LuaBuiltin("test", _ => List())
    assert(builtin.show == "function")
  }

  test("LuaNum show: negative zero displays correctly") {
    assert(LuaNum(-0.0).show == "0" || LuaNum(-0.0).show == "-0.0" || LuaNum(-0.0).show == "0.0")
  }

  test("LuaNum show: large integer displays without decimal") {
    assert(LuaNum(1000000).show == "1000000")
  }
}