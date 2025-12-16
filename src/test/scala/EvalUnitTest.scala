/**
 * SPDX-License-Identifier: MIT
 * Created with the assistance from Claude AI
 */


import org.scalatest.funsuite.AnyFunSuite
import scala.collection.mutable

/**
 * True unit tests for Eval functions.
 * Tests functions directly with LuaVal inputs, not through full pipeline.
 */
class EvalUnitTest extends AnyFunSuite {

  // ==========================================================================
  // PHASE 1: VALUE CONVERSION FUNCTIONS
  // ==========================================================================

  // --- isTruthy ---

  test("isTruthy: nil is false") {
    assert(Eval.isTruthy(LuaNil) == false)
  }

  test("isTruthy: false is false") {
    assert(Eval.isTruthy(LuaBool(false)) == false)
  }

  test("isTruthy: true is true") {
    assert(Eval.isTruthy(LuaBool(true)) == true)
  }

  test("isTruthy: zero is true") {
    assert(Eval.isTruthy(LuaNum(0)) == true)
  }

  test("isTruthy: empty string is true") {
    assert(Eval.isTruthy(LuaStr("")) == true)
  }

  test("isTruthy: table is true") {
    assert(Eval.isTruthy(LuaTable(mutable.Map())) == true)
  }

  test("isTruthy: number is true") {
    assert(Eval.isTruthy(LuaNum(42)) == true)
  }

  // --- toNum ---

  test("toNum: LuaNum passthrough") {
    assert(Eval.toNum(LuaNum(42)) == 42.0)
  }

  test("toNum: LuaNum float") {
    assert(Eval.toNum(LuaNum(3.14)) == 3.14)
  }

  test("toNum: LuaStr integer") {
    assert(Eval.toNum(LuaStr("42")) == 42.0)
  }

  test("toNum: LuaStr float") {
    assert(Eval.toNum(LuaStr("3.14")) == 3.14)
  }

  test("toNum: LuaStr invalid throws") {
    assertThrows[TypeError] {
      Eval.toNum(LuaStr("abc"))
    }
  }

  test("toNum: nil throws") {
    assertThrows[TypeError] {
      Eval.toNum(LuaNil)
    }
  }

  // --- toStr ---

  test("toStr: LuaStr passthrough") {
    assert(Eval.toStr(LuaStr("hello")) == "hello")
  }

  test("toStr: LuaNum integer") {
    assert(Eval.toStr(LuaNum(42)) == "42")
  }

  test("toStr: LuaNum float") {
    assert(Eval.toStr(LuaNum(3.14)) == "3.14")
  }

  test("toStr: nil throws") {
    assertThrows[TypeError] {
      Eval.toStr(LuaNil)
    }
  }

  // --- isEqual ---

  test("isEqual: nil == nil") {
    assert(Eval.isEqual(LuaNil, LuaNil) == true)
  }

  test("isEqual: true == true") {
    assert(Eval.isEqual(LuaBool(true), LuaBool(true)) == true)
  }

  test("isEqual: true != false") {
    assert(Eval.isEqual(LuaBool(true), LuaBool(false)) == false)
  }

  test("isEqual: 5 == 5") {
    assert(Eval.isEqual(LuaNum(5), LuaNum(5)) == true)
  }

  test("isEqual: 5 != 6") {
    assert(Eval.isEqual(LuaNum(5), LuaNum(6)) == false)
  }

  test("isEqual: string == string") {
    assert(Eval.isEqual(LuaStr("hello"), LuaStr("hello")) == true)
  }

  test("isEqual: string != string") {
    assert(Eval.isEqual(LuaStr("hello"), LuaStr("world")) == false)
  }

  test("isEqual: table reference equality same") {
    val m = mutable.Map[LuaVal, LuaVal]()
    val t = LuaTable(m)
    assert(Eval.isEqual(t, t) == true)
  }

  test("isEqual: table reference equality different") {
    val t1 = LuaTable(mutable.Map[LuaVal, LuaVal]())
    val t2 = LuaTable(mutable.Map[LuaVal, LuaVal]())
    assert(Eval.isEqual(t1, t2) == false)
  }

  test("isEqual: different types") {
    assert(Eval.isEqual(LuaNum(5), LuaStr("5")) == false)
  }

  // --- compare ---

  test("compare: numbers less") {
    assert(Eval.compare(LuaNum(3), LuaNum(5)) < 0)
  }

  test("compare: numbers equal") {
    assert(Eval.compare(LuaNum(5), LuaNum(5)) == 0)
  }

  test("compare: numbers greater") {
    assert(Eval.compare(LuaNum(7), LuaNum(5)) > 0)
  }

  test("compare: strings less") {
    assert(Eval.compare(LuaStr("abc"), LuaStr("abd")) < 0)
  }

  test("compare: strings equal") {
    assert(Eval.compare(LuaStr("abc"), LuaStr("abc")) == 0)
  }

  test("compare: strings greater") {
    assert(Eval.compare(LuaStr("b"), LuaStr("a")) > 0)
  }

  test("compare: mixed types throws") {
    assertThrows[ComparisonError] {
      Eval.compare(LuaNum(5), LuaStr("5"))
    }
  }

  // --- LuaVal.show ---

  test("show: nil") {
    assert(LuaNil.show == "nil")
  }

  test("show: true") {
    assert(LuaBool(true).show == "true")
  }

  test("show: false") {
    assert(LuaBool(false).show == "false")
  }

  test("show: integer displays without decimal") {
    assert(LuaNum(42).show == "42")
  }

  test("show: float displays with decimal") {
    assert(LuaNum(3.14).show == "3.14")
  }

  test("show: string") {
    assert(LuaStr("hello").show == "hello")
  }

  test("show: table") {
    assert(LuaTable(mutable.Map()).show == "table")
  }

  // ==========================================================================
  // PHASE 2: OPERATOR FUNCTIONS
  // ==========================================================================

  // --- evalUnop: negation ---

  test("unop: negate positive") {
    assert(Eval.evalUnop("-", LuaNum(5)) == LuaNum(-5))
  }

  test("unop: negate negative") {
    assert(Eval.evalUnop("-", LuaNum(-3)) == LuaNum(3))
  }

  test("unop: negate zero") {
    assert(Eval.evalUnop("-", LuaNum(0)) == LuaNum(0))
  }

  // --- evalUnop: not ---

  test("unop: not true") {
    assert(Eval.evalUnop("not", LuaBool(true)) == LuaBool(false))
  }

  test("unop: not false") {
    assert(Eval.evalUnop("not", LuaBool(false)) == LuaBool(true))
  }

  test("unop: not nil") {
    assert(Eval.evalUnop("not", LuaNil) == LuaBool(true))
  }

  test("unop: not number") {
    assert(Eval.evalUnop("not", LuaNum(0)) == LuaBool(false))
  }

  // --- evalUnop: length ---

  test("unop: string length") {
    assert(Eval.evalUnop("#", LuaStr("hello")) == LuaNum(5))
  }

  test("unop: empty string length") {
    assert(Eval.evalUnop("#", LuaStr("")) == LuaNum(0))
  }

  test("unop: table length sequential") {
    val m = mutable.Map[LuaVal, LuaVal](
      LuaNum(1) -> LuaStr("a"),
      LuaNum(2) -> LuaStr("b"),
      LuaNum(3) -> LuaStr("c")
    )
    assert(Eval.evalUnop("#", LuaTable(m)) == LuaNum(3))
  }

  test("unop: table length empty") {
    assert(Eval.evalUnop("#", LuaTable(mutable.Map())) == LuaNum(0))
  }

  test("unop: table length non-sequential") {
    val m = mutable.Map[LuaVal, LuaVal](
      LuaNum(1) -> LuaStr("a"),
      LuaNum(3) -> LuaStr("c")  // gap at 2
    )
    assert(Eval.evalUnop("#", LuaTable(m)) == LuaNum(1))
  }

  // --- evalUnop: bitwise not ---

  test("unop: bitwise not zero") {
    assert(Eval.evalUnop("~", LuaNum(0)) == LuaNum(-1))
  }

  test("unop: bitwise not") {
    assert(Eval.evalUnop("~", LuaNum(15)) == LuaNum(-16))
  }

  // --- evalBinop: arithmetic (need env for evalBinop) ---

  def emptyEnv: Env = new Env(mutable.Map(), None)

  def num(n: Double): Exp = Numeral(n.toString)
  def str(s: String): Exp = LiteralString(s)

  test("binop: addition") {
    val result = Eval.evalBinop(num(3), "+", num(5), emptyEnv)
    assert(result == LuaNum(8))
  }

  test("binop: subtraction") {
    val result = Eval.evalBinop(num(10), "-", num(3), emptyEnv)
    assert(result == LuaNum(7))
  }

  test("binop: multiplication") {
    val result = Eval.evalBinop(num(4), "*", num(5), emptyEnv)
    assert(result == LuaNum(20))
  }

  test("binop: division") {
    val result = Eval.evalBinop(num(15), "/", num(3), emptyEnv)
    assert(result == LuaNum(5))
  }

  test("binop: floor division") {
    val result = Eval.evalBinop(num(7), "//", num(3), emptyEnv)
    assert(result == LuaNum(2))
  }

  test("binop: floor division negative") {
    val result = Eval.evalBinop(num(-7), "//", num(3), emptyEnv)
    assert(result == LuaNum(-3))
  }

  test("binop: modulo") {
    val result = Eval.evalBinop(num(7), "%", num(3), emptyEnv)
    assert(result == LuaNum(1))
  }

  test("binop: modulo negative (Lua floored)") {
    val result = Eval.evalBinop(num(-7), "%", num(3), emptyEnv)
    assert(result == LuaNum(2))
  }

  test("binop: power") {
    val result = Eval.evalBinop(num(2), "^", num(10), emptyEnv)
    assert(result == LuaNum(1024))
  }

  // --- evalBinop: comparison ---

  test("binop: less than true") {
    val result = Eval.evalBinop(num(3), "<", num(5), emptyEnv)
    assert(result == LuaBool(true))
  }

  test("binop: less than false") {
    val result = Eval.evalBinop(num(5), "<", num(3), emptyEnv)
    assert(result == LuaBool(false))
  }

  test("binop: greater than") {
    val result = Eval.evalBinop(num(5), ">", num(3), emptyEnv)
    assert(result == LuaBool(true))
  }

  test("binop: less or equal") {
    val result = Eval.evalBinop(num(5), "<=", num(5), emptyEnv)
    assert(result == LuaBool(true))
  }

  test("binop: greater or equal") {
    val result = Eval.evalBinop(num(5), ">=", num(5), emptyEnv)
    assert(result == LuaBool(true))
  }

  test("binop: equal numbers") {
    val result = Eval.evalBinop(num(5), "==", num(5), emptyEnv)
    assert(result == LuaBool(true))
  }

  test("binop: not equal") {
    val result = Eval.evalBinop(num(5), "~=", num(3), emptyEnv)
    assert(result == LuaBool(true))
  }

  // --- evalBinop: string comparison ---

  test("binop: string less than") {
    val result = Eval.evalBinop(str("abc"), "<", str("abd"), emptyEnv)
    assert(result == LuaBool(true))
  }

  // --- evalBinop: concatenation ---

  test("binop: string concatenation") {
    val result = Eval.evalBinop(str("hello"), "..", str(" world"), emptyEnv)
    assert(result == LuaStr("hello world"))
  }

  test("binop: number concatenation") {
    val result = Eval.evalBinop(num(42), "..", str(" is the answer"), emptyEnv)
    assert(result == LuaStr("42 is the answer"))
  }

  // --- evalBinop: logical ---

  test("binop: and both true") {
    val result = Eval.evalBinop(TrueExp(), "and", TrueExp(), emptyEnv)
    assert(result == LuaBool(true))
  }

  test("binop: and first false") {
    val result = Eval.evalBinop(FalseExp(), "and", TrueExp(), emptyEnv)
    assert(result == LuaBool(false))
  }

  test("binop: and short circuit returns first") {
    val result = Eval.evalBinop(NilExp(), "and", str("hello"), emptyEnv)
    assert(result == LuaNil)
  }

  test("binop: and returns second if first truthy") {
    val result = Eval.evalBinop(str("hello"), "and", str("world"), emptyEnv)
    assert(result == LuaStr("world"))
  }

  test("binop: or first true") {
    val result = Eval.evalBinop(TrueExp(), "or", FalseExp(), emptyEnv)
    assert(result == LuaBool(true))
  }

  test("binop: or both false") {
    val result = Eval.evalBinop(FalseExp(), "or", FalseExp(), emptyEnv)
    assert(result == LuaBool(false))
  }

  test("binop: or short circuit returns first if truthy") {
    val result = Eval.evalBinop(str("hello"), "or", str("world"), emptyEnv)
    assert(result == LuaStr("hello"))
  }

  test("binop: or returns second if first falsy") {
    val result = Eval.evalBinop(NilExp(), "or", str("default"), emptyEnv)
    assert(result == LuaStr("default"))
  }

  // --- evalBinop: bitwise ---

  test("binop: bitwise and") {
    val result = Eval.evalBinop(num(12), "&", num(10), emptyEnv)
    assert(result == LuaNum(8))
  }

  test("binop: bitwise or") {
    val result = Eval.evalBinop(num(12), "|", num(10), emptyEnv)
    assert(result == LuaNum(14))
  }

  test("binop: bitwise xor") {
    val result = Eval.evalBinop(num(12), "~", num(10), emptyEnv)
    assert(result == LuaNum(6))
  }

  test("binop: left shift") {
    val result = Eval.evalBinop(num(1), "<<", num(4), emptyEnv)
    assert(result == LuaNum(16))
  }

  test("binop: right shift") {
    val result = Eval.evalBinop(num(16), ">>", num(2), emptyEnv)
    assert(result == LuaNum(4))
  }

  // ==========================================================================
  // PHASE 3: ENVIRONMENT FUNCTIONS
  // ==========================================================================

  test("env: get existing variable") {
    val env = new Env(mutable.Map("x" -> LuaNum(42)), None)
    assert(env.get("x") == LuaNum(42))
  }

  test("env: get missing returns nil") {
    val env = new Env(mutable.Map(), None)
    assert(env.get("x") == LuaNil)
  }

  test("env: get from parent") {
    val parent = new Env(mutable.Map("x" -> LuaNum(42)), None)
    val child = new Env(mutable.Map(), Some(parent))
    assert(child.get("x") == LuaNum(42))
  }

  test("env: child shadows parent") {
    val parent = new Env(mutable.Map("x" -> LuaNum(1)), None)
    val child = new Env(mutable.Map("x" -> LuaNum(2)), Some(parent))
    assert(child.get("x") == LuaNum(2))
  }

  test("env: set updates existing in current scope") {
    val env = new Env(mutable.Map("x" -> LuaNum(1)), None)
    env.set("x", LuaNum(2))
    assert(env.get("x") == LuaNum(2))
  }

  test("env: set updates existing in parent") {
    val parent = new Env(mutable.Map("x" -> LuaNum(1)), None)
    val child = new Env(mutable.Map(), Some(parent))
    child.set("x", LuaNum(2))
    assert(parent.get("x") == LuaNum(2))
  }

  test("env: set creates at global if not found") {
    val global = new Env(mutable.Map(), None)
    val child = global.child()
    child.set("x", LuaNum(42))
    assert(global.get("x") == LuaNum(42))
  }

  test("env: define creates in current scope") {
    val env = new Env(mutable.Map(), None)
    env.define("x", LuaNum(42))
    assert(env.get("x") == LuaNum(42))
  }

  test("env: define shadows parent") {
    val parent = new Env(mutable.Map("x" -> LuaNum(1)), None)
    val child = new Env(mutable.Map(), Some(parent))
    child.define("x", LuaNum(2))
    assert(child.get("x") == LuaNum(2))
    assert(parent.get("x") == LuaNum(1))
  }

  test("env: child creates new scope") {
    val parent = new Env(mutable.Map("x" -> LuaNum(1)), None)
    val child = parent.child()
    assert(child.get("x") == LuaNum(1))
    child.define("y", LuaNum(2))
    assert(parent.get("y") == LuaNil)
  }

  // ==========================================================================
  // PHASE 4: STATEMENT EXECUTION
  // ==========================================================================

  test("LocalStat: defines variable in current scope") {
    val env = new Env(mutable.Map(), None)
    Eval.execStat(LocalStat(List("x"), List(Numeral("42"))), env)
    assert(env.get("x") == LuaNum(42))
  }

  test("LocalStat: multiple variables") {
    val env = new Env(mutable.Map(), None)
    Eval.execStat(LocalStat(List("a", "b", "c"), List(Numeral("1"), Numeral("2"), Numeral("3"))), env)
    assert(env.get("a") == LuaNum(1))
    assert(env.get("b") == LuaNum(2))
    assert(env.get("c") == LuaNum(3))
  }

  test("LocalStat: fewer values than names") {
    val env = new Env(mutable.Map(), None)
    Eval.execStat(LocalStat(List("a", "b", "c"), List(Numeral("1"))), env)
    assert(env.get("a") == LuaNum(1))
    assert(env.get("b") == LuaNil)
    assert(env.get("c") == LuaNil)
  }

  test("AssignStat: assigns to global") {
    val env = new Env(mutable.Map(), None)
    Eval.execStat(AssignStat(List(NameVar("x")), List(Numeral("42"))), env)
    assert(env.get("x") == LuaNum(42))
  }

  test("AssignStat: multiple assignment") {
    val env = new Env(mutable.Map(), None)
    Eval.execStat(AssignStat(List(NameVar("a"), NameVar("b")), List(Numeral("1"), Numeral("2"))), env)
    assert(env.get("a") == LuaNum(1))
    assert(env.get("b") == LuaNum(2))
  }

  test("IfStat: true branch") {
    val env = new Env(mutable.Map(), None)
    val thenBlock = Block(List(AssignStat(List(NameVar("x")), List(Numeral("1")))), None)
    val elseBlock = Block(List(AssignStat(List(NameVar("x")), List(Numeral("2")))), None)
    Eval.execStat(IfStat(TrueExp(), thenBlock, List(), Some(elseBlock)), env)
    assert(env.get("x") == LuaNum(1))
  }

  test("IfStat: false branch") {
    val env = new Env(mutable.Map(), None)
    val thenBlock = Block(List(AssignStat(List(NameVar("x")), List(Numeral("1")))), None)
    val elseBlock = Block(List(AssignStat(List(NameVar("x")), List(Numeral("2")))), None)
    Eval.execStat(IfStat(FalseExp(), thenBlock, List(), Some(elseBlock)), env)
    assert(env.get("x") == LuaNum(2))
  }

  test("IfStat: elseif branch") {
    val env = new Env(mutable.Map(), None)
    val thenBlock = Block(List(AssignStat(List(NameVar("x")), List(Numeral("1")))), None)
    val elseifBlock = Block(List(AssignStat(List(NameVar("x")), List(Numeral("2")))), None)
    val elseBlock = Block(List(AssignStat(List(NameVar("x")), List(Numeral("3")))), None)
    val elseifs = List(ElseIf(TrueExp(), elseifBlock))
    Eval.execStat(IfStat(FalseExp(), thenBlock, elseifs, Some(elseBlock)), env)
    assert(env.get("x") == LuaNum(2))
  }

  test("WhileStat: loop executes") {
    val env = new Env(mutable.Map("x" -> LuaNum(0)), None)
    val cond = BinopExp(VarExp(NameVar("x")), "<", Numeral("3"))
    val body = Block(List(
      AssignStat(List(NameVar("x")), List(BinopExp(VarExp(NameVar("x")), "+", Numeral("1"))))
    ), None)
    Eval.execStat(WhileStat(cond, body), env)
    assert(env.get("x") == LuaNum(3))
  }

  test("WhileStat: break exits loop") {
    val env = new Env(mutable.Map("x" -> LuaNum(0)), None)
    val body = Block(List(
      AssignStat(List(NameVar("x")), List(BinopExp(VarExp(NameVar("x")), "+", Numeral("1")))),
      IfStat(
        BinopExp(VarExp(NameVar("x")), ">=", Numeral("2")),
        Block(List(BreakStat()), None),
        List(),
        None
      )
    ), None)
    Eval.execStat(WhileStat(TrueExp(), body), env)
    assert(env.get("x") == LuaNum(2))
  }

  test("RepeatStat: executes at least once") {
    val env = new Env(mutable.Map("x" -> LuaNum(0)), None)
    val body = Block(List(
      AssignStat(List(NameVar("x")), List(BinopExp(VarExp(NameVar("x")), "+", Numeral("1"))))
    ), None)
    Eval.execStat(RepeatStat(body, TrueExp()), env)
    assert(env.get("x") == LuaNum(1))
  }

  test("ForNumStat: ascending loop") {
    val env = new Env(mutable.Map("sum" -> LuaNum(0)), None)
    val body = Block(List(
      AssignStat(List(NameVar("sum")), List(BinopExp(VarExp(NameVar("sum")), "+", VarExp(NameVar("i")))))
    ), None)
    Eval.execStat(ForNumStat("i", Numeral("1"), Numeral("5"), None, body), env)
    assert(env.get("sum") == LuaNum(15))
  }

  test("ForNumStat: with step") {
    val env = new Env(mutable.Map("sum" -> LuaNum(0)), None)
    val body = Block(List(
      AssignStat(List(NameVar("sum")), List(BinopExp(VarExp(NameVar("sum")), "+", VarExp(NameVar("i")))))
    ), None)
    Eval.execStat(ForNumStat("i", Numeral("0"), Numeral("10"), Some(Numeral("2")), body), env)
    assert(env.get("sum") == LuaNum(30))
  }

  test("ForNumStat: descending loop") {
    val env = new Env(mutable.Map("sum" -> LuaNum(0)), None)
    val body = Block(List(
      AssignStat(List(NameVar("sum")), List(BinopExp(VarExp(NameVar("sum")), "+", VarExp(NameVar("i")))))
    ), None)
    Eval.execStat(ForNumStat("i", Numeral("5"), Numeral("1"), Some(Numeral("-1")), body), env)
    assert(env.get("sum") == LuaNum(15))
  }

  test("execBlock: executes statements") {
    val env = new Env(mutable.Map(), None)
    val block = Block(List(
      AssignStat(List(NameVar("x")), List(Numeral("1"))),
      AssignStat(List(NameVar("y")), List(Numeral("2")))
    ), None)
    Eval.execBlock(block, env)
    assert(env.get("x") == LuaNum(1))
    assert(env.get("y") == LuaNum(2))
  }

  test("execBlock: return throws exception") {
    val env = new Env(mutable.Map(), None)
    val block = Block(List(), Some(RetStat(List(Numeral("42")))))
    assertThrows[ReturnException] {
      Eval.execBlock(block, env)
    }
  }

  // ============================================================================
  // ADDITIONAL COVERAGE TESTS
  // ============================================================================

  test("DoStat: executes block in child scope") {
    val env = new Env(mutable.Map("x" -> LuaNum(1)), None)
    val block = Block(List(
      LocalStat(List("x"), List(Numeral("2"))),
      AssignStat(List(NameVar("y")), List(VarExp(NameVar("x"))))
    ), None)
    Eval.execStat(DoStat(block), env)
    assert(env.get("x") == LuaNum(1))
    assert(env.get("y") == LuaNum(2))
  }

  test("FunctionStat: simple function") {
    val env = new Env(mutable.Map(), None)
    val funcName = FuncName(List("foo"), None)
    val body = FuncBody(List("x"), false, Block(List(), Some(RetStat(List(VarExp(NameVar("x")))))))
    Eval.execStat(FunctionStat(funcName, body), env)
    assert(env.get("foo").isInstanceOf[LuaFunc])
  }

  test("LocalFunctionStat: defines local function") {
    val env = new Env(mutable.Map(), None)
    val body = FuncBody(List(), false, Block(List(), Some(RetStat(List(Numeral("42"))))))
    Eval.execStat(LocalFunctionStat("myFunc", body), env)
    assert(env.get("myFunc").isInstanceOf[LuaFunc])
  }

  test("eval: ParenExp unwraps expression") {
    val env = new Env(mutable.Map(), None)
    val result = Eval.eval(ParenExp(Numeral("42")), env)
    assert(result == LuaNum(42))
  }

  test("eval: FunctionDefExp creates function") {
    val env = new Env(mutable.Map(), None)
    val funcBody = FuncBody(List("x"), false, Block(List(), Some(RetStat(List(VarExp(NameVar("x")))))))
    val result = Eval.eval(FunctionDefExp(funcBody), env)
    assert(result.isInstanceOf[LuaFunc])
  }

  test("evalExpList: empty list returns empty") {
    val env = new Env(mutable.Map(), None)
    val result = Eval.evalExpList(List(), env)
    assert(result.isEmpty)
  }

  test("evalExpList: single expression") {
    val env = new Env(mutable.Map(), None)
    val result = Eval.evalExpList(List(Numeral("42")), env)
    assert(result == List(LuaNum(42)))
  }

  test("evalTable: empty table") {
    val env = new Env(mutable.Map(), None)
    val result = Eval.evalTable(List(), env)
    assert(result.map.isEmpty)
  }

  test("evalTable: with ExpKeyField") {
    val env = new Env(mutable.Map(), None)
    val fields = List(ExpKeyField(LiteralString("key"), Numeral("42")))
    val result = Eval.evalTable(fields, env)
    assert(result.map(LuaStr("key")) == LuaNum(42))
  }

  test("evalTable: with NameKeyField") {
    val env = new Env(mutable.Map(), None)
    val fields = List(NameKeyField("name", Numeral("99")))
    val result = Eval.evalTable(fields, env)
    assert(result.map(LuaStr("name")) == LuaNum(99))
  }

  test("initForInLoop: with empty explist") {
    val env = new Env(mutable.Map(), None)
    val (iter, state, ctrl) = Eval.initForInLoop(List(), env)
    assert(iter == LuaNil)
    assert(state == LuaNil)
    assert(ctrl == LuaNil)
  }

  test("initForInLoop: with one expression") {
    val env = new Env(mutable.Map(), None)
    val (iter, state, ctrl) = Eval.initForInLoop(List(Numeral("1")), env)
    assert(iter == LuaNum(1))
    assert(state == LuaNil)
    assert(ctrl == LuaNil)
  }

  test("initForInLoop: with two expressions") {
    val env = new Env(mutable.Map(), None)
    val (iter, state, ctrl) = Eval.initForInLoop(List(Numeral("1"), Numeral("2")), env)
    assert(iter == LuaNum(1))
    assert(state == LuaNum(2))
    assert(ctrl == LuaNil)
  }

  test("initForInLoop: with three expressions") {
    val env = new Env(mutable.Map(), None)
    val (iter, state, ctrl) = Eval.initForInLoop(List(Numeral("1"), Numeral("2"), Numeral("3")), env)
    assert(iter == LuaNum(1))
    assert(state == LuaNum(2))
    assert(ctrl == LuaNum(3))
  }

  test("callIterator: with non-function returns empty") {
    val result = Eval.callIterator(LuaNum(5), LuaNil, LuaNil)
    assert(result.isEmpty)
  }

  test("bindLoopVariables: binds values to names") {
    val env = new Env(mutable.Map(), None)
    Eval.bindLoopVariables(env, List("a", "b"), List(LuaNum(1), LuaNum(2)))
    assert(env.get("a") == LuaNum(1))
    assert(env.get("b") == LuaNum(2))
  }

  test("bindLoopVariables: fewer values than names") {
    val env = new Env(mutable.Map(), None)
    Eval.bindLoopVariables(env, List("a", "b", "c"), List(LuaNum(1)))
    assert(env.get("a") == LuaNum(1))
    assert(env.get("b") == LuaNil)
    assert(env.get("c") == LuaNil)
  }

  test("getTableField: returns nil for non-table") {
    val result = Eval.getTableField(LuaNum(5), "key")
    assert(result == LuaNil)
  }

  test("getTableField: returns nil for missing key") {
    val table = LuaTable(mutable.Map())
    val result = Eval.getTableField(table, "missing")
    assert(result == LuaNil)
  }

  test("getTableField: returns value for existing key") {
    val table = LuaTable(mutable.Map(LuaStr("key") -> LuaNum(42)))
    val result = Eval.getTableField(table, "key")
    assert(result == LuaNum(42))
  }

  test("getFunctionFinalName: with method") {
    val funcName = FuncName(List("obj"), Some("method"))
    val result = Eval.getFunctionFinalName(funcName)
    assert(result == "method")
  }

  test("getFunctionFinalName: without method") {
    val funcName = FuncName(List("a", "b", "c"), None)
    val result = Eval.getFunctionFinalName(funcName)
    assert(result == "c")
  }

  test("createFunctionValue: with method adds self") {
    val env = new Env(mutable.Map(), None)
    val funcName = FuncName(List("obj"), Some("method"))
    val body = FuncBody(List("x"), false, Block(List(), None))
    val result = Eval.createFunctionValue(funcName, body, env)
    assert(result.paramsList == List("self", "x"))
  }

  test("createFunctionValue: without method") {
    val env = new Env(mutable.Map(), None)
    val funcName = FuncName(List("foo"), None)
    val body = FuncBody(List("a", "b"), false, Block(List(), None))
    val result = Eval.createFunctionValue(funcName, body, env)
    assert(result.paramsList == List("a", "b"))
  }

  test("findFirstTruthyElseif: returns first truthy") {
    val env = new Env(mutable.Map(), None)
    val elseifs = List(
      ElseIf(FalseExp(), Block(List(), None)),
      ElseIf(TrueExp(), Block(List(), None)),
      ElseIf(TrueExp(), Block(List(), None))
    )
    val result = Eval.findFirstTruthyElseif(elseifs, env)
    assert(result.isDefined)
    assert(result.get == elseifs(1))
  }

  test("findFirstTruthyElseif: returns None if all falsy") {
    val env = new Env(mutable.Map(), None)
    val elseifs = List(
      ElseIf(FalseExp(), Block(List(), None)),
      ElseIf(NilExp(), Block(List(), None))
    )
    val result = Eval.findFirstTruthyElseif(elseifs, env)
    assert(result.isEmpty)
  }

  test("IfStat: no else block when condition false") {
    val env = new Env(mutable.Map(), None)
    val thenBlock = Block(List(AssignStat(List(NameVar("x")), List(Numeral("1")))), None)
    Eval.execStat(IfStat(FalseExp(), thenBlock, List(), None), env)
    assert(env.get("x") == LuaNil)
  }

  test("ForNumStat: break exits loop") {
    val env = new Env(mutable.Map("sum" -> LuaNum(0)), None)
    val body = Block(List(
      AssignStat(List(NameVar("sum")), List(BinopExp(VarExp(NameVar("sum")), "+", VarExp(NameVar("i"))))),
      IfStat(
        BinopExp(VarExp(NameVar("i")), ">=", Numeral("3")),
        Block(List(BreakStat()), None),
        List(),
        None
      )
    ), None)
    Eval.execStat(ForNumStat("i", Numeral("1"), Numeral("100"), None, body), env)
    assert(env.get("sum") == LuaNum(6))
  }

  test("RepeatStat: break exits loop") {
    val env = new Env(mutable.Map("x" -> LuaNum(0)), None)
    val body = Block(List(
      AssignStat(List(NameVar("x")), List(BinopExp(VarExp(NameVar("x")), "+", Numeral("1")))),
      IfStat(
        BinopExp(VarExp(NameVar("x")), ">=", Numeral("2")),
        Block(List(BreakStat()), None),
        List(),
        None
      )
    ), None)
    Eval.execStat(RepeatStat(body, FalseExp()), env)
    assert(env.get("x") == LuaNum(2))
  }

  test("traverseTablePath: with method syntax") {
    val env = new Env(mutable.Map(), None)
    val table = LuaTable(mutable.Map())
    env.define("obj", table)
    val funcName = FuncName(List("obj"), Some("method"))
    val result = Eval.traverseTablePath(funcName, env)
    assert(result == table)
  }

  test("traverseTablePath: nested path without method") {
    val env = new Env(mutable.Map(), None)
    val innerTable = LuaTable(mutable.Map())
    val outerTable = LuaTable(mutable.Map(LuaStr("inner") -> innerTable))
    env.define("outer", outerTable)
    val funcName = FuncName(List("outer", "inner", "func"), None)
    val result = Eval.traverseTablePath(funcName, env)
    assert(result == innerTable)
  }

  test("assignNestedFunction: assigns to table") {
    val env = new Env(mutable.Map(), None)
    val table = LuaTable(mutable.Map())
    env.define("obj", table)
    val funcName = FuncName(List("obj", "method"), None)
    val body = FuncBody(List(), false, Block(List(), None))
    Eval.assignNestedFunction(funcName, body, env)
    assert(table.map.contains(LuaStr("method")))
  }

  test("assignNestedFunction: silently fails for non-table") {
    val env = new Env(mutable.Map("x" -> LuaNum(5)), None)
    val funcName = FuncName(List("x", "method"), None)
    val body = FuncBody(List(), false, Block(List(), None))
    Eval.assignNestedFunction(funcName, body, env)
    // Should not throw, just silently fail
    assert(env.get("x") == LuaNum(5))
  }
}