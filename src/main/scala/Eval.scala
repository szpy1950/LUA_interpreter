/**
 * SPDX-License-Identifier: MIT
 *
 * Sources:
 *
 * Based on the Tutorial "Episode 1: A basic expression evaluator" Youtube video series:
 * https://www.youtube.com/watch?v=wgHIkdUQbp0
 * By Immo Landwerth (terrajobst)
 *
 * On on the tutorila: "Build Your Own Interpreter" Youtube video series:
 * https://www.youtube.com/watch?v=8qW4gFEYq6E
 * By Reinventing D Wheel
 *
 * Inspiration from the chapter: "Evaluating Expressions" from the website:
 * https://craftinginterpreters.com/evaluating-expressions.html
 *
 */

import scala.collection.mutable
import scala.collection.mutable.ListBuffer

/**
 * Evaluator for the Lua interpreter
 * takes the AST from the parser and executes it
 * handles expressions, statements, function calls and variable scoping
 */


/**
 * All runtime values in Lua
 * nil, boolean, number, string, table and function
 * builtin represents a native function provided byt the runtime
 */
sealed trait LuaVal {
  def show: String = this match {
    case LuaNil => "nil"
    case LuaBool(v) => v.toString
    case LuaNum(v) => if (v == v.toLong) v.toLong.toString else v.toString
    case LuaStr(v) => v
    case LuaTable(_) => "table"
    case LuaFunc(_, _, _, _) => "function"
    case LuaBuiltin(_, _) => "function"
  }
}

case object LuaNil extends LuaVal
case class LuaBool(v: Boolean) extends LuaVal
case class LuaNum(v: Double) extends LuaVal
case class LuaStr(v: String) extends LuaVal
case class LuaTable(map: mutable.Map[LuaVal, LuaVal]) extends LuaVal
case class LuaFunc(paramsList: List[String], hasVararg: Boolean, body: Block, closure: Env) extends LuaVal
case class LuaBuiltin(name: String, fn: List[LuaVal] => List[LuaVal]) extends LuaVal

/**
 * Environment for variable scoping in Lua
 *
 * Each env has its own variables and a parent for outer scope
 * A closure is a funciton that remembers the environment where it was created.
 *
 * This allows the function to get access to variable from the scope even when called in a
 * different scope or even later in the program.
 */
class Env(var vars: mutable.Map[String, LuaVal], val parent: Option[Env]) {

  /** Retrieves a variable by name, goes to parent if not found locally */
  def get(name: String): LuaVal = {
    if (vars.contains(name)) vars(name)
    else parent match {
      case Some(p) => p.get(name)
      case None => LuaNil
    }
  }

  /**
   * Updates a variable if it exists in the scope, else calls define to create it
   * */
  def set(name: String, value: LuaVal): Unit = {
    if (vars.contains(name)) vars(name) = value
    else parent match {
      case Some(p) => p.set(name, value)
      case None => define(name, value)
    }
  }

  /** Creates a new variable in the current scope */
  def define(name: String, value: LuaVal): Unit = {
    vars(name) = value
  }

  /** Creates a child environment for a new scope like function or block */
  def child(): Env = new Env(mutable.Map(), Some(this))
}

object Eval {

  /**
   * Recursively evaluates a LUA expression AST node and returns a luaVal
   * turns expressions into values
   *
   * Uses as parameter the given environment to look up variables
   * */
  def eval(e: Exp, env: Env): LuaVal = e match {
    case NilExp() => LuaNil
    case TrueExp() => LuaBool(true)
    case FalseExp() => LuaBool(false)
    case Numeral(s) => LuaNum(s.toDouble)
    case LiteralString(s) => LuaStr(s)
    case ParenExp(inner) => eval(inner, env)
    case UnopExp(op, exp) => evalUnop(op, eval(exp, env))
    case BinopExp(l, op, r) => evalBinop(l, op, r, env)
    case VarExp(v) => evalVar(v, env)
    case TableConstructor(fields) => evalTable(fields, env)
    case FunctionDefExp(body) => LuaFunc(body.paramsList, body.hasVararg, body.block, env)
    case FunctionCallExp(call) =>
      val results = evalCall(call, env)
      if (results.isEmpty) LuaNil else results.head
    case VarargExp() =>
      env.get("...") match {
        case LuaTable(m) =>
          val key = LuaNum(1)
          if (m.contains(key)) m(key) else LuaNil
        case _ => LuaNil
      }
  }

  /**
   * explist ::= exp {',' exp}
   *
   * Only the last expression can expand to multiple values
   * Example: local a, b, c = func() where func returns 3 values
   */
  def evalExpList(exps: List[Exp], env: Env): List[LuaVal] = {
    if (exps.isEmpty) return List()

    var beforeLast = ListBuffer[LuaVal]()
    for (i <- 0 until exps.length - 1) {
      beforeLast += eval(exps(i), env)
    }

    val lastExp = exps.last

    val lastVals = lastExp match {
      case FunctionCallExp(call) => evalCall(call, env)
      case VarargExp() => getRemainingArguments(env)
      case _ => List(eval(lastExp, env))
    }

    beforeLast ++= lastVals

    beforeLast.toList
  }

  /** Extracts all vararg values from the ... table */
  def getRemainingArguments(env: Env): List[LuaVal] = {
    val args = env.get("...")
    if (args == null) return List()

    args match {
      case LuaTable(m) =>
        var result = ListBuffer[LuaVal]()
        var i = 1
        while (m.contains(LuaNum(i))) {
          result += m(LuaNum(i))
          i += 1
        }
        result.toList
      case _ => List()
    }
  }

  /**
   * tableconstructor ::= '{' [fieldlist] '}'
   * field ::= '[' exp ']' '=' exp | Name '=' exp | exp
   *
   * Example: {1, 2, x = 3, [10] = "ten"}
   * Values without keys get auto incrementing integer index starting at 1
   */
  def evalTable(fields: List[Field], env: Env): LuaTable = {
    val tableData = mutable.Map[LuaVal, LuaVal]()
    var indexCounter = 1
    var fieldIndexCounter = 0

    for (field <- fields) {
      val isLastField = (fieldIndexCounter == fields.length - 1)

      field match {
        case ExpKeyField(key, value) => tableData(eval(key, env)) = eval(value, env)
        case NameKeyField(name, value) => tableData(LuaStr(name)) = eval(value, env)
        case ValueField(value) => {
          val vals = getTableFieldValues(value, isLastField, env)
          indexCounter = addUnnamedFields(tableData, indexCounter, vals)
        }
      }

      fieldIndexCounter += 1
    }

    LuaTable(tableData)
  }

  /** last field can expand to multiple values (function call or vararg) */
  def getTableFieldValues(value: Exp, isLastField: Boolean, env: Env): List[LuaVal] = {
    if (!isLastField) {
      return List(eval(value, env))
    }

    value match {
      case FunctionCallExp(call) => evalCall(call, env)
      case VarargExp() => getRemainingArguments(env)
      case _ => List(eval(value, env))
    }
  }

  def addUnnamedFields(tableData: mutable.Map[LuaVal, LuaVal], startIndex: Int, values: List[LuaVal]): Int = {
    var idx = startIndex
    for (value <- values) {
      tableData(LuaNum(idx)) = value
      idx += 1
    }
    idx
  }

  /**
   * var ::= Name | prefixexp '[' exp ']' | prefixexp '.' Name
   *
   * Example: x, t[1], t.name
   * Returns LuaNil if variable or key does not exist
   */
  def evalVar(v: Var, env: Env): LuaVal = v match {
    case NameVar(name) => env.get(name)
    case IndexVar(prefix, index) =>
      eval(prefix, env) match {
        case LuaTable(m) =>
          val key = eval(index, env)
          if (m.contains(key)) m(key) else LuaNil
        case _ => LuaNil
      }
    case DotVar(prefix, name) =>
      eval(prefix, env) match {
        case LuaTable(m) =>
          val key = LuaStr(name)
          if (m.contains(key)) m(key) else LuaNil
        case _ => LuaNil
      }
  }

  /**
   * var ::= Name | prefixexp '[' exp ']' | prefixexp '.' Name
   *
   * Example: x = 1, t[1] = 2, t.name = "foo"
   * Unlike evalVar this throws error if indexing a non table
   */
  def setVar(v: Var, value: LuaVal, env: Env): Unit = v match {
    case NameVar(name) => env.set(name, value)
    case IndexVar(prefix, index) =>
      eval(prefix, env) match {
        case LuaTable(m) => m(eval(index, env)) = value
        case _ => throw NotATable("index")
      }
    case DotVar(prefix, name) =>
      eval(prefix, env) match {
        case LuaTable(m) => m(LuaStr(name)) = value
        case _ => throw NotATable("index")
      }
  }

  /**
   * functioncall ::= prefixexp args | prefixexp ':' Name args
   *
   * print(x) -> call the function
   * obj:method(x) -> look for the method in the object table, then call it
   */
  def evalCall(call: FunctionCall, env: Env): List[LuaVal] = {
    val func = getCallableFunction(call, env)
    val args = getCallArguments(call, env)

    executeFunctionCall(func, args)
  }

  def getCallableFunction(call: FunctionCall, env: Env): LuaVal = {
    call.method match {
      case Some(method) =>
        eval(call.prefix, env) match {
          case LuaTable(m) =>
            val key = LuaStr(method)
            if (m.contains(key)) m(key) else LuaNil
          case _ => LuaNil
        }
      case None => eval(call.prefix, env)
    }
  }

  /** method calls prepend self */
  def getCallArguments(call: FunctionCall, env: Env): List[LuaVal] = {
    call.method match {
      case Some(_) => eval(call.prefix, env) :: evalExpList(call.args, env)
      case None => evalExpList(call.args, env)
    }
  }

  def executeFunctionCall(func: LuaVal, args: List[LuaVal]): List[LuaVal] = {
    func match {
      case LuaFunc(paramsList, hasVararg, body, closure) =>
        val funcEnv = setupFunctionEnvironment(closure, paramsList, args, hasVararg)
        executeFunctionBody(body, funcEnv)
      case LuaBuiltin(_, fn) => fn(args)
      case _ => throw NotAFunction()
    }
  }

  def setupFunctionEnvironment(closure: Env, paramsList: List[String], args: List[LuaVal], hasVararg: Boolean): Env = {
    val funcEnv = closure.child()

    var i = 0
    for (p <- paramsList) {
      if (i < args.length) funcEnv.define(p, args(i))
      else funcEnv.define(p, LuaNil)
      i += 1
    }

    if (hasVararg) {
      val extra = args.drop(paramsList.length)
      val vt = mutable.Map[LuaVal, LuaVal]()
      var j = 0
      for (v <- extra) {
        vt(LuaNum(j + 1)) = v
        j += 1
      }
      funcEnv.define("...", LuaTable(vt))
    }

    funcEnv
  }

  /** return is handled via ReturnException */
  def executeFunctionBody(body: Block, funcEnv: Env): List[LuaVal] = {
    try {
      execBlock(body, funcEnv)
      List()
    } catch {
      case r: ReturnException => r.values
    }
  }

  def initForInLoop(explist: List[Exp], env: Env): (LuaVal, LuaVal, LuaVal) = {
    val vals = explist.map(e => eval(e, env))
    val iter = if (vals.nonEmpty) vals.head else LuaNil
    val state = if (vals.length > 1) vals(1) else LuaNil
    val ctrl = if (vals.length > 2) vals(2) else LuaNil
    (iter, state, ctrl)
  }

  def callIterator(iter: LuaVal, state: LuaVal, ctrl: LuaVal): List[LuaVal] = {
    iter match {
      case LuaBuiltin(_, fn) => fn(List(state, ctrl))
      case LuaFunc(paramsList, _, body, closure) =>
        val funcEnv = closure.child()
        if (paramsList.nonEmpty) funcEnv.define(paramsList.head, state)
        if (paramsList.length > 1) funcEnv.define(paramsList(1), ctrl)
        executeFunctionBody(body, funcEnv)
      case _ => List()
    }
  }

  def bindLoopVariables(loopEnv: Env, names: List[String], values: List[LuaVal]): Unit = {
    var i = 0
    for (n <- names) {
      if (i < values.length) loopEnv.define(n, values(i))
      else loopEnv.define(n, LuaNil)
      i += 1
    }
  }

  /** Assigns function to nested table path like foo.bar.baz */
  def assignNestedFunction(funcName: FuncName, body: FuncBody, env: Env): Unit = {
    val targetTable = traverseTablePath(funcName, env)
    val finalName = getFunctionFinalName(funcName)
    val func = createFunctionValue(funcName, body, env)

    targetTable match {
      case LuaTable(m) => m(LuaStr(finalName)) = func
      case _ =>
    }
  }

  /** Walks through table chain to get parent table for function */
  def traverseTablePath(funcName: FuncName, env: Env): LuaVal = {
    var table = env.get(funcName.names.head)
    val rest = funcName.names.tail

    val pathNames = if (funcName.method.isDefined) rest else rest.dropRight(1)

    for (n <- pathNames) {
      table = getTableField(table, n)
    }
    table
  }

  def getTableField(table: LuaVal, name: String): LuaVal = {
    table match {
      case LuaTable(m) =>
        val key = LuaStr(name)
        if (m.contains(key)) m(key) else LuaNil
      case _ => LuaNil
    }
  }

  def getFunctionFinalName(funcName: FuncName): String = {
    if (funcName.method.isDefined) funcName.method.get
    else funcName.names.last
  }

  /** method syntax (:) needs implicit self param */
  def createFunctionValue(funcName: FuncName, body: FuncBody, env: Env): LuaFunc = {
    if (funcName.method.isDefined) {
      LuaFunc("self" :: body.paramsList, body.hasVararg, body.block, env)
    } else {
      LuaFunc(body.paramsList, body.hasVararg, body.block, env)
    }
  }

  def findFirstTruthyElseif(elseifs: List[ElseIf], env: Env): Option[ElseIf] = {
    elseifs.find(elif => isTruthy(eval(elif.condition, env)))
  }

  /**
   * unop ::= '-' | not | '#' | '~'
   *
   * Length # counts sequential integer keys from 1 for tables
   */
  def evalUnop(op: String, v: LuaVal): LuaVal = op match {
    case "-" => LuaNum(-toNum(v))
    case "not" => LuaBool(!isTruthy(v))
    case "#" => v match {
      case LuaStr(s) => LuaNum(s.length)
      case LuaTable(m) =>
        var len = 0
        while (m.contains(LuaNum(len + 1))) len += 1
        LuaNum(len)
      case _ => throw TypeError("string or table for length", v.show)
    }
    case "~" => LuaNum(~toNum(v).toLong)
    case _ => throw ArithmeticError(s"unknown unary op: $op")
  }

  /**
   * binop ::= '+' | '-' | '*' | '/' | '//' | '^' | '%' |
   *           '&' | '~' | '|' | '>>' | '<<' | '..' |
   *           '<' | '<=' | '>' | '>=' | '==' | '~=' |
   *           and | or
   *
   *  AND and OR return actual values: nil or 5 returns 5
   */
  def evalBinop(l: Exp, op: String, r: Exp, env: Env): LuaVal = op match {
    case "and" => if (!isTruthy(eval(l, env))) eval(l, env) else eval(r, env)
    case "or" => if (isTruthy(eval(l, env))) eval(l, env) else eval(r, env)
    case _ =>
      val lv = eval(l, env)
      val rv = eval(r, env)
      op match {
        case "+" => LuaNum(toNum(lv) + toNum(rv))
        case "-" => LuaNum(toNum(lv) - toNum(rv))
        case "*" => LuaNum(toNum(lv) * toNum(rv))
        case "/" => LuaNum(toNum(lv) / toNum(rv))
        case "//" => LuaNum(Math.floor(toNum(lv) / toNum(rv)))
        case "%" =>
          val a = toNum(lv)
          val b = toNum(rv)
          val r = a % b
          if ((r > 0 && b < 0) || (r < 0 && b > 0)) LuaNum(r + b)
          else LuaNum(r)
        case "^" => LuaNum(Math.pow(toNum(lv), toNum(rv)))
        case "<" => LuaBool(compare(lv, rv) < 0)
        case ">" => LuaBool(compare(lv, rv) > 0)
        case "<=" => LuaBool(compare(lv, rv) <= 0)
        case ">=" => LuaBool(compare(lv, rv) >= 0)
        case "==" => LuaBool(isEqual(lv, rv))
        case "~=" => LuaBool(!isEqual(lv, rv))
        case ".." => LuaStr(toStr(lv) + toStr(rv))
        case "&" => LuaNum(toNum(lv).toLong & toNum(rv).toLong)
        case "|" => LuaNum(toNum(lv).toLong | toNum(rv).toLong)
        case "~" => LuaNum(toNum(lv).toLong ^ toNum(rv).toLong)
        case "<<" => LuaNum(toNum(lv).toLong << toNum(rv).toInt)
        case ">>" => LuaNum(toNum(lv).toLong >> toNum(rv).toInt)
        case _ => throw ArithmeticError(s"unknown binary op: $op")
      }
  }

  /**
   * block ::= {stat} [retstat]
   *
   * Throws ReturnException on return, caught by evalCall
   */
  def execBlock(block: Block, env: Env): Unit = {
    for (s <- block.stats) execStat(s, env)
    block.retstat.foreach { ret =>
      throw new ReturnException(evalExpList(ret.explist, env))
    }
  }

  /**
   * Executes a single Lua statement.
   *
   * Handled statements:
   * - local declaration
   * - assignment
   * - function call
   * - if / elseif / else
   * - while
   * - repeat until
   * - numeric for
   * - generic for
   * - function definition
   * - local function definition
   * - do block
   * - break
   *
   */

  def execStat(s: Stat, env: Env): Unit = s match {
    case LocalStat(names, exps) =>
      val vals = evalExpList(exps, env)
      var i = 0
      for (n <- names) {
        if (i < vals.length) env.define(n, vals(i))
        else env.define(n, LuaNil)
        i += 1
      }

    case AssignStat(vars, exps) =>
      val vals = evalExpList(exps, env)
      var i = 0
      for (v <- vars) {
        if (i < vals.length) setVar(v, vals(i), env)
        else setVar(v, LuaNil, env)
        i += 1
      }

    case FunctionCallStat(call) => evalCall(call, env)

    case IfStat(cond, thenBlock, elseifs, elseBlock) =>
      if (isTruthy(eval(cond, env))) {
        execBlock(thenBlock, env.child())
      } else {
        val matchingElseif = findFirstTruthyElseif(elseifs, env)

        matchingElseif match {
          case Some(elif) => execBlock(elif.block, env.child())
          case None => elseBlock.foreach(b => execBlock(b, env.child()))
        }
      }

    case WhileStat(cond, block) =>
      try {
        while (isTruthy(eval(cond, env))) execBlock(block, env.child())
      } catch { case _: BreakException => }

    case RepeatStat(block, cond) =>
      try {
        var cont = true
        while (cont) {
          val loopEnv = env.child()
          execBlock(block, loopEnv)
          if (isTruthy(eval(cond, loopEnv))) cont = false
        }
      } catch { case _: BreakException => }

    case ForNumStat(name, start, end, step, block) =>
      val s = toNum(eval(start, env))
      val e = toNum(eval(end, env))
      val st = step match {
        case Some(v) => toNum(eval(v, env))
        case None    => 1.0
      }
      try {
        var i = s
        while ((st > 0 && i <= e) || (st < 0 && i >= e)) {
          val loopEnv = env.child()
          loopEnv.set(name, LuaNum(i))
          execBlock(block, loopEnv)
          i += st
        }
      } catch { case _: BreakException => }

    case ForInStat(names, explist, block) =>
      val (iter, state, initialCtrl) = initForInLoop(explist, env)
      var ctrl = initialCtrl

      try {
        var cont = true
        while (cont) {
          val results = callIterator(iter, state, ctrl)

          if (results.isEmpty || results.head == LuaNil) {
            cont = false
          } else {
            ctrl = results.head
            val loopEnv = env.child()
            bindLoopVariables(loopEnv, names, results)
            execBlock(block, loopEnv)
          }
        }
      } catch { case _: BreakException => }

    case FunctionStat(funcName, body) =>
      val isSimpleName = funcName.names.length == 1 && funcName.method.isEmpty

      if (isSimpleName) {
        val func = LuaFunc(body.paramsList, body.hasVararg, body.block, env)
        env.set(funcName.names.head, func)
      } else {
        assignNestedFunction(funcName, body, env)
      }

    case LocalFunctionStat(name, body) =>
      env.define(name, LuaFunc(body.paramsList, body.hasVararg, body.block, env))

    case DoStat(block) => execBlock(block, env.child())
    case BreakStat() => throw new BreakException()
    case GotoStat(name) => throw NotImplemented(s"goto $name")
    case LabelStat(name) => throw NotImplemented(s"label ::$name::")
  }

  /** In Lua only nil and false are falsy, everything else is true */
  def isTruthy(v: LuaVal): Boolean = v match {
    case LuaNil => false
    case LuaBool(false) => false
    case _ => true
  }

  /** Converts a value to number*/
  def toNum(v: LuaVal): Double = v match {
    case LuaNum(n) => n
    case LuaStr(s) =>
      s.toDoubleOption match {
        case Some(n) => n
        case None    => throw TypeError("number", s"string '$s'")
      }
    case _ => throw TypeError("number", v.show)
  }

  def toStr(v: LuaVal): String = v match {
    case LuaStr(s) => s
    case LuaNum(n) => if (n == n.toLong) n.toLong.toString else n.toString
    case _ => throw TypeError("string or number for concatenation", v.show)
  }

  def compare(a: LuaVal, b: LuaVal): Int = (a, b) match {
    case (LuaNum(x), LuaNum(y)) => x.compare(y)
    case (LuaStr(x), LuaStr(y)) => x.compare(y)
    case _ => throw ComparisonError(a.show, b.show)
  }

  /**
   * Compares two Lua values for equality.
   *
   * - For simple types (nil, boolean, number, string), checks if the values are the same.
   * - For tables: two tables are equal only if they are the exact same object
   *   Lua does not compare the contents of tables by default
   * - All other combinations are considered unequal
   */
  def isEqual(a: LuaVal, b: LuaVal): Boolean = (a, b) match {
    case (LuaNil, LuaNil) => true
    case (LuaBool(x), LuaBool(y)) => x == y
    case (LuaNum(x), LuaNum(y)) => x == y
    case (LuaStr(x), LuaStr(y)) => x == y
    case (LuaTable(x), LuaTable(y)) => x eq y
    case _ => false
  }

  /** Creates root env with no parent, this is where global variables and builtins live */
  def makeGlobalEnv(): Env = {
    val env = new Env(mutable.Map(), None)

    val printFunc = LuaBuiltin("print", args => {
      args.foreach(a => print(a.show + "\t"))
      println()
      List()
    })

    val typeFunc = LuaBuiltin("type", args => {
      val a = if (args.nonEmpty) args(0) else LuaNil
      val t = a match {
        case LuaNil => "nil"
        case LuaBool(_) => "boolean"
        case LuaNum(_) => "number"
        case LuaStr(_) => "string"
        case LuaTable(_) => "table"
        case _ => "function"
      }
      List(LuaStr(t))
    })

    val tonumberFunc = LuaBuiltin("tonumber", args => {
      if (args.isEmpty) List(LuaNil)
      else args(0) match {
        case LuaNum(n) => List(LuaNum(n))
        case LuaStr(s) => s.toDoubleOption match {
          case Some(n) => List(LuaNum(n))
          case None => List(LuaNil)
        }
        case _ => List(LuaNil)
      }
    })

    val tostringFunc = LuaBuiltin("tostring", args => {
      val a = if (args.nonEmpty) args(0) else LuaNil
      List(LuaStr(a.show))
    })

    val errorFunc = LuaBuiltin("error", args => {
      val msg = if (args.nonEmpty) args(0).show else "error"
      throw UserError(msg)
    })

    env.define("print", printFunc)
    env.define("type", typeFunc)
    env.define("tonumber", tonumberFunc)
    env.define("tostring", tostringFunc)
    env.define("error", errorFunc)

    env
  }

}