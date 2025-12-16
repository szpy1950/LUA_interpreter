// Created with the assisstance from Claude AI
/** SPDX-License-Identifier: MIT */

/**
 * Error hierarchy for the Lua interpreter
 *
 * Provides structured error types for:
 * - Tokenizer errors (lexical analysis)
 * - Parser errors (syntax analysis)
 * - Eval errors (runtime execution)
 */

// Base trait for all Lua interpreter errors
sealed trait LuaError

// ============================================
// TOKENIZER ERRORS
// ============================================
case class TokenizerError(char: Char, position: Int)
  extends Exception(s"Tokenizer error: unexpected character '$char' at position $position")
  with LuaError

// ============================================
// PARSER ERRORS
// ============================================
sealed trait ParseError extends Exception with LuaError

case class UnexpectedToken(expected: String, got: String) extends ParseError {
  override def getMessage: String = s"expected $expected but got $got"
}

case class UnexpectedEndOfInput() extends ParseError {
  override def getMessage: String = "unexpected end of input"
}

case class InvalidSyntax(msg: String) extends ParseError {
  override def getMessage: String = msg
}

// ============================================
// EVAL ERRORS (runtime)
// ============================================
sealed trait EvalException extends Exception with LuaError

case class NotAFunction() extends EvalException {
  override def getMessage: String = "attempt to call a non-function value"
}

case class NotATable(operation: String) extends EvalException {
  override def getMessage: String = s"attempt to $operation a non-table value"
}

case class TypeError(expected: String, got: String) extends EvalException {
  override def getMessage: String = s"$expected, got $got"
}

case class ArithmeticError(msg: String) extends EvalException {
  override def getMessage: String = msg
}

case class ComparisonError(leftType: String, rightType: String) extends EvalException {
  override def getMessage: String = s"attempt to compare $leftType with $rightType"
}

case class NotImplemented(feature: String) extends EvalException {
  override def getMessage: String = s"not implemented: $feature"
}

case class UserError(msg: String) extends EvalException {
  override def getMessage: String = msg
}

// ============================================
// CONTROL FLOW (not errors, used internally)
// ============================================
class ReturnException(val values: List[LuaVal]) extends Exception

class BreakException extends Exception