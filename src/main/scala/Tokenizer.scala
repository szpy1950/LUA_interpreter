/**
 * SPDX-License-Identifier: MIT
 *
 * Sources:
 *
 * Based on the Tutorial "Building a Parser from scratch" Youtube video series:
 * https://www.youtube.com/watch?v=4m7ubrdbWQU
 * by Dmitry Soshnikov
 *
 * modified and adapted for LUA in Scala
 * Parts created and verified with the assistance from Claude AI and ChatGPT
 */

import scala.util.matching.Regex

/**
 * Tokenizer breaks the source code (string) into tokens and
 * takes the raw string and returns tokens one by one when getNextToken() is called
 * The cursor keeps track of the current position in the string
 */
class Tokenizer(string: String) {

  var cursor: Int = 0

  /**
   * List of all token patterns, order matters because patterns are checked in order
   * and the first match is used.
   *
   * null means that we are skipping the token
   */
  var tokenPatterns: List[(String, Regex)] = List(

    /** whitespace */
    (null, new Regex("^\\s+")),

    /** supporting multiline and single line comments */
    (null, new Regex("^--\\[\\[([\\s\\S]*?)\\]\\]")),
    (null, new Regex("^--[^\\n]*")),

    /** all keywords must come before NAME (last one)
     * ^ ensures that the match starts at the current position
     * \\b ensures the match ends at a word boundary
     */
    ("AND", new Regex("^and\\b")),
    ("BREAK", new Regex("^break\\b")),
    ("DO", new Regex("^do\\b")),
    ("ELSE", new Regex("^else\\b")),
    ("ELSEIF", new Regex("^elseif\\b")),
    ("END", new Regex("^end\\b")),
    ("FALSE", new Regex("^false\\b")),
    ("FOR", new Regex("^for\\b")),
    ("FUNCTION", new Regex("^function\\b")),
    ("GOTO", new Regex("^goto\\b")),
    ("IF", new Regex("^if\\b")),
    ("IN", new Regex("^in\\b")),
    ("LOCAL", new Regex("^local\\b")),
    ("NIL", new Regex("^nil\\b")),
    ("NOT", new Regex("^not\\b")),
    ("OR", new Regex("^or\\b")),
    ("REPEAT", new Regex("^repeat\\b")),
    ("RETURN", new Regex("^return\\b")),
    ("THEN", new Regex("^then\\b")),
    ("TRUE", new Regex("^true\\b")),
    ("UNTIL", new Regex("^until\\b")),
    ("WHILE", new Regex("^while\\b")),

    /** numbers, decimal first so 3.14 doesn't match as 3 then .14 */
    ("NUMBER", new Regex("^\\d+\\.\\d+")),
    ("NUMBER", new Regex("^\\d+")),

    /** strings with double or single quotes */
    ("STRING", new Regex("^\"[^\"]*\"")),
    ("STRING", new Regex("^'[^']*'")),

    /** multi-character operators must come before single character */
    ("DOUBLECOLON", new Regex("^::")),
    ("DOTDOTDOT", new Regex("^\\.\\.\\.")),
    ("DOTDOT", new Regex("^\\.\\.")),
    ("EQ", new Regex("^==")),
    ("NE", new Regex("^~=")),
    ("LE", new Regex("^<=")),
    ("GE", new Regex("^>=")),
    ("SHL", new Regex("^<<")),
    ("SHR", new Regex("^>>")),
    ("FLOORDIV", new Regex("^//")),

    /** single character operators */
    ("PLUS", new Regex("^\\+")),
    ("MINUS", new Regex("^-")),
    ("STAR", new Regex("^\\*")),
    ("SLASH", new Regex("^/")),
    ("PERCENT", new Regex("^%")),
    ("CARET", new Regex("^\\^")),
    ("HASH", new Regex("^#")),
    ("AMPERSAND", new Regex("^&")),
    ("PIPE", new Regex("^\\|")),
    ("TILDE", new Regex("^~")),
    ("LT", new Regex("^<")),
    ("GT", new Regex("^>")),
    ("ASSIGN", new Regex("^=")),

    /** delimiters */
    ("LPAREN", new Regex("^\\(")),
    ("RPAREN", new Regex("^\\)")),
    ("LBRACKET", new Regex("^\\[")),
    ("RBRACKET", new Regex("^\\]")),
    ("LBRACE", new Regex("^\\{")),
    ("RBRACE", new Regex("^\\}")),
    ("COMMA", new Regex("^,")),
    ("SEMICOLON", new Regex("^;")),
    ("COLON", new Regex("^:")),
    ("DOT", new Regex("^\\.")),

    /** names must be last, starts with letter or underscore */
    ("NAME", new Regex("^[a-zA-Z_][a-zA-Z0-9_]*"))
  )

  def hasMoreToken(): Boolean = {
    cursor < string.length
  }

  /**
   * The function scans the input string and retursn the next token, or null if we reached the end of input.
   * It goes trhough all token patterns in order and then uses the first one that matches.
   *
   * If the matched pattern has kind = null ( like a whitespace or comment ) , it skips it and continues
   *
   * There is a special handling for STRING type: removing the quotes around it before returning
   *
   * A slice is used to select a substring starting at current position
   *
   * Then it moves the current position in the input past the part that was just matched
   *
   * If no pattern matches the current position , throws an exception
   */

  def getNextToken(): Token = {

    if (!hasMoreToken()) {
      return null
    }

    val slice = string.substring(cursor)
    for ((kind, regex) <- tokenPatterns) {
      val matched = regex.findPrefixMatchOf(slice)
      matched match {
        case Some(m) =>
          val value = m.matched
          cursor += value.length
          kind match {
            case null => return getNextToken()
            case "STRING" => return Token(kind, value.substring(1, value.length - 1)) // removing the quotes characters
            case _ => return Token(kind, value)
          }
        case None => // no match, try next pattern
      }
    }

    throw TokenizerError(slice.head, cursor)
  }
}
