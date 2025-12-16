/**
 * SPDX-License-Identifier: MIT
 *
 * Sources:
 *
 * Based on the Tutorial "Building a Parser from scratch" Youtube video series:
 * https://www.youtube.com/watch?v=4m7ubrdbWQU
 * by Dmitry Soshnikov
 *
 * LUA Reference Manual:
 * https://www.lua.org/manual/5.3/manual.html
 *
 * modified and adapted for LUA in Scala
 * Parts created and verified with the assistance from Claude AI and ChatGPT
 *
 */

import scala.io.Source
import upickle.default.*
import java.io.{File, PrintWriter}

object Main {
  /** Entry point: uses a lua file path as argument and parses it into an Abstract Syntaxe Tree (AST)
   * then writes the AST to JSON for representation, finally executes the program
   */
  def main(args: Array[String]): Unit = {

    /**
     * The first argument is the lua file path
     */
    if (args.length == 0) {
      println("Usage: run <file.lua>")
      System.exit(1)
    }

    val inputFile = new File(args(0))
    if (!inputFile.exists()) {
      println(s"Error: File not found: ${args(0)}")
      System.exit(1)
    }

    /**
     * Reads code from path and turns it into a single string
     */
    val source = Source.fromFile(inputFile)
    val code = source.mkString
    source.close()

    /**
     * Parse the source code into an Abstract Syntaxe tree
     * */
    val parser = Parser()
    val ast = parser.parse(code)

    /**
     * Transform the AST into JSON text and save it in the JSON_output directory
     */
    val json = write(ast, indent = 2)
    val baseName = inputFile.getName.replaceAll("\\.lua$", "")
    val outputDir = new File("JSON_output")
    outputDir.mkdirs()
    val outputFile = new File(outputDir, baseName + ".json")
    val writer = new PrintWriter(outputFile)
    writer.write(json)
    writer.close()

    /** Create global environment
     * then executes the program
     */
    val env = Eval.makeGlobalEnv()
    try {
      Eval.execBlock(ast.block, env)
    } catch {
      /** Errors are Typed
       * - TokenizerError, ParseError (syntax)
       * - EvalException: NotAFunction, NotATable, TypeError, etc. (runtime)
       */
      case e: LuaError => println(s"LuaError: ${e.getMessage}")
      case e: Exception => println(s"ExceptionError: ${e.getMessage}")
    }
  }
}
