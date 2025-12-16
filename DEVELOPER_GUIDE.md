# Developer Guide

## Prerequisites

- Java 11+
- SBT
- Scala 3.x

## Build & Run

```bash
sbt compile                 # build
sbt "run program.lua"       # run a lua file
```

## Build Executable

Add to `project/plugins.sbt`:
```scala
addSbtPlugin("com.github.sbt" % "sbt-native-packager" % "1.10.0")
```

Add to `build.sbt`:
```scala
enablePlugins(JavaAppPackaging)
```

Then run:
```bash
sbt stage
./target/universal/stage/bin/lua-interpreter file.lua
```

## Architecture

```
Source Code → Tokenizer → Parser → Evaluator
                 ↓           ↓         ↓
              Tokens        AST     Output
```

## Files

| File | Purpose |
|------|---------|
| `Token.scala` | Token class (kind + value) |
| `Tokenizer.scala` | Converts code to tokens |
| `AST.scala` | AST node definitions |
| `Parser.scala` | Converts tokens to AST |
| `Eval.scala` | Executes the AST |
| `Errors.scala` | Error types (parse, eval, control flow) |
| `Main.scala` | Entry point |

## How Parsing Works

The parser uses recursive descent with one token lookahead (LL1).

Each grammar rule has a function:
- `parseChunk()` → chunk
- `parseBlock()` → block
- `parseStat()` → statement
- `parseExp()` → expression

Operator precedence is handled by chaining functions:
```
parseExp → parseOr → parseAnd → ... → parsePrimaryExp
```

Lower precedence = called first.

## How Evaluation Works

- `eval(exp, env)` - evaluates expressions
- `exec(stat, env)` - executes statements
- `Env` class handles variable scoping with parent chain

Control flow (return, break) uses exceptions.

## Testing

```bash
sbt test                                # run all tests
sbt "testOnly TokenizerTest"            # lexer tests
sbt "testOnly ParserTest"               # parser tests
sbt "testOnly EvalTest"                 # integration tests
sbt "testOnly EvalUnitTest"             # unit tests
sbt "testOnly ErrorTest"                # error handling tests
sbt "testOnly RegressionTest"           # JSON baseline tests
sbt coverage test coverageReport        # coverage report (uses scoverage plugin)
```

Coverage report generated in `target/scala-*/scoverage-report/index.html`.

Regression baselines in `regression_baselines/`, test programs in `lua_regression_tests/`.

## Code Style

- Function names match grammar rules when possible
- Comments show the BNF rule being implemented
- Use `ListBuffer` for building lists, convert to `List` at the end

---
<sub>Documentation partially written with assistance from Claude AI.</sub>