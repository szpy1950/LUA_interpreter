# Developer Guide

## Architecture

```
Source Code → Tokenizer → Parser → Evaluator → Output
                 ↓           ↓         ↓
              Tokens        AST     Execution
```

## Files

| File | Purpose |
|------|---------|
| `Token.scala` | Token class (kind + value) |
| `Tokenizer.scala` | Converts code to tokens |
| `AST.scala` | AST node definitions |
| `Parser.scala` | Converts tokens to AST |
| `Eval.scala` | Executes the AST |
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

## Running Tests

```bash
sbt test
```

Tests are in `src/test/scala/`.

## Code Style

- Function names match grammar rules when possible
- Comments show the BNF rule being implemented
- Use `ListBuffer` for building lists, convert to `List` at the end