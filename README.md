# Lua Interpreter

A Lua interpreter written in Scala. Parses and executes Lua code.

## Requirements

- Scala 3
- sbt

## Quick Start

```bash
# compile
sbt compile

# run with a lua file
sbt "run lua_programs/your_file.lua"
```

## What it does

1. Reads a `.lua` file
2. Tokenizes the code
3. Parses into AST (Abstract Syntax Tree)
4. Saves AST as JSON in `JSON_output/`
5. Executes the code

## Documentation

- [User Guide](USER_GUIDE.md) - how to use
- [Developer Guide](DEVELOPER_GUIDE.md) - how the code works

## Tests

```bash
sbt test
```