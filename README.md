<p align="center">
  <img src="assets/LUA_interpreter.png" width="200" alt="Lua Interpreter Logo">
</p>

# Lua Interpreter

This project is a Lua interpreter built from scratch in Scala. It takes Lua source code, breaks it into tokens, builds an AST (Abstract Syntax Tree), and then executes it. I made this to learn how programming languages work under the hood - from lexical analysis to parsing to evaluation. It supports most of the core Lua features like variables, tables, functions, loops, and conditionals.

## Highlights

- Full recursive descent parser (LL1) with clean grammar-based structure
- Supports tables, closures, multiple return values, varargs
- 92%+ test coverage with unit, integration, and regression tests
- AST exported as JSON for visualization and debugging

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

1. Reads the `.lua` file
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

## Contributing

1. Fork the repo
2. Create a branch for your feature
3. Make sure tests pass (`sbt test`)
4. Submit a pull request

---
<sub>Documentation partially written with assistance from Claude AI.</sub>