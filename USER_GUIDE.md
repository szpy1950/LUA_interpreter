# User Guide

## How to Run

```bash
sbt "run path/to/file.lua"
```

Example:
```bash
sbt "run lua_programs/hello.lua"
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

## Supported Features

**Values:**
- Numbers (integers and decimals)
- Strings (single and double quoted)
- Booleans (true, false)
- nil
- Tables (arrays and dictionaries)
- Functions (with closures)

**Variables:**
- Local and global variables
- Dot access: `t.field`
- Index access: `t[key]`

**Control Flow:**
- if / elseif / else
- while
- repeat-until
- for (numeric): `for i = 1, 10 do`
- for (generic): `for k, v in pairs(t) do`
- do blocks
- break
- return

**Functions:**
- Named functions: `function name() end`
- Local functions: `local function name() end`
- Anonymous functions: `function() end`
- Method syntax: `obj:method()`
- Varargs: `...`
- Multiple return values

**Operators:**
- Arithmetic: `+`, `-`, `*`, `/`, `//`, `%`, `^`
- Comparison: `<`, `>`, `<=`, `>=`, `==`, `~=`
- Logical: `and`, `or`, `not`
- Bitwise: `&`, `|`, `~`, `<<`, `>>`
- String: `..` (concat)
- Length: `#`
- Unary: `-`, `not`, `#`, `~`

**Tables:**
- Array style: `{1, 2, 3}`
- Dictionary style: `{x = 1, y = 2}`
- Mixed: `{1, x = 2, [expr] = 3}`

**Other:**
- Comments: `--` and `--[[ ]]`
- Semicolons (optional)

## Built-in Functions

- `print(...)` - prints values
- `type(x)` - returns type as string
- `tonumber(x)` - converts to number
- `tostring(x)` - converts to string
- `error(msg)` - throws error

## Not Supported

- Standard library (io, os, math, string, table, etc.)
- Coroutines
- Metatables
- Multiple files / require
- goto and labels (`::name::`)
- Local variable attributes (`<const>`, `<close>`)

## Output

The AST is saved as JSON in `JSON_output/` folder.

## Errors

The interpreter provides clear error messages at each stage:

**Tokenizer errors** (invalid characters):
```
Tokenizer error: unexpected character '@' at position 5
```

**Parse errors** (syntax problems):
```
expected NAME but got NUMBER
unexpected end of input
```

**Runtime errors** (execution problems):
```
attempt to call a non-function value
attempt to index a non-table value
attempt to compare string with number
```

**User errors** (from `error()` function):
```
error("something went wrong")
```

---
<sub>Documentation partially written with assistance from Claude AI.</sub>