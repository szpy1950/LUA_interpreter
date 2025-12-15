# User Guide

## How to Run

```bash
sbt "run path/to/file.lua"
```

Example:
```bash
sbt "run lua_programs/hello.lua"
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

Parse errors show what token was expected:
```
expected NAME but got NUMBER
```

Runtime errors show what went wrong:
```
attempt to call nil value
```