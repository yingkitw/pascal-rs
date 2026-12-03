# Pascal Language Reference (pascal-rs subset)

pascal-rs implements standard Pascal and Object Pascal features in the interpreter.

This document is a high-level summary. For the authoritative status of every language feature (Parser ✅ / Interpreter ✅ / Codegen ✅), see [SPEC.md](../SPEC.md).

## Program structure

```pascal
program Name;
uses Unit1, Unit2;
const
  Max = 100;
type
  TPoint = record x, y: integer; end;
var
  n: integer;
begin
  n := 42;
end.
```

## Types

| Type | Notes |
|------|-------|
| `integer`, `real`, `boolean`, `char`, `string` | Built-in primitives |
| `array`, `record`, `set`, `enum` | Supported in interpreter |
| `pointer ^T` | Parsed; `new`/`dispose` work in interpreter |
| `class` | Single inheritance, `virtual`/`override`, `is`/`as`, properties |

## Statements

`if`, `while`, `for`, `repeat`, `case` (with `when` guards), `with`, `try/except/finally`, `raise`, `exit`, `break`.

## Expressions

Arithmetic (`+ - * / div mod`), comparison (`= <> < > <= >=`), logical (`and or not xor`), bitwise (`shl shr`), string concat (`+`), array/string indexing (1-indexed), function calls, `inherited`, `is`, `as`.

## Object Pascal

- Classes, constructors, destructors
- Single inheritance with method merging
- `inherited`, `is`, `as`
- Properties (`read`/`write` infrastructure)
- Visibility: `private`, `protected`, `public`, `published` (parsed, not all enforced)

## Declarations

- `program`, `unit` (interface/implementation)
- `const`, `type`, `var`, `function`, `procedure`
- Nested functions/procedures

## Directives

Conditional compilation: `{$IFDEF}`, `{$IFNDEF}`, `{$DEFINE}`, `{$UNDEF}`, `{$ENDIF}`.

Generics (basic): `type TList<T> = array of T;` with explicit instantiation `TList<Integer>`.

## See also

- `examples/` for runnable programs (01_basics through 12_inline_class_methods)
- `SPEC.md` for the full feature status matrix
- `MEMORY.md` for parser/interpreter implementation notes