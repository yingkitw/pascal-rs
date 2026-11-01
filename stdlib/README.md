# pascal-rs Standard Library

This directory contains the standard library units for the pascal-rs Pascal compiler. All units are stubs that declare procedures/functions as `external` — the actual implementations live in the Rust interpreter (`src/interpreter/builtins.rs`).

## Available Units

| Unit | LoC | Status |
|------|-----|--------|
| `System.pas`     | 127 | Stub — declared symbols implemented by interpreter builtins |
| `SysUtils.pas`   | 183 | Stub |
| `Classes.pas`    | 434 | Stub |
| `Strings.pas`    |  21 | Stub |
| `Math.pas`       |  21 | Stub |
| `core/Core.pas`  |  19 | Internal runtime bindings (`pas_writeln`, `pas_readln`, …) |

Total: **6 units, ~805 LoC** (as of v0.1.8). The `core/Core.pas` unit is internal and not part of the public API; the other five are vendored for users that want their programs to declare `uses System;`, `uses SysUtils;`, etc.

## Status by Unit

### System (core I/O + math + strings)
Procedures: `Write`, `WriteLn`, `Read`, `ReadLn`, `New`, `Dispose`, `Halt`, `Exit`.
Functions: `Length`, `Copy`, `Concat`, `Pos`, `UpCase`, `LowerCase`, `UpperCase`, `IntToStr`, `StrToInt`, `FloatToStr`, `StrToFloat`, `Chr`, `Ord`, `Abs`, `Sqr`, `Sqrt`, `Sin`, `Cos`, `Tan`, `Round`, `Trunc`, `Ln`, `Exp`, `Odd`, `Succ`, `Pred`.
Constants: `MaxInt`, `Pi`.
Note: declared signatures only; actual call dispatch goes through `BuiltinRegistry` in `src/interpreter/builtins.rs`.

### SysUtils (extended utilities)
Procedures/functions (declared): `Trim`, `TrimLeft`, `TrimRight`, `StringReplace`, `Format`, `QuotedStr`, `AnsiUpperCase`, `AnsiLowerCase`, `CompareStr`, `CompareText`, `SameText`, `FileExists`, `DirectoryExists`, `DeleteFile`, `RenameFile`, `ExtractFileName`, `ExtractFilePath`, `ExtractFileExt`, `ChangeFileExt`, `ExpandFileName`, `GetCurrentDir`, `SetCurrentDir`, `CreateDir`, `RemoveDir`, `EncodeDate`, `EncodeTime`, `DecodeDate`, `DecodeTime`, `DayOfWeek`, `FormatDateTime`, `IntToHex`, `HexToInt`, `BoolToStr`, `StrToBool`, `Power`, `Log10`, `Log2`, `Ceil`, `Floor`, `High`, `Low`, `SetLength`, `FillChar`, `Move`, `CompareMem`, `Random`, `Randomize`, `Sleep`, `GetTickCount`.
Exception classes (declared): `Exception`, `EConvertError`, `EInOutError`, `EDivByZero`, `ERangeError`.
Note: the interpreter implements the runtime behavior; this unit's surface is intentionally broader than what the interpreter currently dispatches — symbols that aren't dispatched will fail at the call site.

### Classes (OOP)
Declared class hierarchy: `TObject`, `TList`, `TStringList`, `TStream`, `TFileStream`, `TMemoryStream`, `TComponent`. Stub surface only — these are not yet registered with the interpreter's class registry.

### Math (math functions)
Declared functions (single-line stubs): `Sin`, `Cos`, `Sqrt`. No body, no constants — this unit is a placeholder.

### Strings (string helpers)
Declared functions: `Length`, `Copy`, `Pos` (with `external 'pas_strlen'`, etc.). These reference runtime symbols in `runtime/minipas_runtime.h` that are not currently implemented in the interpreter.

### core/Core (internal)
Internal unit that references runtime symbols (`pas_writeln`, `pas_readln`, `external '...library 'poscal-rs_runtime''`). Not part of the public API.

## What's actually implemented

The interpreter's `BuiltinRegistry` (see `src/interpreter/builtins.rs`) implements roughly the symbols in `System.pas` and a subset of `SysUtils.pas`. To check whether a given call will work:

1. Find it in `src/interpreter/builtins.rs` (`create_default_registry`)
2. If absent, it will fail at the call site (typically with "Unknown function/identifier")

## Planned Units

The following units are not yet vendored:
- `Graphics` — drawing and graphics
- `Threads` — multi-threading
- `RegEx` — regular expressions
- `JSON` — JSON parsing
- `HTTP` — HTTP client

## Related Documentation

- [Language Reference](../docs/LANGUAGE_REFERENCE.md)
- [Architecture](../ARCHITECTURE.md) (see section on BuiltinRegistry)
