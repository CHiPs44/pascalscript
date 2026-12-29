# `PascalScript` - an interpreted Pascal dialect

NB: this project has no link with [RemObjects Pascal Script](https://github.com/remobjects/pascalscript).

As of 2026-12-29, I will sign all commits with my GPG key.

## Introduction

`PascalScript` is a Turbo Pascal inspired **interpreted** language written in C ([C23](<https://en.wikipedia.org/wiki/C23_(C_standard_revision)>)), with an handmade lexer and parser.

First try (see branch `lex-yacc`) was made trying to use `lex` and `yacc` (in fact `flex` and `bison`).

During July 2024, another test/validation was made using AntLR4, which lacks C output, but can help to develop lexer, parser & AST structures.

A self-made lexer and parser was then developed.

PascalScript now uses an Abstract Syntax instead of "direct" interpretation, see [AST](doc/ast.md).

See [STATUS](STATUS.md) & [TODO](TODO.md) for further about what is currently worked on.

[CLI options](doc/CLI.md) are here.

As of 2026-11-22, the lexer is organized into core, number, and char/string modules. Standard-input procedures `Read`, `ReadLn`, and `ReadStr` are implemented, while file I/O and several additional system procedures remain under development.

## Git pre-commit hook

The hook rejects commits that enable `DEBUG_SOURCE` in `pascalscript.c` and runs `clang-format -i` on staged C source and header files. If formatting changes a file, the commit is rejected; review and stage the formatted result before retrying. Install `clang-format`, then enable the repository hook once after cloning:

```sh
git config core.hooksPath .githooks
```

The `DEBUG_SOURCE` check uses staged contents; clang-format runs on the working-tree versions of staged paths.

## Performance

As of 2025-09-19, using GCC without optimizations, it is not too bad but far less than Lua or Python.

On 2025-10-19, using GCC optimization `-O3`, execution times reduced considerably.

On 2026-08-02, using GCC optimization `-O3` and AST based interpreter, execution times are back to previous values.

For **100,000** iterations¹:

| Interpreter               |     For |    While |  Repeat² |
| ------------------------- | ------: | -------: | -------: |
| PascalScript (2025-09-19) |  121 ms |   407 ms |   344 ms |
| PascalScript (2025-10-19) |   66 ms |   266 ms |   232 ms |
| PascalScript (2026-08-02) |  134 ms |   263 ms |   239 ms |
| Lua 5.4.6³                | 0.37 ms |  0.85 ms |  0.92 ms |
| Python 3.12.3             | 4.87 ms | 15.27 ms | 12.27 ms |

There are big differences between `For` and `Repeat` / `While` loops for each language, and Lua runs much faster.

¹ on my Lenovo Thinkpad P70 / Intel(R) Core(TM) i7-6700HQ CPU @ 2.60GHz with Ubuntu 24.04 LTS and GCC 13.3.0

² simulated with `while` for Python, see [examples/130-big-loops.py](examples/130-big-loops.py)

³ see [examples/130-big-loops.lua](examples/130-big-loops.lua)

On 2O26-10-30, after migration to Ubuntu 26.04, for **1,000,000** iterations:

| Interpreter               |      For |    While |   Repeat² |
| ------------------------- | -------: | -------: | --------: |
| PascalScript (2026-10-30) |   108 ms |   168 ms |    151 ms |
| Lua 5.4.8                 |  4.46 ms |  9.62 ms |  14.22 ms |
| Python 3.14.4             | 60.26 ms | 96.64 ms | 103.46 ms |

Lua keeps its blazing speed, Python now lags behind, and PascalScript is comparable to previous results.

## Memory checking

When Valgrind is installed, CMake configures CTest's MemCheck mode to check for memory errors and definite or indirect leaks. Build and run it from the build directory:

```sh
cmake -S . -B build
cmake --build build
ctest --test-dir build -T memcheck
```

CTest reports Valgrind errors as failed tests. If Valgrind is not found during configuration, MemCheck is unavailable; install it and reconfigure.

For an AddressSanitizer build, use a separate build directory and enable `ENABLE_ASAN`:

```sh
cmake -S . -B build-asan -DCMAKE_BUILD_TYPE=Debug -DENABLE_ASAN=ON
cmake --build build-asan
ASAN_OPTIONS=detect_leaks=1 ctest --test-dir build-asan --output-on-failure
```

To run the CLI directly under AddressSanitizer:

```sh
ASAN_OPTIONS=detect_leaks=1 ./build-asan/pascalscript examples/000-minimal.pas
```

AddressSanitizer builds require GCC or Clang. Use the normal MemCheck instructions above for Valgrind instead.

## Examples

The traditional `hello.pas` is like:

```pascal
Program HelloWorld;
Begin
  WriteLn('Hello, world!');
End.
```

And `factorial.pas` (see [examples/310-Factorial.pas](examples/310-Factorial.pas)) is like:

```pascal
Program Factorial;

Function RecursiveFactorial(N: Integer): Integer;
Begin
  If N <= 1 Then
    Begin
      RecursiveFactorial := 1;
      (*WriteLn('RecursiveFactorial(', N, ') = ', RecursiveFactorial);*)
    End
  Else
    Begin
      RecursiveFactorial := N * RecursiveFactorial(N -1);
      (*WriteLn('RecursiveFactorial(', N, ') = ', RecursiveFactorial);*)
    End;
End;

Function IterativeFactorial(N: Integer): Integer;
Var
  I, F: Integer;
Begin
  If N <= 1 Then
    Begin
        (*WriteLn('IterativeFactorial: I=', I, ', F=', F);*)
        F := 1;
    End
  Else
    Begin
      F := 1;
      For I := 2 To N Do
      Begin
        (*WriteLn('IterativeFactorial: I=', I, ', F=', F);*)
        F := F * I;
      End;
    End;
  IterativeFactorial := F;
End;

Var
  N: Integer;
Begin
  Repeat
    Write('N=');
    ReadLn(N);
  Until N > 0;
  WriteLn('Recursive: ', N, '! = ', RecursiveFactorial(N));
  WriteLn('Iterative: ', N, '! = ', IterativeFactorial(N));
End.
```

For now, a simple CLI is implemented under GNU/Linux, see [doc/CLI.md](doc/CLI.md).

In the future, it should be embeddable in other projects, like [Lua](https://lua.org/) is for example.

Examples **must** be compilable with Free Pascal `fpc`, in default FPC mode (`fpc -MFPC source.pas`), so we have sort of an authoritative reference implementation.

When FPC is available during CMake configuration, CTest also compiles and runs each executable Pascal example with FPC and compares its stdout with PascalScript.

The FPC output is saved as `<example>.fpc` in the build directory.

Each run is limited to 10 seconds; Unix runs are also limited to 512 KiB of stdout to stop examples that loop or produce unbounded output.

## Links to seemingly useful documentations

### Pascal

- "Object Pascal Grammar" <https://delphi.fandom.com/wiki/Object_Pascal_Grammar>
- "Pascal EBNF" <https://www.cs.kent.edu/~durand/CS43101Fall2004/resources/Pascal-EBNF.html>
- "Pascal grammar" <http://www.felix-colibri.com/papers/compilers/pascal_grammar/pascal_grammar.html>
- "Turbo Pascal documentations PDF" <http://www.bitsavers.org/pdf/borland/turbo_pascal/>
- "Building a Pascal compiler" <https://github.com/kdakan/Building-a-Pascal-Compiler>
- "Standard Pascal" <https://standardpascal.org/>
- "Free Pascal Reference guide" <https://www.freepascal.org/docs-html/ref/ref.html>
- "Dragon compiler" <https://github.com/TimD1/DragonCompiler>
- "Simple Swift interpreter for the Pascal language" <https://github.com/igorkulman/SwiftPascalInterpreter>
- "Turbo Pascal Archive" <https://github.com/romiras/turbo-pascal-archive>
- "Brinch Hansen On Pascal Compilers"
  - <http://pascal.hansotten.com/uploads/pbh/brinch%20hansen%20on%20pascal%20compilers%20OCR.pdf>
  - <https://github.com/Jtkozzy/BHK>
- "Rascal - A simple Pascal interpreter written in rust, by Tyler LaBerge (MIT license)." <https://github.com/tylerlaberge/rascal>
- "Learn Pascal Tutorial" by Tao Yue
  - <https://www.taoyue.com/tutorials/pascal/>
  - <https://wiki.freepascal.org/Basic_Pascal_Tutorial>
- "A tiny pascal compiler" <https://github.com/siddeshwarnavink/micropascal>
- "Interpreter of a subset of the Pascal programming language" <https://github.com/peskaf/MicroPascal-Interpreter>

### Other sources about compilers and interpreters

- "Let's Build a Compiler", by Jack Crenshaw, <https://compilers.iecc.com/crenshaw/>
- "Crafting Interpreters", by Robert Nystrom, <https://craftinginterpreters.com/> / <https://github.com/munificent/craftinginterpreters>
- "The Charly programming language", by Leonard Schütz, <https://leonardschuetz.ch/blog/charly-lang-interpreter/>
- "Let’s Build A Simple Interpreter", by Ruslan Spivak, <https://ruslanspivak.com/lsbasi-part1/>
- "Abstract Syntax Tree: an Example in C", by Vladimir Keleshev, <https://keleshev.com/abstract-syntax-tree-an-example-in-c/>
- "AntLR4 example of Pascal grammar", <https://github.com/antlr/grammars-v4/blob/master/pascal/pascal.g4>

### `lex` / `flex` and `yacc` / `bison` stuff

#### French

- "lex et yacc" <https://pageperso.lis-lab.fr/alexis.nasr/Ens/Compilation/cmX_lex_yacc.pdf>
- "Mini manuel d'utilisation de Lex et Yacc" <https://web.archive.org/web/20181009191604/http://www.linux-france.org/article/devl/lexyacc/minimanlexyacc.html#toc2>

#### English

- "Flex (Fast Lexical Analyzer Generator)" <https://www.geeksforgeeks.org/flex-fast-lexical-analyzer-generator/>
- "Introduction to YACC" <https://www.geeksforgeeks.org/introduction-to-yacc/>
- "ANSI C grammar" <https://www.lysator.liu.se/c/ANSI-C-grammar-y.html>
- "yacc-flex-interpreter" <https://github.com/koniecznyp/yacc-flex-interpreter>
- "Examples from flex itself" `/usr/share/doc/flex/examples/` and `/usr/share/doc/flex/examples/manual/` (at least on Debian based systems)
- "Examples from GNU Bison itself" `/usr/share/doc/bison/examples/c/`

## Features

There will be many steps before we get a "final" product.

### Step 1a: integer only calculator, without any flow control

This will make the base for the lexer, the tokenizer and the interpreter itself.

Features are:

- Integer constants
- Integer variables
- Arithmetical expressions
- A single integer parameter procedure: `WriteLn`
- Comments

Integer type is set from a 16/32/64 bits "bitness", cf. <https://en.wiktionary.org/wiki/bitness>.

Language elements are limited to:

- Keywords: `program` `const` `var` `integer` `begin` `end` `WriteLn`
- Symbols: `=` `:=` `:` `;` `,` `{` `}` `(*` `*)` `//`
- Identifiers: `[a-z|A-Z|_][a-z|A-Z|0-9|_]*`
- Integer constants: `[0-9]*` (positive)
- Operators: `+` `-` `*` `/` `div` `mod`

```pascal
Program Step1A;
Const
  Foo = 1;
Var
  A: Integer;
  B: Integer;
  C: Integer;
Begin
  A := Foo;
  B := 2;
  C := A + B;
  { line below should print 3 }
  WriteLn(C);
  { line below will throw an error "Undeclared identifier 'D' at line L, column C" and stop execution }
  D := A * B Div C;
  { line below will throw an error "Constant 'Foo' cannot be assigned at line L, column C" and stop execution }
  Foo := 12;
End. { . is mandatory }
```

Remarks:

- Comments will be paired, beginning with `{` means we go until `}`, no mix with `(*` and `*)`, so they can be imbricated on one level
- `//` one line comments came essentially for free when digging an already made set of rules for the lexical analyzer

### Step 1b: improvements to this first sight

- `var a, b, c: integer;` should be implemented
- `Write` variant to output without a line break
- `const` could be used for string literals instead of integers only
- `Write` and `WriteLn` should accept a string constant as parameter

```pascal
Program Step1B;
Const
  Foo = 1;
  Msg = 'Result is: ';
Var
  A, B, C: Integer;
Begin
  A := Foo;
  B := 2;
  C := A + B;
  Write(Msg);
  WriteLn(C);
End.
```

### Step 3: Conditional

New keywords: `If` `Then` `Else`

New operators: `<` `>` `<=` `>=` `<>` `And` `Or` `Not` (`=` with a different meaning is already there for constants)

```pascal
Program Step2;
Const
  Msg1 = 'C is greater than 3.';
  Msg2 = 'C is less than 3.';
Var
  A, B, C: Integer;
Begin
  A := 1;
  B := 2;
  C := A + B;
  If Not(C <= 3) Then { means C > 3 but we should illustrate Not unary operator ;-) }
  Begin
    WriteLn(Msg1);
    WriteLn(C);
  End { no ; }
  Else
    WriteLn(Msg2);
End.
```

NB: no booleans mean false is zero, true is not zero.

### Loops

New keywords: `while` `do` `repeat` `until` `for` `to` `downto`

```pascal
Program Step3;
Var
    I: Integer;
Begin
    I := 1;
    While I < 5 Do
    Begin
        WriteLn(I);
        I := I + 1;
    End;
    I := 1;
    Repeat
        WriteLn(I);
        I := I + 1;
    Until I > 5;
    For I := 9 Downto 0 Do
        WriteLn(I);
End.
```

NB:

- Implement `break` and `continue`?
- `For` loops will be improved later with `in` keyword for arrays and sets

### Procedures

This means we have input ("by value") and output ("by reference") parameters, local variables, and recursive calls.

```pascal
Program Step4A;

Var
  R: Integer;

Procedure Sum(A: Integer, B: Integer, Var C: Integer);
Begin
  C := A + B;
End;

Begin
  Sum(12, 34, R);
  WriteLn(R);
End.
```

### Functions

```pascal
Program Step4B;

Var R: Integer;

(* The "de-facto" standard of recursive functions *)
Function Fact(N: Integer): Integer;
Var F: Integer;
Begin
  If N <= 1 Then
    F := 1
  Else
    F := N * Fact(N - 1);
  Fact := F;
End;

Begin
  R := Fact(5);
  WriteLn(R);
End.
```

### Base types

- `Integer` is 32 bits signed type
- `Real` is `float`, but may be `double`

### Other features

### Types

- Unsigned and signed integers:
  - `Integer` is 32 bits signed type, period.
  - `Unsigned` is 32 bits unsigned type, period.
  - 8 bits: `Byte` / `Shortint` => not for 32 bits
  - 16 bits: `Word` / `Smallint`=> not for 32 bits
  - 32 bits: `Longword` / `Longint` => `Unsigned`
  - 64 bits: `QWord` / `Int64` => not for 32 bits
- Ranges: `Min .. Max` for chars `'A'..'Z'`, unsigned `0..999` & signed integers `-100..100`
- Enums: `(One, Two, Three, Four)`
- Arrays: `Array[1..10] Of Integer` or `Array[1..10,1..10] Of Integer`
- Char (see below)
- Strings (not really arrays of chars)
- Sets: as bitfields (256 values max?)
- Records
- Pointers and addresses (operators: `^`, `@`, ...)

#### Case statement

This will wait until we have implemented range types.

```pascal
  ...
  Case x Of
    1: a := 1;
    2: a := 2;
    3..5: a := 3;
  Else
    a := 34;
  End;
  ...
```

### Characters and strings

- ASCII support only?
  - 128 to 255 is undefined behaviour
  - 1 byte per char
  - fixed length make string operations easy
  - maximum length: 255 (length is a byte, too)
- ANSI / Codepage support?
  - canonical way of handling strings in many Pascal dialects
  - 437 for US and 850 for Western EU first
  - 1 byte per char
  - fixed length make string operations easy
  - maximum length: 255 (length is a byte, too)
- UTF-8 support?
  - all Unicode chars can be encoded
  - 1 byte per char for ASCII only text
  - variable length glyphs make string operations hard to implement
  - maximum length: 255 (length is a byte, too)
- UTF-16 support?
  - many Unicode chars can be encoded
  - 2 bytes per char for ASCII only text
  - fixed length make string operations easy
  - maximum length: 65,535 (length is a 16 bits word, too)
- UTF-32 support?
  - all Unicode chars can be encoded
  - 4 bytes per char for ASCII only text
  - fixed length make string operations easy
  - maximum length: 4,294,967,295 (length is a 32 bits word, too)

Things one can say against Unicode on our 256KB / 512KB RAM target (even with 8MB of PSRAM):

- Unicode, be it encoded as UTF-8, UTF-16 or UTF-32 is a nightmare
  - even fixed width fonts can have glyphs that are wider
  - some sequences can combine to a single glyph, making computing length or width of a string very hard...
- Bitmap fonts are huge if they define many glyphs
- 8x8 or even 8x14/16 bitmap fonts can't represent accuratly many if not most Unicode glyphs

### Standard libraries

#### I/O

- Compatible:
  - `Write` / `WriteLn` for all base types, with variable number of arguments
  - formatting with `:W` and `:W:P`
- File I/O with more POSIX like calls instead of standard Pascal?
  - `fopen` / `fclose` / `fread` / `fwrite` / `lseek` / ...
- Format function with `{}` placeholders?
  - `Format('A={}, B={}', a, b)` with a=1 and b=2 should return `A=1, B=2`

#### Mathematical functions and constant(s)

- `sqrt` `sqr` `power` (not `**` operator)
- `sin` `cos` `tan` `asin` `acos` `atan` `pi`
- `ln` `log` `exp`
- ...

### Units

This would make PascalScript much more usable and extensible.

### Objects

Turbo Pascal 5.5 syntax should be enough.

### Extensions

- Variable length arrays?

## Stack based VM or simpler interpreter status?

Should we implement a stack based VM to execute code, and make the interpreter interact with this VM?

Or should we have a simpler "interpreter status" like:

- `program`: source code of the program to execute
- `symbol_table`: hashtable with lower case key for the name, an integer as value, and necessary data
  - kind: constant, variable, procedure, function, ...
  - global / local scope
  - other value types (real, boolean, string, function, procedure, ...) should come at their own time
  - ...

## Other notes

### CMake, GCC & CLang

`CMakeLists.txt` now supports use of either GCC (default) or CLang to compile PascalScript.

To initialize, use:

```bash
cmake -DCMAKE_C_COMPILER=gcc -B build-gcc
cmake -DCMAKE_C_COMPILER=clang -B build-clang
```

Compile with:

```bash
make -C build-gcc -j$(nproc)
make -C build-clang -j$(nproc)
```

### Tests in 32 bits mode and 3M of RAM

Tests (folder `test`) are now intended to compile as 32 bits executable so we're not too far of our RP2040/RP2350 target.

To install a 32 bits capable GCC on our modern 64 bits machines, you need to install multilib version of it:

```bash
sudo apt install gcc-multilib g++-multilib
```

To compile a 32 bits executable, use `-m32`:

```bash
cd test/
gcc -m32 -std=c23 -Wall -I../include test_value.c
```

Programs "core dump" with 256K of RAM, I had to go up to 3M to make them running.

Extract of `test/test_value.c`:

```c
#include <sys/resource.h>

int main(void)
{
    struct rlimit rl = {1024 * 1024 * 8, 1024 * 1024 * 8};
    setrlimit(RLIMIT_AS, &rl);
```

### Tests with cross-compilation to ARM 32 bits + QEMU

For the Raspberry Pi Pico, we use `arm-none-eabi-gcc` and `newlib`, on Linux, we need `arm-linux-gnueabi-gcc` as we use `stdio` and `libc` for now:

```bash
sudo apt install qemu-user gcc-arm-linux-gnueabi
```

NB: this uninstalls `gcc-multilib` and `g++-multilib`.

To run a program within QEMU, either `export QEMU_LD_PREFIX=/usr/arm-linux-gnueabi` or compile with `-static`.

See `Makefile`:

```Makefile
# ARM 32 bits:
# (requires apt install qemu-user gcc-arm-linux-gnueabi)
# (and export QEMU_LD_PREFIX=/usr/arm-linux-gnueabi or -static)
# (incompatible with gcc-multilib / g++-multilib)
CC = arm-linux-gnueabi-gcc
#CC = arm-none-eabi-gcc
CFLAGS = -static -std=c17 -Wall -Iinclude -ggdb
```

## License

As of 2025-04-13, with commit [4b4d50deb3612a4dc46d7ca710066829414ced22](https://github.com/CHiPs44/pascalscript/tree/4b4d50deb3612a4dc46d7ca710066829414ced22), I changed license from GPL 3.0 or later to LGPL 3.0 or later in order to make it easier to embed in other projects.

This project is licensed under GNU Lesser General Public License 3.0 or later, see file `LICENSE`.

Each file should contains this header, this example is for C:

```c
/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/
```

NB:

- year in `SPDX-FileCopyrightText` should be file's creation year, there's no need to change it every year.
- some files coming from other sources have their own license like:
  - Tao Yue's examples from his site (and authorized copies in Free Pascal Wiki)
  - Rosetta Code <https://rosettacode.org/wiki/Category:Pascal>
