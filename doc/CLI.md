# CLI

## Command-line options

Options are defined in `pascalscript.c`. To see the options supported by the current build, run:

```sh
pascalscript -h
```

As of 2026-11-22, this outputs:

```text
PascalScript v0.1.2.3 (32 bits) - License: LGPL 3.0 or later, see LICENSE file
Usage: ./build-clang/pascalscript [options] [program_file]
  program_file : path to the Pascal source file to run
Runtime options:
 -b : flips short circuit boolean evaluation (default: false, {$B-})
 -i : flips I/O error checking (default: true, ${I+})
 -r : flips range checking (default: true, {$R+})
Other options:
 -c : display configuration and exit
 -d : debug (more verbose trace)
 -h : display this help message and exit
 -m : display memory usage at end
 -n : do not execute program, just parse source code
 -s : dump symbols at initialization and termination
 -t : trace execution
 -u : dump source buffer after loading
 -v : verbose (display banner and other infos)
```

Relative program paths are resolved from the current working directory.

Absolute paths are used as provided.

## Configuration

As of 2026-12-30, with default bitness of 32, `pascalscript -c` outputs:

```text
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃ *** COMPILER, CPU ARCH & BYTE ORDER ***                                      ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_COMPILER_VERSION                  ┃ GCC 15.2.0                            ┃
┃ PS_CPU_ARCH                          ┃ x86_64                                ┃
┃ PS_BYTE_ORDER                        ┃ LITTLE_ENDIAN                         ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ *** PASCALSCRIPT CONFIGURATION ***                                           ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_VERSION                           ┃ 0.1.2.3                               ┃
┃ PS_BITNESS                           ┃ 32                                    ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ *** INTEGER TYPE ***                                                         ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_INTEGER                           ┃ int32_t                               ┃
┃ PS_INTEGER_SIZE                      ┃ 4                                     ┃
┃ PS_INTEGER_MIN                       ┃ -2147483648                           ┃
┃ PS_INTEGER_MIN                       ┃ 80000000                              ┃
┃ PS_INTEGER_MAX                       ┃ 2147483647                            ┃
┃ PS_INTEGER_MAX                       ┃ 7fffffff                              ┃
┃ PS_INTEGER_FMT_10                    ┃ d                                     ┃
┃ PS_INTEGER_FMT_16                    ┃ x                                     ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ *** UNSIGNED TYPE ***                                                        ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_UNSIGNED                          ┃ uint32_t                              ┃
┃ PS_UNSIGNED_SIZE                     ┃ 4                                     ┃
┃ PS_UNSIGNED_MAX                      ┃ 4294967295                            ┃
┃ PS_UNSIGNED_MAX                      ┃ ffffffff                              ┃
┃ PS_UNSIGNED_FMT_10                   ┃ u                                     ┃
┃ PS_UNSIGNED_FMT_16                   ┃ x                                     ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ *** BOOLEAN TYPE ***                                                         ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_BOOLEAN                           ┃ bool                                  ┃
┃ PS_BOOLEAN_SIZE                      ┃ 1                                     ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ *** REAL TYPE ***                                                            ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_REAL                              ┃ float                                 ┃
┃ PS_REAL_SIZE                         ┃ 4                                     ┃
┃ PS_REAL_MIN                          ┃ 1.17549E-38                           ┃
┃ PS_REAL_MAX                          ┃ 3.40282E+38                           ┃
┃ PS_REAL_EPSILON                      ┃ 1.19209E-07                           ┃
┃ PS_REAL_FMT                          ┃ 16.9E                                 ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ *** CHARACTER TYPE ***                                                       ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_CHAR                              ┃ uint8_t                               ┃
┃ PS_CHAR_SIZE                         ┃ 1                                     ┃
┃ PS_CHAR_MAX                          ┃ 255                                   ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ *** STRING ***                                                               ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_STRING_LEN_TYPE                   ┃ uint16_t                              ┃
┃ PS_STRING_MAX_LEN                    ┃ 65532                                 ┃
┃ PS_STRING_SIZE                       ┃ 6                                     ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ *** IDENTIFIER ***                                                           ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_IDENTIFIER_LEN                    ┃ 31                                    ┃
┃ PS_IDENTIFIER_SIZE                   ┃ 32                                    ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ *** SIZES ***                                                                ┃
┣━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┳━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┫
┃ PS_VALUE_DATA_SIZE                   ┃ 8                                     ┃
┃ PS_VALUE_SIZE                        ┃ 24                                    ┃
┃ PS_SYMBOL_SIZE                       ┃ 48                                    ┃
┃ PS_SIZE_T_SIZE                       ┃ 8                                     ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┻━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
```
