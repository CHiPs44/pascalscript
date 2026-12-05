(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2025 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Unit FreePascalCompatibility32;

{
  This unit provides compatibility definitions to ensure that code written
  for 32 bits PascalScript can be compiled with Free Pascal
  To compile from examples directory, use
    fpc -FaFreePascalCompatibility32 <demofile>.pas
}

Interface

Const
  { PascalScript version }
  PS_VERSION = '0.1.2.3';
  PS_VERSION_MAJOR = 0;
  PS_VERSION_MINOR = 1;
  PS_VERSION_PATCH = 2;
  PS_VERSION_BUILD = 3;
  PS_BITNESS = 32;
  { Integer constant }
  MaxInt     = $7FFFFFFF;
  MinInt     = -MaxInt-1;
  { Maximum unsigned integer }
  MaxUint    = $FFFFFFFF;
  { Real constants }
  MinReal    = -1.17549435082228750796873653722224568e-38;
  MaxReal    = 3.40282346638528859811704183484516925e38;
  EpsReal    = 1.19209289550781250000000000000000000e-7;

Type
  Unsigned = 0..MaxUint;

{ Supplemental functions and procedures }

Function Even(N: Integer): Boolean;
Function Even(N: Unsigned): Boolean;
Function Tan(X: Real): Real;
Function GetTickCount: Unsigned;
Procedure Randomize(Seed: Unsigned);

Function LowerCase(C: Char): Char;
Function UpperCase(C: Char): Char;

Function LowerCase(S: String): String;
Function UpperCase(S: String): String;

Implementation

Uses SysUtils, StrUtils;

Function Even(N: Integer): Boolean;
Begin
  Even := Not Odd(N);
End;

Function Even(N: Unsigned): Boolean;
Begin
  Even := Not Odd(N);
End;

Function Tan(X: Real): Real;
Begin
  Tan := Sin(X) / Cos(X);
End;

Function GetTickCount: Unsigned;
Begin
  GetTickCount := SysUtils.GetTickCount64 And MaxUint;
End;

Procedure Randomize(Seed: Unsigned);
Begin
  RandSeed := Seed;
End;

Function LowerCase(C: Char): Char;
Begin
  If (Ord(C) >= Ord('A')) And (Ord(C) <= Ord('Z')) Then
    LowerCase := Chr(Ord(C) - Ord('A') + Ord('a'))
  Else
    LowerCase := C;
End;

Function UpperCase(C: Char): Char;
Begin
    UpperCase := UpCase(C);
End;

Function LowerCase(S: String): String;
Begin
    LowerCase := System.LowerCase(S);
End;

Function UpperCase(S: String): String;
Begin
    UpperCase := UpCase(S);
End;

End.
