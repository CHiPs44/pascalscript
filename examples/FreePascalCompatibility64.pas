(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Unit FreePascalCompatibility64;

{
  This unit provides compatibility definitions to ensure that code written
  for 64 bits PascalScript can be compiled with Free Pascal
  To compile from examples directory, use
    fpc -FaFreePascalCompatibility64 <demofile>.pas
}

Interface

Uses
  Math;

Const
  { PascalScript bitness and version }
  PS_BITNESS = 64;
  PS_VERSION = '0.1.2.3';
  PS_VERSION_MAJOR = 0;
  PS_VERSION_MINOR = 1;
  PS_VERSION_PATCH = 2;
  PS_VERSION_BUILD = 3;
  { Integer constants }
  MaxInt     = $7FFFFFFFFFFFFFFF;
  MinInt     = -MaxInt-1;
  { Maximum unsigned integer }
  MaxUint    = QWord($FFFFFFFFFFFFFFFF);
  { Real constants as Double values }
  MinReal    = MinDouble;
  MaxReal    = MaxDouble;
  EpsReal    = 2.2204460492503131E-16;

Type
  Integer = Int64;
  Unsigned = QWord;
  Real = Double;

{ Supplemental functions and procedures }

Function Even(N: Integer): Boolean;
Function Even(N: Unsigned): Boolean;
Function Tan(X: Real): Real;
Function Random: Real;
Function Random(Limit: Unsigned): Unsigned;
Function GetTickCount: Unsigned;
Procedure Randomize; overload;
Procedure Randomize(Seed: Unsigned); overload;

Function LowerCase(C: Char): Char;
Function UpperCase(C: Char): Char;

Function LowerCase(S: String): String;
Function UpperCase(S: String): String;

Implementation

Uses SysUtils;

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

Function Random: Real;
Begin
  Random := System.Random;
End;

Function Random(Limit: Unsigned): Unsigned;
Begin
  Random := Unsigned(System.Random(Int64(Limit)));
End;

Function GetTickCount: Unsigned;
Begin
  GetTickCount := SysUtils.GetTickCount64 And MaxUint;
End;

Procedure Randomize;
Begin
  System.Randomize;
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
