(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program IncDec;

Uses
  FreePascalCompatibility32;

Type
  // see examples/010-enum1.pas for uppercase definition
  Enum = (ONE, TWO, THREE);

Var
  I: Integer;
  U: Unsigned;
  C: Char;
  E: Enum;
  A: Array[1..2] Of Integer;

Begin
  WriteLn('Integer');
  I := 42;      WriteLn('1. I     = ', I);
  Inc(I);       WriteLn('2. I + 1 = ', I);
  Dec(I);       WriteLn('3. I - 1 = ', I);
  If I<>42 Then WriteLn('FAILED!');

  WriteLn('Unsigned');
  U := 42;      WriteLn('1. U     = ', U);
  Inc(U);       WriteLn('2. U + 1 = ', U);
  Dec(U);       WriteLn('3. U - 1 = ', U);
  If U<>42 Then WriteLn('FAILED!');

  WriteLn('Char');
  C := 'A';     WriteLn('1. C     = ', C);
  Inc(C);       WriteLn('2. C + 1 = ', C);
  Inc(C);       WriteLn('3. C + 1 = ', C);
  Inc(C);       WriteLn('4. C + 1 = ', C);
  Dec(C);       WriteLn('5. C - 1 = ', C);
  Dec(C);       WriteLn('6. C - 1 = ', C);
  Dec(C);       WriteLn('7. C - 1 = ', C);
  If C<>'A' Then WriteLn('FAILED!');

  WriteLn('Enum');
  E := Two;     WriteLn('1. E     = ', E);
  Inc(E);       WriteLn('2. E + 1 = ', E);
  Dec(E);       WriteLn('3. E - 1 = ', E);
  If E<>Two Then WriteLn('FAILED!');

  WriteLn('Array');
  A[1] := 40;
  Inc(A[1]);
  Inc(A[1], 2);
  If A[1]<>43 Then WriteLn('FAILED!');

  WriteLn('Integer + Amount');
  I := 42;      WriteLn('1. I     = ', I);
  Inc(I,  9);   WriteLn('2. I + 9 = ', I);
  Dec(I,  9);   WriteLn('3. I - 9 = ', I);
  Dec(I, -9);   WriteLn('4. I + 9 = ', I);
  Inc(I, -9);   WriteLn('5. I - 9 = ', I);
  If I<>42 Then WriteLn('FAILED!');
  // This fails with range checking on, and prints -2147483648 when off in 32 bits mode
  // I := MaxInt - 9;
  // Inc(I, 8);
  // Inc(I);
  // Inc(I);
  // WriteLn(I);
End.
