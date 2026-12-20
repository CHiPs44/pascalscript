(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2025 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program Example13BigLoops;

Uses
    FreePascalCompatibility32;

Const
  MaxLoops = 1000000;

Var
  I: Integer;
  R: Real;
  Start, Finish: Unsigned;
  T1For, T2For: Unsigned;
  T1While, T2While: Unsigned;
  T1Repeat, T2Repeat: Unsigned;

Begin
  WriteLn('Starting big loops...');
  Start := GetTickCount();

  T1For := GetTickCount();
  For I := 1 To MaxLoops Do
  Begin
  End;
  T2For := GetTickCount();

  T1Repeat := GetTickCount();
  I := 1;
  Repeat
    I := I + 1;
  Until I > MaxLoops;
  T2Repeat := GetTickCount();

  T1While := GetTickCount();
  I := 1;
  While I <= MaxLoops Do
  Begin
    I := I + 1;
  End;
  T2While := GetTickCount();

  Finish := GetTickCount();

  // Convert MaxLoops to Real so it displays in scientific notation
  R := MaxLoops;
  WriteLn('PascalScript - Comparison of execution times for ', R,' iterations:');
  WriteLn(' - for    : ', T2For    - T1For   , ' ms');
  WriteLn(' - repeat : ', T2Repeat - T1Repeat, ' ms');
  WriteLn(' - while  : ', T2While  - T1While , ' ms');

  WriteLn('Finished big loops.');
  WriteLn('Overall time: ', Finish - Start, ' ms');
  WriteLn('OK!');
End.
