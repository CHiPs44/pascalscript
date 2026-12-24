(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2025 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program RandomExample;

Uses
    FreePascalCompatibility32;

Const
    MaxD20 = 99;
    MaxRandom = 99;

Var
    I: Integer;
    D20, Min, Max, Total: Integer;
    R, MinR, MaxR, TotalR: Real;

Begin
    WriteLn('PascalScript Random Number Generation Example');
    WriteLn('--------------------------------------------------------------------------------');
    WriteLn('Seeding Random Number Generator...');
    Randomize;
    WriteLn('--------------------------------------------------------------------------------');
    WriteLn(MaxD20 + 1, ' random d20 rolls:');
    Min := MaxInt;
    Max := 0;
    Total := 0;
    For I := 0 To MaxD20 Do
    Begin
        D20 := Random(10 + 10) + 1;
        Write(I:2, ': ', D20:2);
        If (I > 0) And ((I + 1) Mod 10 = 0) Then WriteLn Else Write(' ');
        if D20 < Min Then Min := D20;
        if D20 > Max Then Max := D20;
        Total := Total + D20;
    End;
    WriteLn('Min=', Min, ', Max=', Max, ', Total=', Total, ' Mean=', Total / (MaxD20 + 1));
    WriteLn('--------------------------------------------------------------------------------');
    WriteLn(MaxRandom + 1, ' random real numbers [0.0..1.0):');
    MinR := MaxReal;
    MaxR := 0.0;
    TotalR := 0;
    For I := 0 To MaxRandom Do
    Begin
        If I Mod 2 = 0 Then R := Random Else R := Random();
        If I < 10 Then Write(' ');
        Write(I, ': ', R:10:9);
        If (I+1) Mod 5 = 0 Then WriteLn Else Write(' ');
        if R < MinR Then MinR := R;
        if R > MaxR Then MaxR := R;
        TotalR := TotalR + R;
    End;
    WriteLn('Min=', MinR, ', Max=', MaxR, ', Mean=', TotalR / (MaxRandom + 1));
    WriteLn('--------------------------------------------------------------------------------');
    WriteLn('Random real d6:');
    R := Random(6) + 1.0;
    WriteLn('R=', R:10:9);
    R := 1 + Random(6);
    WriteLn('R=', R:10:9);
    R := Random(6) + 1.0;
    WriteLn('R=', R:10:9);
    WriteLn('--------------------------------------------------------------------------------');
    WriteLn('OK!');
End.
