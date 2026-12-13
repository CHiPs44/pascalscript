(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program IncDec;

Var
  I: Integer;
  U: Unsigned;

Begin
  I := 0;
  WriteLn('I=', I);
  Inc(I);
  WriteLn('I=', I);
End.
