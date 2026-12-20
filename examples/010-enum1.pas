(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program Enum1;

Var
  // PascalScript stores enumerated values as uppercase identifiers,
  // and Free Pascal stores them as is, so we need to define them as
  // uppercase to make the output the same
  AnsiColor: (BLACK, RED, GREEN, YELLOW, BLUE, MAGENTA, CYAN, WHITE);

Begin
  For AnsiColor := Black To White Do
    WriteLn('#', Ord(AnsiColor), ': ', AnsiColor);
  If Ord(BLACK)<>0 Then WriteLn('FAILED!');
  If Ord(WHITE)<>7 Then WriteLn('FAILED!');
End.
