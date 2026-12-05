(*
        This file is part of the PascalScript Pascal interpreter.
        SPDX-FileCopyrightText: 2026 Christophe 'CHiPs' Petit <chips44@gmail.com>
        SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program Enum1;

Var
    AnsiColor: (Black, Red, Green, Yellow, Blue, Magenta, Cyan, White);
    // Buffer: String;

Begin
    // AnsiColor := Yellow;
    // Buffer := 'tatata';
    // WriteStr(Buffer, 'AnsiColor=', AnsiColor);
    // WriteLn(Length(Buffer));
    // WriteLn('''', Buffer, '''');
    For AnsiColor := Black To White Do
    Begin
        WriteLn('#', Ord(AnsiColor), ' ', AnsiColor);
    End;
End.
