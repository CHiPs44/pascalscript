(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program Enum1;

Var
    AnsiColor: (Black, Red, Green, Yellow, Blue, Magenta, Cyan, White);

Begin
    For AnsiColor := Black To White Do
    Begin
        Write('#', Ord(AnsiColor), ': ');
        // PascalScript stores enumerated values as uppercase identifiers,
        // and Free Pascal stores them as is,
        // so we need to do the following to make the output the same
        // for both PascalScript and Free Pascal:
        If AnsiColor = Black   Then Write('Black  ') Else
        If AnsiColor = Red     Then Write('Red    ') Else
        If AnsiColor = Green   Then Write('Green  ') Else
        If AnsiColor = Yellow  Then Write('Yellow ') Else
        If AnsiColor = Blue    Then Write('Blue   ') Else
        If AnsiColor = Magenta Then Write('Magenta') Else
        If AnsiColor = Cyan    Then Write('Cyan   ') Else
        If AnsiColor = White   Then Write('White  ');
        Writeln;
    End;
End.
