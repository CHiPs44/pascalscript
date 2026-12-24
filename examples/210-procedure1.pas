(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2025 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program ExampleProcedure0;

Uses
    FreePascalCompatibility32;

Var
    I: Integer;

{ No parameters, no parenthesis, with nested procedures }
Procedure Procedure0a;
    Var
        J: Integer;
    Procedure NestedProcedure;
        Procedure InnerNestedProcedure;
        Var
            K: Integer;
        Begin
            K := 42;
            WriteLn('            This is InnerNestedProcedure I=', I, ' J=', J, ' K=', K);
        End;
    Begin
        WriteLn('        This is NestedProcedure I=', I, ' J=', J);
        { FPC does not allow a non-local variable as For loop counter }
        J := 1;
        While J <= 3 Do
        Begin
            InnerNestedProcedure;
            J := J + 1;
        End;
        WriteLn('        This is NestedProcedure I=', I, ' J=', J);
    End;
Begin
    WriteLn('    This is Procedure0a I=', I);
    J := 123;
    NestedProcedure;
    WriteLn('    This is Procedure0a I=', I);
End;

{ No parameters, with parentheses }
Procedure Procedure0b();
Begin
    WriteLn('    This is Procedure0b I=', I);
End;

Begin
    WriteLn('Nested procedures with variables');
    WriteLn('----------------------------------------------------------------------');
    I := 0;
    For I := 1 to 2 Do
    Begin
        WriteLn('Begin I=', I);
        Procedure0a;
        Procedure0b();
        WriteLn('End   I=', I);
    End;
    WriteLn('----------------------------------------------------------------------');
End.
