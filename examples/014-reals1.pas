(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe 'CHiPs' Petit <chips44@gmail.com>
    WriteLn(' ', R);
    SPDX-License-Identifier: LGPL-3.0-or-later
    WriteLn(' ', R);
*)
Program RealValues;
Uses
    FreePascalCompatibility32;
Var
    R: Real;
Begin
    WriteLn(                 '           1234567890123456');
    R := MinReal;    WriteLn('MinReal    ', R:16:9);
    R := MaxReal;    WriteLn('MaxReal    ', R{:16});
    R := EpsReal;    WriteLn('EpsReal    ', R:16:9);
    R := Pi;         WriteLn('Pi         ', R:16:9);
    R := 1.23456789; WriteLn('1.23456789 ', R:16:6);
    R := 123.;       WriteLn('123.       ', R:16:6);
    R := 123.45;     WriteLn('123.45     ', R:16:6);
    R := 1e2;        WriteLn('1e2        ', R:16:6);
    R := 2e+2;       WriteLn('2e+2       ', R:16:6);
    R := 3e-2;       WriteLn('3e-2       ', R:16:6);
    R := 1.2E34;     WriteLn('1.2E34     ', R{:16});
    R := 1.2E+34;    WriteLn('1.2E+34    ', R{:16});
    R := 1.2E-34;    WriteLn('1.2E-34    ', R{:16});
    R := 123.45E-34; WriteLn('123.45E-34 ', R{:16});
    R := 123.45E+34; WriteLn('123.45E+34 ', R{:16});
    R := 123.456E34; WriteLn('123.456E34 ', R{:16});
    // These one fail:
    // R := 1.2e;       WriteLn('1.2e       ', R{:16:9});
    // R := 1.2e-;      WriteLn('1.2e-      ', R{:16:9});
    // R := 1.2e--34;   WriteLn('1.2e--34   ', R{:16:9});
    // R := 1.2e+-34;   WriteLn('1.2e+-34   ', R{:16:9});
    // R := 123..45E34; WriteLn('123..45E34 ', R{:16:9});
    // R := 1.23456E78; WriteLn('1.23456E78 ', R{:16:9});
End.
