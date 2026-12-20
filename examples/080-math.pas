(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2025 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program MathExample; { With UTF-8 chars for fun! }

Uses
  FreePascalCompatibility32, Math;

// use an intermediate variable so FPC displays Single values instead of Double
Var
    R: Real;

Begin
    WriteLn('Math constants and functions');
    WriteLn('--------------------------------------------------------------------------------');
    R := EpsReal        ; WriteLn('01: ε         = ', R   :1:6 );
    R := MinReal        ; WriteLn('02: Min       = ', R   :1:6 );
    R := MaxReal        ; WriteLn('03: Max       = ', R  {:1:6});
    R := 1.23456789E+34 ; WriteLn('04: 1.2E+34   = ', R  {:1:6});
    R := 1.23456789e-34 ; WriteLn('05: 1.2e-34   = ', R   :1:6 );
    R := Abs(-1/3)      ; WriteLn('06: | -1/3 |  = ', R   :1:6 );
    R := 1.0/3.0        ; WriteLn('07: 1.0/3.0   = ', R   :1:6 );
    R := Pi             ; WriteLn('08: π         = ', R   :1:6 );
    R := Trunc(Pi)      ; WriteLn('09: trunc(π)  = ', R   :1:6 );
    R := Frac(Pi)       ; WriteLn('10: frac(π)   = ', R   :1:6 );
    R := Round(Pi)      ; WriteLn('11: round(π)  = ', R   :1:6 );
    R := Sin(Pi / 4.0)  ; WriteLn('12: sin(π/4)  = ', R   :1:6 );
    R := Cos(Pi / 4.0)  ; WriteLn('13: cos(π/4)  = ', R   :1:6 );
    R := Tan(Pi / 4.0)  ; WriteLn('14: tan(π/4)  = ', R   :1:6 );
    R := ArcTan(1.0)    ; WriteLn('15: atn(1)    = ', R   :1:6 );
    R := Sqr(999.0)     ; WriteLn('16: 999²      = ', R   :1:6 );
    R := Sqrt(2.0)      ; WriteLn('17: √2        = ', R   :1:6 );
    R := Sqrt(2.0) / 2.0; WriteLn('18: √2/2      = ', R   :1:6 );
    R := Exp(1.0)       ; WriteLn('19: ℇ         = ', R   :1:6 );
    R := Round(Exp(1.0)); WriteLn('20: round(ℇ)  = ', R   :1:6 );
    R := Trunc(Exp(1.0)); WriteLn('21: trunc(ℇ)  = ', R   :1:6 );
    R := Frac(Exp(1.0)) ; WriteLn('22: frac(ℇ)   = ', R   :1:6 );
    R := Ln(3.0)        ; WriteLn('23: ln(3)     = ', R   :1:6 );
    R := Log10(3.0)     ; WriteLn('24: log10(3)  = ', R   :1:6 );
    R := Log2(3.0)      ; WriteLn('25: log2(3)   = ', R   :1:6 );
    R := LogN(10.0, 3.0); WriteLn('26: logn(10,3)= ', R   :1:6 );
    R := LogN(2.0, 3.0) ; WriteLn('27: logn(2,3) = ', R   :1:6 );
    R := Power(1.2, 3.4); WriteLn('28: 1.2^3.4   = ', R   :1:6 );
    WriteLn('--------------------------------------------------------------------------------');
    WriteLn('OK!');
End.
