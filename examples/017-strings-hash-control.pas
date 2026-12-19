(*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*)
Program StringsHashControl;

Const
  EMPTY = '';
  HELLO = 'Hello, world!';
  QUOTE = '''';
  // Control characters
  BEL = #7;
  BS = ^H;
  HT = ^I;
  LF = #10;
  FF = #12;
  CR = #13;
  ESC = #&33;
  DEL = #&177;
  CRLF = #13#10;
  // Test characters
  K1 = LF;
  K2 = #65;        // 'A'
  K3 = #$42;       // 'B'
  K4 = #%01001010; // 'J'
  K5 = #%01101010; // 'j'
  K6 = #%1001;
  // Test strings
  K7 = 'First'#9'line'#10'Second'#9'line';
  K8 = 'First'^I'line'#10'Second'^i'line';
  K9 = #39'Dog'#39;
  // Additional edge cases
  K10 = #0;             // NUL
  K11 = #127;         // DEL
  K12 = 'It''s Pascal'; // It's Pascal
  K13 = #$41'BC';       // ABC
  K14 = #65'bc'#68;     // AbcD
  K15 = 'bc'#68;        // bcD
  SGR_RESET = #$1b'[0m';
  SGR_BOLD  = #$1b'[1m';
  SGR_REVERSE = #$1b'[7m';

Procedure WriteOkOrFailed(Condition: Boolean);
Begin
    Write(' => ');
    If Condition Then Write('OK!') Else Write('FAILED!');
    WriteLn;
End;

Begin
  Write('CRLF: ', Length(CRLF));                            WriteOkOrFailed(Length(CRLF)=2);
  Write('ESC: ',Ord(ESC));                                  WriteOkOrFailed(Ord(ESC)=27);
  Write('DEL: ',Ord(DEL));                                  WriteOkOrFailed(Ord(DEL)=127);
  Write(' K1: ', QUOTE,  K1, QUOTE, ' => #', Ord(K1));      WriteOkOrFailed(Ord(K1)=10);
  Write(' K2: ', QUOTE,  K2, QUOTE, ' => #', Ord(K2));      WriteOkOrFailed(Ord(K2)=65);
  Write(' K3: ', QUOTE,  K3, QUOTE, ' => #', Ord(K3));      WriteOkOrFailed(Ord(K3)=66);
  Write(' K4: ', QUOTE,  K4, QUOTE, ' => #', Ord(K4));      WriteOkOrFailed(Ord(K4)=74);
  Write(' K5: ', QUOTE,  K5, QUOTE, ' => #', Ord(K5));      WriteOkOrFailed(Ord(K5)=106);
  Write(' K6: ', QUOTE,  K6, QUOTE, ' => #', Ord(K6));      WriteOkOrFailed(Ord(K6)=9);
  Write(' K7: ', QUOTE,  K7, QUOTE, ' => ', Length(K7));    WriteOkOrFailed(Length(K7)=22);
  Write(' K8: ', QUOTE,  K8, QUOTE, ' => ', Length(K8));    WriteOkOrFailed(Length(K8)=22);
  Write(' K9: ', QUOTE,  K9, QUOTE, ' => ', Length(K9));    WriteOkOrFailed(Length(K9)=5);
  Write('K10: ', Ord(K10));                                 WriteOkOrFailed(Ord(K10)=0);
  Write('K11: ', QUOTE, K11, QUOTE, ' => #', Ord(K11));     WriteOkOrFailed(Ord(K11)=127);
  Write('K12: ', QUOTE, K12, QUOTE);                        WriteOkOrFailed(Length(K12)=11);
  Write('K13: ', QUOTE, K13, QUOTE);                        WriteOkOrFailed(Length(K13)=3);
  Write('K14: ', QUOTE, K14, QUOTE);                        WriteOkOrFailed(Length(K14)=4);
  Write('K15: ', QUOTE, K15, QUOTE);                        WriteOkOrFailed(Length(K15)=3);
  WriteLn(SGR_BOLD, 'BOLD', SGR_RESET);
  WriteLn;
  WriteLn(          SGR_REVERSE, '               ', LF, ' R E V E R S E ', LF, '               ', SGR_RESET);
  WriteLn;
  WriteLn(SGR_BOLD, SGR_REVERSE, '               ', LF, '    B O L D    ', LF, '               ', SGR_RESET);
  WriteLn;
End.
