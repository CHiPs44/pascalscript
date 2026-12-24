{ cf. https://www.freepascal.org/docs-html/current/rtl/system/odd.html }

Program Example43;

{ Program to demonstrate the Odd function. }

Begin
  If Odd(1) Then
    Writeln('Everything OK with 1 !');
  If Not Odd(2) Then
    Writeln('Everything OK with 2 !');
End.
