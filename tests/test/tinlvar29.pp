{ "mod" in an expression that gives an inline variable its type, with ISO's remainder, which is never
  negative }
program tinlvar29;

{$mode objfpc}
{$modeswitch inlinevars}
{$modeswitch isomod}

var
  A, B: longint;
  C: byte;
begin
  A := -7;
  B := 3;
  C := 4;
  var X := A mod B;
  if (X <> 2) or (SizeOf(X) <> SizeOf(longint)) then
    Halt(1);
  var Y := A mod C + 1;
  if (Y <> 2) or (SizeOf(Y) <> SizeOf(longint)) then
    Halt(2);
  var Z := -7 mod 3;
  if (Z <> 2) or (SizeOf(Z) <> SizeOf(longint)) then
    Halt(3);
  for var I := 0 to A mod B do
    X := I;
  if X <> 2 then
    Halt(4);
  Writeln('ok');
end.