{ %fail }
{ %expectmsgs=4011 }

{ an inline constant is not a constant expression: not an array bound (as in Delphi) }
program tinlvarf32;

{$mode delphi}
{$modeswitch inlinevars}

begin
  const n = 5;
  var a: array[0..n] of longint;
  a[0] := 1;
  writeln(high(a));
end.
