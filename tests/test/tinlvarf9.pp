{ %fail }
{ %expectmsgs=3381 }

{ an inline variable declaration naming more than one variable cannot initialize them }
program tinlvarf9;

{$mode delphi}
{$modeswitch inlinevars}

begin
  var a, b: longint := 1;
  writeln(a + b);
end.
