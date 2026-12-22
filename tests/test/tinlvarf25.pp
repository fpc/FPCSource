{ %fail }
{ %expectmsgs=5002 }

{ an inline variable of the main program block cannot redeclare a global of the program }
program tinlvarf25;

{$mode delphi}
{$modeswitch inlinevars}

var
  g: longint;

begin
  g := 0;
  var g := 1;
  writeln(g);
end.
