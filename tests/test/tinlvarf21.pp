{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot redeclare a routine-level variable }
program tinlvarf21;

{$mode delphi}
{$modeswitch inlinevars}

procedure p;
var
  i: longint;
begin
  i := 0;
  var i := 1;
  writeln(i);
end;


begin
  p;
end.
