{ %FAIL }
{ %EXPECTMSGS=5002 }
{ the elements of an anonymous enumeration are declared in the routine's scope: one named like
  an inline variable of an enclosing block is a duplicate (as in Delphi) }
program tinlvarf2;

{$mode delphi}
{$modeswitch inlinevars}

procedure P;
begin
  var aA := 1;
  begin
    var x: array[(aA, aB)] of Integer;
    x[aB] := aA;
  end;
end;

begin
  P;
end.
