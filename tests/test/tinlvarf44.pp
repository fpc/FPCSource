{ %fail }
{ %expectmsgs=5002 }

{ mode ObjFPC: an inline variable in a with statement cannot have the name of a field of its
  class, which would hide the variable }
program tinlvarf44;

{$mode objfpc}
{$modeswitch inlinevars}

type
  TObj = class
    Count: longint;
  end;

var
  o: TObj;

begin
  o := TObj.Create;
  with o do
  begin
    var Count := 1;
    Count := 2;
  end;
  o.Free;
end.
