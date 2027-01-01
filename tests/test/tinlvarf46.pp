{ %fail }
{ %expectmsgs=5002 }

{ mode ObjFPC: the variable of a for var loop in a with statement cannot have the name of a
  member, here a property of an ancestor }
program tinlvarf46;

{$mode objfpc}
{$modeswitch inlinevars}

type
  TBase = class
  private
    FCount: longint;
  public
    property Count: longint read FCount;
  end;

  TObj = class(TBase)
  end;

var
  o: TObj;

begin
  o := TObj.Create;
  with o do
    for var Count := 1 to 3 do
      writeln(Count);
  o.Free;
end.
