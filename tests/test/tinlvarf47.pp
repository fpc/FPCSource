{ %fail }
{ %expectmsgs=5002 }

{ mode ObjFPC: an inline variable in nested with statements cannot have the name of a member
  of the outer one }
program tinlvarf47;

{$mode objfpc}
{$modeswitch inlinevars}

type
  TOuter = record
    Count: longint;
  end;

  TInner = record
    Size: longint;
  end;

var
  a: TOuter;
  b: TInner;

begin
  a.Count := 0;
  b.Size := 0;
  with a do
    with b do
    begin
      var Count := 1;
      Size := Count;
    end;
end.
