{ %fail }
{ %expectmsgs=5002 }

{ mode ObjFPC: an inline variable in a with statement cannot have the name of a field of its
  record }
program tinlvarf45;

{$mode objfpc}
{$modeswitch inlinevars}

type
  TRec = record
    Count: longint;
  end;

procedure Run;
var
  r: TRec;
begin
  r.Count := 0;
  with r do
  begin
    var Count: boolean;
    Count := true;
  end;
end;

begin
  Run;
end.
