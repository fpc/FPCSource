{ %fail }
{ %expectmsgs=5002 }

{ mode FPC: as tinlvarf45, an inline variable in a with statement cannot have the name of a
  field of its record }
program tinlvarf48;

{$mode fpc}
{$modeswitch inlinevars}

type
  TRec = record
    Count: longint;
  end;

var
  r: TRec;

begin
  r.Count := 0;
  with r do
  begin
    var Count := 1;
    Count := 2;
  end;
end.
