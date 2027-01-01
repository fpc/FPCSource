{ %fail }
{ %expectmsgs=3383 }

{ outside the Delphi modes an inline variable cannot be the single statement of a with }
program tinlvarf91;

{$mode objfpc}
{$modeswitch inlinevars}

type
  trec = record
    x: longint;
  end;

var
  r: trec;

begin
  r.x := 1;
  with r do var i := x;
end.
