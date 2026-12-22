{ %fail }
{ %expectmsgs=5000 }

{ an inline variable declared as the single statement of a with is not visible after it }
program tinlvarf36;

{$mode delphi}
{$modeswitch inlinevars}

type
  trec = record
    x: longint;
  end;

var
  r: trec;

begin
  r.x := 1;
  with r do
    var i := x;
  writeln(i);
end.
