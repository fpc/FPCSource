{ %fail }
{ %expectmsgs=4028 }

{ an inline constant without storage has no address }
program tinlvarf57;

{$mode objfpc}
{$modeswitch inlinevars}

var
  p: pointer;
begin
  const K = 50;
  p := @K;
end.
