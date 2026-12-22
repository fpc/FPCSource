{ %OPT=-gt }

{ local variable trashing (-gt) leaves an inline constant alone: it cannot be assigned }
program tinlvar35;

{$mode delphi}
{$modeswitch inlinevars}

function p(n: longint): longint;
begin
  const c = 1;
  const d: longint = n * 2;
  var v := 3;
  result := c + d + v;
end;

begin
  if p(5) <> 14 then
    halt(1);
end.
