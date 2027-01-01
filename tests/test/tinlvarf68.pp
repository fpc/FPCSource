{ %fail }
{ %expectmsgs=3203 }

{ there is no inline threadvar }
program tinlvarf68;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  threadvar x: LongInt;
end;

begin
  Test;
end.
