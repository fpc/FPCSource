{ %fail }
{ %expectmsgs=3203 }

{ inline constants need the inlinevars modeswitch, which mode objfpc does not enable }
program tinlvarf29;

{$mode objfpc}

begin
  const c = 1;
  writeln(c);
end.
