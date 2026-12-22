{ %fail }
{ %expectmsgs=3203 }

{ inline constants need the inlinevars modeswitch }
program tinlvarf29;

{$mode delphi}

begin
  const c = 1;
  writeln(c);
end.
