{ %fail }
{ %expectmsgs=3203 }

{ inline declarations need the inlinevars modeswitch }
program tinlvarf14;

{$mode delphi}

begin
  var i := 1;
  writeln(i);
end.
