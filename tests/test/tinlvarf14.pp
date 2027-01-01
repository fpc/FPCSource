{ %fail }
{ %expectmsgs=3203 }

{ inline declarations need the inlinevars modeswitch, which mode objfpc does not enable }
program tinlvarf14;

{$mode objfpc}

begin
  var i := 1;
  writeln(i);
end.
