{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot redeclare one of an enclosing block }
program tinlvarf18;

{$mode delphi}

begin
  var i := 1;
  begin
    var i := 2;
    writeln(i);
  end;
end.
