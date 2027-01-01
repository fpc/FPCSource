{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot redeclare a parameter }
program tinlvarf23;

{$mode delphi}

procedure p(a: longint);
begin
  var a := 1;
  writeln(a);
end;


begin
  p(0);
end.
