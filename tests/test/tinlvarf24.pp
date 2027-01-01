{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot redeclare the function result }
program tinlvarf24;

{$mode delphi}

function f: longint;
begin
  var result := 1;
  writeln(result);
end;


begin
  f;
end.
