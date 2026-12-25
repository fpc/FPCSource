{ %FAIL }
{ %EXPECTMSGS=5000,10026 }
{ "specialize" with a nested type that does not exist }
program tnestedmissing3;

{$mode objfpc}

type
  TBox = class
  end;

var
  P: ^TBox.specialize TMissing<Integer>;
begin
end.
