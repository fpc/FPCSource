{ %FAIL }
{ %EXPECTMSGS=5000,10026 }
{ type arguments behind a nested type that does not exist }
program tnestedmissing1;

{$mode delphi}

type
  TBox = class
  end;

var
  P: ^TBox.TMissing<Integer>;
begin
end.
