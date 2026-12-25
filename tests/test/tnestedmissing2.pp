{ %FAIL }
{ %EXPECTMSGS=4042,10026 }
{ type arguments behind a nested type that is not declared yet }
program tnestedmissing2;

{$mode delphi}

type
  TBox = class
  public type
    PMissing = ^TBox.TMissing<Integer>;
  end;

begin
end.
