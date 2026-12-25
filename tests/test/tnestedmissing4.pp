{ %FAIL }
{ %EXPECTMSGS=4042,10026 }
{ the type arguments belong to the missing type, not to the class around it }
program tnestedmissing4;

{$mode delphi}

type
  TBox = class
  end;
  TBox<T> = class
  end;

  PMissing = ^tnestedmissing4.TBox.TMissing<Integer>;

begin
end.
