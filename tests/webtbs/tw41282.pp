{ %OPT=-O2 }
{ a string parameter that is only used in a nested routine }
program tw41289;

{$mode delphi}

procedure Outer(var s: ShortString);

  procedure Inner;
  begin
    s := 'abc';
  end;

begin
  Inner;
end;

var
  s: ShortString;
begin
  Outer(s);
  if s <> 'abc' then
    Halt(1);
end.
