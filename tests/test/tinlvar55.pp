{ mode objfpc: "for var x in [..]" over ordinal values iterates over a set, as an ordinary
  for loop does; so does the ordinary loop in mode delphi }
program tinlvar55;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Check(const aGot, aWant: ShortString; aCode: LongInt);
begin
  if aGot <> aWant then
    begin
      Writeln('check ', aCode, ': got ', aGot, ', expected ', aWant);
      Halt(aCode);
    end;
end;

procedure InObjFPC;
var
  s: ShortString;
begin
  s := '';
  for var c in ['c', 'a'] do
    s := s + c;
  Check(s, 'ac', 1);
end;

{$mode delphi}
{$modeswitch inlinevars}

procedure InDelphi;
var
  s: ShortString;
  c: AnsiChar;
begin
  s := '';
  for c in ['c', 'a'] do
    s := s + c;
  Check(s, 'ac', 2);
end;

begin
  InObjFPC;
  InDelphi;
  Writeln('ok');
end.
