{ as tinlvar53, in mode delphiunicode }
program tinlvar54;

{$mode delphiunicode}
{$modeswitch inlinevars}

var
  Failed: LongInt = 0;

procedure Check(const aRow, aGot, aWant: ShortString);
begin
  if aGot <> aWant then
    begin
      Writeln(aRow, ': got ', aGot, ', expected ', aWant);
      Inc(Failed);
    end;
end;

function K(const v: AnsiChar): ShortString; overload; begin Result := 'AnsiChar'; end;
function K(const v: WideChar): ShortString; overload; begin Result := 'WideChar'; end;

procedure Run;
var
  s: ShortString;
begin
  s := '';
  for var c in ['c', 'a', 'a'] do
    begin
      Check('type of a character', K(c), 'WideChar');
      s := s + AnsiChar(c);
    end;
  Check('characters', s, 'caa');
  s := '';
  for var c: Char in ['c', 'a', 'a'] do
    s := s + AnsiChar(c);
  Check('declared type', s, 'caa');
  s := '';
  for var c in ['c', 'a'..'b'] do
    s := s + AnsiChar(c);
  Check('a range makes a set', s, 'abc');
  s := '';
  for var i in [3, 1, 1] do
    s := s + AnsiChar(Ord('0') + i);
  Check('integers', s, '311');
end;

begin
  Run;
  if Failed <> 0 then
    Halt(1);
  Writeln('ok');
end.
