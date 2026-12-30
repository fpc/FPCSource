{ mode delphi: "for var x in [..]" iterates over an array, in the written order and with
  duplicates, unless the constructor has a range: then it is a set }
program tinlvar53;

{$mode delphi}
{$modeswitch inlinevars}

type
  TEnum = (eA, eB, eC);

  TGen<T> = class
    class function Join(const a, b: T): LongInt; static;
  end;

var
  Failed: LongInt = 0;
  Calls: LongInt = 0;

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

function N(aValue: LongInt): ShortString;
begin
  Str(aValue, Result);
  Result := Result + ';';
end;

function Next: LongInt;
begin
  Inc(Calls);
  Result := 10 - Calls;
end;

class function TGen<T>.Join(const a, b: T): LongInt;
begin
  Result := 0;
  for var x in [b, a, a] do
    Result := Result * 10 + Ord(x);
end;

procedure Chars;
var
  s: ShortString;
  c1, c2: AnsiChar;
begin
  s := '';
  for var c in ['c', 'a', 'a'] do
    begin
      Check('type of a character', K(c), 'AnsiChar');
      s := s + c;
    end;
  Check('characters', s, 'caa');
  s := '';
  for var c in ['a'] do
    s := s + c;
  Check('one character', s, 'a');
  s := '';
  for var c: Char in ['c', 'a', 'a'] do
    s := s + c;
  Check('declared type', s, 'caa');
  c1 := 'z';
  c2 := 'b';
  s := '';
  for var c in [c1, c2, c1] do
    s := s + c;
  Check('character variables', s, 'zbz');
  s := '';
  for var c in ['c', 'a'..'b'] do
    s := s + c;
  Check('a range makes a set', s, 'abc');
  s := '';
  for var c: Char in ['c', 'a'..'b'] do
    s := s + c;
  Check('a range makes a set, declared type', s, 'abc');
end;

procedure Others;
var
  s: ShortString;
begin
  s := '';
  for var i in [3, 1, 1] do
    s := s + N(i);
  Check('integers', s, '3;1;1;');
  s := '';
  for var i in [300, 1, -5] do
    s := s + N(i);
  Check('integers no set can have', s, '300;1;-5;');
  s := '';
  for var i: Byte in [3, 1, 1] do
    s := s + N(i);
  Check('integers, declared type', s, '3;1;1;');
  s := '';
  for var e in [eC, eA, eA] do
    s := s + N(Ord(e));
  Check('enum values', s, '2;0;0;');
  s := '';
  for var e in [eC, eA..eB] do
    s := s + N(Ord(e));
  Check('enum values and a range', s, '0;1;2;');
  s := '';
  for var b in [True, False, True] do
    s := s + N(Ord(b));
  Check('booleans', s, '1;0;1;');
  s := '';
  for var i in [Next, Next, Next] do
    s := s + N(i);
  Check('function calls', s, '9;8;7;');
  Check('each called once', N(Calls), '3;');
  s := '';
  for var i in [5, 4, 3, 2, 1] do
    begin
      if i = 4 then
        Continue;
      if i = 2 then
        Break;
      s := s + N(i);
    end;
  Check('Break and Continue', s, '5;3;');
end;

begin
  Chars;
  Others;
  Check('generic, Byte', N(TGen<Byte>.Join(1, 2)), '211;');
  Check('generic, enum', N(TGen<TEnum>.Join(eB, eC)), '211;');
  if Failed <> 0 then
    Halt(1);
  Writeln('ok');
end.
