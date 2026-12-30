{ the elements of an array constructor that starts with a character are strings if one of the others
  is a string, wherever the characters are }
program tinlvar43;

{$mode delphi}
{$modeswitch inlinevars}

var
  Failed: LongInt = 0;

procedure Check(const aRow: ShortString; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('failed: ', aRow);
      Inc(Failed);
    end;
end;

function K(const v: AnsiChar): ShortString; overload; begin Result := 'AnsiChar'; end;
function K(const v: WideChar): ShortString; overload; begin Result := 'WideChar'; end;
function K(const v: ShortString): ShortString; overload; begin Result := 'ShortString'; end;
function K(const v: AnsiString): ShortString; overload; begin Result := 'AnsiString'; end;
function K(const v: UnicodeString): ShortString; overload; begin Result := 'UnicodeString'; end;

procedure ModeDelphi;
var
  C: AnsiChar;
  W: WideChar;
  S: string[5];
  A: AnsiString;
  U: UnicodeString;
begin
  C := 'v';
  W := 'w';
  S := 'short';
  A := 'ansi';
  U := 'unicode';
  var a1 := ['a', 'bob', 'carol'];
  Check('first', (K(a1[0]) = 'AnsiString') and (Length(a1) = 3) and
    (a1[0] = 'a') and (a1[1] = 'bob') and (a1[2] = 'carol'));
  var a2 := ['bob', 'a', 'carol'];
  Check('middle', (K(a2[0]) = 'AnsiString') and (Length(a2) = 3) and
    (a2[0] = 'bob') and (a2[1] = 'a') and (a2[2] = 'carol'));
  var a3 := ['bob', 'carol', 'a'];
  Check('last', (K(a3[0]) = 'AnsiString') and (Length(a3) = 3) and
    (a3[0] = 'bob') and (a3[1] = 'carol') and (a3[2] = 'a'));
  var a4 := ['a', 'b', 'carol'];
  Check('two characters first', (K(a4[0]) = 'AnsiString') and (a4[1] = 'b') and (a4[2] = 'carol'));
  var a5 := ['a', ''];
  Check('an empty string', (K(a5[0]) = 'AnsiString') and (a5[0] = 'a') and (a5[1] = ''));
  var a6 := ['a', 'b'];
  Check('only characters', (K(a6[0]) = 'AnsiChar') and (a6[1] = 'b'));
  var b1 := [C, 'bob'];
  Check('[C, ''bob'']', (K(b1[0]) = 'AnsiString') and (b1[0] = 'v') and (b1[1] = 'bob'));
  var b2 := ['a', S];
  Check('[''a'', S]', (K(b2[0]) = 'ShortString') and (b2[0] = 'a') and (b2[1] = 'short'));
  var b3 := ['a', A];
  Check('[''a'', A]', (K(b3[0]) = 'AnsiString') and (b3[0] = 'a') and (b3[1] = 'ansi'));
  var b4 := ['a', U];
  Check('[''a'', U]', (K(b4[0]) = 'UnicodeString') and (b4[0] = 'a') and (b4[1] = 'unicode'));
  var b5 := [W, 'bob'];
  Check('[W, ''bob'']', (K(b5[0]) = 'UnicodeString') and (b5[0] = 'w') and (b5[1] = 'bob'));
  var b6 := ['a', S, A, U];
  Check('[''a'', S, A, U]', (K(b6[0]) = 'UnicodeString') and (b6[1] = 'short') and
    (b6[2] = 'ansi') and (b6[3] = 'unicode'));
  var Joined: AnsiString := '';
  for var E in ['a', 'bob', 'carol'] do
    begin
      Check('for var in', K(E) = 'AnsiString');
      Joined := Joined + E + ';';
    end;
  Check('for var in, values', Joined = 'a;bob;carol;');
end;

begin
  ModeDelphi;
  if Failed <> 0 then
    Halt(1);
  Writeln('ok');
end.
