program tinlvar18;

{ an inline variable inferred as Delphi 13.2 infers it: UInt64 with Int64 is UInt64; an array
  constructor of a variable keeps the variable's type, one of constants is typed by them; a for
  counter between a narrow and a wide character is wide }

{$mode delphi}
{$modeswitch inlinevars}

var
  gFailed: LongInt = 0;

procedure Check(const aExpr: String; aGot, aWant: Int64);
begin
  if aGot <> aWant then
    begin
      Writeln(aExpr, ': got ', aGot, ', expected ', aWant);
      Inc(gFailed);
    end;
end;

function IsQWord(const v: QWord): Boolean; overload;
begin
  Result := True;
end;

function IsQWord(const v: Int64): Boolean; overload;
begin
  Result := False;
end;

procedure Run;
var
  q: QWord;
  j: Int64;
  b: Byte;
  ss: ShortString;
  ac: AnsiChar;
  n: LongInt;
begin
  q := 5;
  j := 1;
  b := 9;
  ss := 'x';
  ac := 'a';
  var x1 := q + j;
  Check('q + j is a QWord', Ord(IsQWord(x1)), 1);
  Check('q + j', x1, 6);
  var x2 := j + q;
  Check('j + q is a QWord', Ord(IsQWord(x2)), 1);
  var a1 := [b];
  Check('[b] element size', SizeOf(a1[0]), 1);
  Check('[b] element', a1[0], 9);
  var a2 := [ss];
  Check('[ss] element size', SizeOf(a2[0]), SizeOf(ShortString));
  var a3 := [ac];
  Check('[ac] element size', SizeOf(a3[0]), 1);
  var a4 := [1, 2];
  Check('[1, 2] element size', SizeOf(a4[0]), 4);
  var a5 := ['ab', 'c'];
  Check('[''ab'', ''c''] element size', SizeOf(a5[0]), SizeOf(String));
  for var e in [b] do
    Check('for e in [b] size', SizeOf(e), 1);
  n := 0;
  for var c := AnsiChar('a') to #$0100 do
    begin
      if n = 0 then
        Check('for c := AnsiChar(''a'') to #$0100 size', SizeOf(c), 2);
      Inc(n);
    end;
  Check('for c := AnsiChar(''a'') to #$0100 iterations', n, $0100 - Ord('a') + 1);
end;

begin
  Run;
  if gFailed <> 0 then
    Halt(1);
  Writeln('ok');
end.
