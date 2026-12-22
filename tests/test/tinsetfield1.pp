{ %opt=-O2 }
{ A set that is a field of a record kept in a register is read whole by "in",
  also for the ordinals from 8 up }
program tinsetfield1;

{$mode objfpc}
{$packenum 1}{$packset 1}

type
  TNine = (n0, n1, n2, n3, n4, n5, n6, n7, n8, n9, n10);
  TNines = set of TNine;                { 2 bytes }
  TBits = 0..31;
  TBitSet = set of TBits;               { 4 bytes }
  TSmall = record                       { 4 bytes }
    a: Word;
    s: TNines;
  end;
  TMiddle = record                      { 8 bytes }
    a: LongInt;
    s: TBitSet;
  end;
  TLarge = record                       { 16 bytes }
    a, b: LongInt;
    c: LongInt;
    s, t: TNines;
  end;

var
  Errors: LongInt = 0;

procedure Check(aGot, aWanted: Boolean; const aName: ShortString; aOrd: LongInt);
begin
  if aGot <> aWanted then
  begin
    writeln(aName, ' ', aOrd, ': ', aGot);
    Inc(Errors);
  end;
end;

function InSmall(const r: TSmall; x: TNine): Boolean; noinline;
begin
  Result := x in r.s;
end;

function InSmallConst(const r: TSmall): Boolean; noinline;
begin
  Result := n9 in r.s;
end;

function InMiddle(const r: TMiddle; x: TBits): Boolean; noinline;
begin
  Result := x in r.s;
end;

{ on Win64 a record of 4 or 8 bytes arrives in a register when it is passed by value }
function InSmallValue(r: TSmall; x: TNine): Boolean; noinline;
begin
  Result := x in r.s;
end;

function InSmallValueConst(r: TSmall): Boolean; noinline;
begin
  Result := n9 in r.s;
end;

function InMiddleValue(r: TMiddle; x: TBits): Boolean; noinline;
begin
  Result := x in r.s;
end;

function InLarge(const r: TLarge; x: TNine): Boolean; noinline;
begin
  Result := x in r.t;
end;

function GetOrd(aIdx: LongInt; out x: TNine): Boolean;
begin
  x := TNine(aIdx);
  Result := aIdx >= 0;
end;

{ the record is needed after a call }
function InEither(const r: TLarge; aLast: Boolean; aIdx: LongInt): Boolean; noinline;
var
  x: TNine;
begin
  Result := False;
  if not GetOrd(aIdx, x) then
    Exit;
  if aLast then
    Result := x in r.t
  else
    Result := x in r.s;
end;

function MakeSmall: TSmall; noinline;
begin
  Result.a := 0;
  Result.s := [n1, n9];
end;

function LocalSmall(x: TNine): Boolean; noinline;
var
  r: TSmall;
begin
  r := MakeSmall;
  Result := x in r.s;
end;

var
  s: TSmall;
  m: TMiddle;
  l: TLarge;
  x: TNine;
  i: TBits;
begin
  s := MakeSmall;
  m.a := 0;
  m.s := [1, 9, 17, 30];
  l.a := 0; l.b := 0; l.c := 0; l.s := [n8]; l.t := [n1, n9];
  for x := Low(TNine) to High(TNine) do
  begin
    Check(InSmall(s, x), (x = n1) or (x = n9), 'small', Ord(x));
    Check(InLarge(l, x), (x = n1) or (x = n9), 'large', Ord(x));
    Check(InSmallValue(s, x), (x = n1) or (x = n9), 'small by value', Ord(x));
    Check(LocalSmall(x), (x = n1) or (x = n9), 'local', Ord(x));
    Check(InEither(l, True, Ord(x)), (x = n1) or (x = n9), 'last', Ord(x));
    Check(InEither(l, False, Ord(x)), x = n8, 'first', Ord(x));
  end;
  for i := Low(TBits) to High(TBits) do
  begin
    Check(InMiddle(m, i), (i = 1) or (i = 9) or (i = 17) or (i = 30), 'middle', i);
    Check(InMiddleValue(m, i), (i = 1) or (i = 9) or (i = 17) or (i = 30), 'middle by value', i);
  end;
  Check(InSmallConst(s), True, 'constant', 9);
  Check(InSmallValueConst(s), True, 'constant by value', 9);
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.
