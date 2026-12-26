program tarray17;

{$mode objfpc}
{$modeswitch arrayoperators}
{$COperators on}

function CheckArray(aArr, aExpected: array of LongInt): Boolean;
var
  i: LongInt;
begin
  if Length(aArr) <> Length(aExpected) then
    Exit(False);
  for i := Low(aArr) to High(aArr) do
    if aArr[i] <> aExpected[i] then
      Exit(False);
  Result := True;
end;

type
  TLongIntArray = array of LongInt;
  TByteArray = array of Byte;

operator := (const aArr: TByteArray): TLongIntArray;
var
  i: LongInt;
begin
  SetLength(Result, Length(aArr));
  for i := 0 to High(aArr) do
    Result[i] := aArr[i];
end;

var
  a: array of LongInt;
  b: TLongIntArray;
  c: TByteArray;
begin
  a := [1, 2, 3];

  a := a + [4];
  if not CheckArray(a, [1, 2, 3, 4]) then
    Halt(1);

  a := [0] + a;
  if not CheckArray(a, [0, 1, 2, 3, 4]) then
    Halt(2);

  a += [5];
  if not CheckArray(a, [0, 1, 2, 3, 4, 5]) then
    Halt(3);

  { different array types with the same element type }
  b := [6, 7];
  a := a + b;
  if not CheckArray(a, [0, 1, 2, 3, 4, 5, 6, 7]) then
    Halt(4);

  b := b + a + b;
  if not CheckArray(b, [6, 7, 0, 1, 2, 3, 4, 5, 6, 7, 6, 7]) then
    Halt(5);

  { different element types, but there is an assignment operator }
  b := [1, 2];
  c := [3, 4];
  b := b + c;
  if not CheckArray(b, [1, 2, 3, 4]) then
    Halt(6);

  b := b + c + c;
  if not CheckArray(b, [1, 2, 3, 4, 3, 4, 3, 4]) then
    Halt(7);

  Writeln('ok');
end.
