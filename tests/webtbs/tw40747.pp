{ %OPT=-Sv }
{ an array that is not marked as a vector can have its own operators }
program tw40747;

{$mode objfpc}

type
  TBase = (bDecimal, bHex, bOctal, bBinary, bChar);
  TDigits = array[TBase] of Integer;

operator = (const a, b: TDigits): Boolean;
var
  i: TBase;
begin
  Result := True;
  for i := Low(i) to High(i) do
    if a[i] <> b[i] then
      Exit(False);
end;

const
  First: TDigits = (1, 2, 3, 4, 5);
  Same: TDigits = (1, 2, 3, 4, 5);
  Other: TDigits = (1, 2, 3, 4, 6);
begin
  if not (First = Same) then
    Halt(1);
  if First = Other then
    Halt(2);
  WriteLn('ok');
end.
