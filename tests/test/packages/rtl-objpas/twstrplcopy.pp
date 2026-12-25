{ WStrPLCopy copies MaxLen characters at most and ends the copy with a #0 }
{$mode objfpc}{$H+}
uses
  WideStrUtils;

var
  Buffer: array[0..9] of WideChar;

procedure Check(const Source: UnicodeString; MaxLen: Integer; const Expected: UnicodeString; Code: Integer);
var
  I: Integer;
begin
  for I := 0 to High(Buffer) do
    Buffer[I] := '#';
  if WStrPLCopy(@Buffer[0], Source, MaxLen) <> PWideChar(@Buffer[0]) then
    Halt(Code);
  for I := 1 to Length(Expected) do
    if Buffer[I - 1] <> Expected[I] then
      Halt(Code + 1);
  if (Buffer[Length(Expected)] <> #0) or (Buffer[Length(Expected) + 1] <> '#') then
    Halt(Code + 2);
end;

begin
  Check('abcdef', 3, 'abc', 1);
  Check('ab', 5, 'ab', 4);
  Check('', 5, '', 7);
  Check('ab', 0, '', 10);
  WriteLn('ok');
end.
