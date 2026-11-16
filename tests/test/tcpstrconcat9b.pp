{ %target=win32,win64 }
{ Outside the Delphi modes a constant held as Unicode beside a UTF8String keeps
  FPC's rule: the expression is a unicodestring (a widestring beside a WideChar
  constant), so the UTF8String's ill-formed bytes come back as U+FFFD. Mode
  objfpc; tcpstrconcat9 and tcpstrconcat9a are the Delphi modes. Windows only:
  the expected bytes are the operating system's replacement of ill-formed
  UTF-8. }
{$mode objfpc}
{$H+}
program tcpstrconcat9b;

var
  gFailed: Integer = 0;

procedure Check(aRow: Integer; aHolds: Boolean);
begin
  if not aHolds then begin
    WriteLn('row ', aRow, ' failed');
    Inc(gFailed);
  end;
end;

{ 1 for an ansistring, 2 for a unicodestring }
function Kind(const aValue: RawByteString): Integer; overload;
begin
  Result := 1;
end;

function Kind(const aValue: UnicodeString): Integer; overload;
begin
  Result := 2;
end;

function BytesAre(const aText: RawByteString; const aBytes: array of Byte): Boolean;
var
  lIdx: Integer;
begin
  Result := Length(aText) = Length(aBytes);
  if Result then
    for lIdx := 0 to High(aBytes) do
      if Ord(aText[lIdx + 1]) <> aBytes[lIdx] then
        Exit(False);
end;

var
  lU8, lIll, lR8: UTF8String;
begin
  lU8 := 'uv';
  SetLength(lIll, 2);
  lIll[1] := AnsiChar($C0);
  lIll[2] := AnsiChar($80);
  SetCodePage(RawByteString(lIll), CP_UTF8, False);

  Check(1, Kind(lU8 + 'q'#$00E9) = 2);
  lR8 := lIll + 'q'#$00E9;
  Check(2, BytesAre(lR8, [$EF, $BF, $BD, $EF, $BF, $BD, $71, $C3, $A9]));
  lR8 := lIll + #$00E9;
  Check(3, BytesAre(lR8, [$EF, $BF, $BD, $EF, $BF, $BD, $C3, $A9]));

  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
