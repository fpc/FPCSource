{ %target=win32,win64 }
{ In Delphi modes a constant with a lone surrogate beside a UTF8String keeps the
  unicodestring (tcpstrconcat9), so the surrogate reaches the run-time
  conversion to UTF-8, which gives U+FFFD as Delphi does, in either order; it is
  not dropped as the compile-time conversion would drop it. Windows only: the
  replacement is the operating system's conversion. }
{$mode delphiunicode}
{$H+}
program tcpstrconcat9c;

var
  gFailed: Integer = 0;

procedure Check(aRow: Integer; aHolds: Boolean);
begin
  if not aHolds then begin
    WriteLn('row ', aRow, ' failed');
    Inc(gFailed);
  end;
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
  lU8, lR8: UTF8String;
begin
  lU8 := 'uv';
  lR8 := lU8 + 'q'#$DC00;
  Check(1, BytesAre(lR8, [$75, $76, $71, $EF, $BF, $BD]));
  lR8 := 'q'#$DC00 + lU8;
  Check(2, BytesAre(lR8, [$71, $EF, $BF, $BD, $75, $76]));
  lR8 := lU8 + #$D800;
  Check(3, BytesAre(lR8, [$75, $76, $EF, $BF, $BD]));
  lR8 := lU8 + 'q'#$D800'r';
  Check(4, BytesAre(lR8, [$75, $76, $71, $EF, $BF, $BD, $72]));

  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
