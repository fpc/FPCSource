{ In Delphi modes a constant held as Unicode -- a literal with an escape of four
  digits, the same through a UnicodeString typecast or a named constant, and a
  WideChar constant -- beside a UTF8String takes the UTF8String's type, as in
  Delphi: the constant is converted to UTF-8, the UTF8String's bytes are kept,
  ill-formed ones included, and comparisons are of UTF-8 bytes. Unchanged: beside
  an ansistring of another code page, a RawByteString or a UnicodeString
  variable the expression is a unicodestring, as it is for two constants,
  beside a WideChar variable a widestring, and so is it for a constant with a
  lone surrogate, which has no UTF-8 form (tcpstrconcat9c: its bytes). Mode
  delphiunicode; tcpstrconcat9a is mode delphi. }
{$mode delphiunicode}
{$H+}
program tcpstrconcat9;

const
  cLit = 'q'#$00E9;

type
  T1252 = type AnsiString(1252);

var
  gFailed: Integer = 0;

procedure Check(aRow: Integer; aHolds: Boolean);
begin
  if not aHolds then begin
    WriteLn('row ', aRow, ' failed');
    Inc(gFailed);
  end;
end;

{ 1 for an ansistring, 2 for a unicodestring, 3 for a widestring -- where
  WideString is UnicodeString (every target but Windows), 2 for both }
const
  cWideKind = {$ifdef FPC_WIDESTRING_EQUAL_UNICODESTRING}2{$else}3{$endif};

function Kind(const aValue: RawByteString): Integer; overload;
begin
  Result := 1;
end;

function Kind(const aValue: UnicodeString): Integer; overload;
begin
  Result := 2;
end;

{$ifndef FPC_WIDESTRING_EQUAL_UNICODESTRING}
function Kind(const aValue: WideString): Integer; overload;
begin
  Result := 3;
end;
{$endif}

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
  lU8, lIll, lR8, lSup: UTF8String;
  l1252: T1252;
  lRaw: RawByteString;
  lU16: UnicodeString;
  lWide: WideChar;
begin
  lU8 := 'uv';
  SetLength(lIll, 2);
  lIll[1] := AnsiChar($C0);
  lIll[2] := AnsiChar($80);
  SetCodePage(RawByteString(lIll), CP_UTF8, False);
  l1252 := 'ab';
  lRaw := 'rs';
  lU16 := 'xy';
  lWide := #$00E9;
  { 'q' and U+10000 }
  SetLength(lSup, 5);
  lSup[1] := 'q';
  lSup[2] := AnsiChar($F0);
  lSup[3] := AnsiChar($90);
  lSup[4] := AnsiChar($80);
  lSup[5] := AnsiChar($80);
  SetCodePage(RawByteString(lSup), CP_UTF8, False);

  Check(1, Kind(lU8 + 'q'#$00E9) = 1);
  Check(2, StringCodePage(lU8 + 'q'#$00E9) = CP_UTF8);
  Check(3, BytesAre(lU8 + 'q'#$00E9, [$75, $76, $71, $C3, $A9]));
  Check(4, BytesAre('q'#$00E9 + lU8, [$71, $C3, $A9, $75, $76]));
  lR8 := lIll + 'q'#$00E9;
  Check(5, BytesAre(lR8, [$C0, $80, $71, $C3, $A9]));
  lR8 := 'q'#$00E9 + lIll;
  Check(6, BytesAre(lR8, [$71, $C3, $A9, $C0, $80]));
  lR8 := lIll + UnicodeString('q'#$00E9);
  Check(7, BytesAre(lR8, [$C0, $80, $71, $C3, $A9]));
  lR8 := lIll + 'q'#$3042;
  Check(8, BytesAre(lR8, [$C0, $80, $71, $E3, $81, $82]));
  lR8 := lIll + cLit;
  Check(9, BytesAre(lR8, [$C0, $80, $71, $C3, $A9]));
  lR8 := lIll + #$00E9;
  Check(10, BytesAre(lR8, [$C0, $80, $C3, $A9]));
  lR8 := #$00E9 + lIll;
  Check(11, BytesAre(lR8, [$C3, $A9, $C0, $80]));
  { compared as UTF-8 bytes: the ill-formed bytes are not two U+FFFD }
  Check(12, not (lIll = #$FFFD#$FFFD));
  Check(13, lIll + 'q'#$00E9 <> #$FFFD#$FFFD'q'#$00E9);
  { a surrogate pair is converted whole }
  lR8 := lIll + 'q'#$D83D#$DE00;
  Check(14, BytesAre(lR8, [$C0, $80, $71, $F0, $9F, $98, $80]));
  { ordered as UTF-8 bytes: U+10000 after U+E000, where UTF-16 puts it before }
  Check(15, not (lSup < 'q'#$E000));
  Check(16, lSup > 'q'#$E000);
  Check(17, 'q'#$E000 < lSup);
  { what is unchanged }
  Check(18, Kind(l1252 + 'q'#$00E9) = 2);
  Check(19, Kind(lRaw + 'q'#$00E9) = 2);
  Check(20, Kind(lU8 + lU16) = 2);
  Check(21, Kind(lU8 + lWide) = cWideKind);
  Check(22, Kind(lU8 + 'q'#$DC00) = 2);
  Check(23, Kind(lU8 + #$DC00) = cWideKind);
  Check(24, Kind(lU8 + 'q'#$D800'r') = 2);
  Check(25, Kind(lU8 + 'q'#$D800) = 2);
  Check(26, Kind(lU8 + #$D800) = cWideKind);
  { two constants: a unicodestring, as in Delphi }
  Check(27, Kind(UTF8String('uv') + 'q'#$00E9) = 2);
  Check(28, Kind(UTF8String('uv') + UnicodeString('q'#$00E9)) = 2);

  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
