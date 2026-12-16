{ A concatenation with an empty string literal gives the other operand, converted
  to the code page of the concatenation as the concat helper would convert it.
  The operand was given unconverted, so an AnsiString(1252) received the bytes
  and the code page of a UTF8String. }
{$mode objfpc}{$H+}
{$codepage utf8}
program tcpstrconcatempty;

{$if defined(go32v2) or defined(wasi)}
  {$define USE_INTERNAL_UNICODE}
{$endif}
uses
{$ifdef unix}
  {$ifdef darwin}iosxwstr{$else}cwstring{$endif},
{$endif unix}
{$ifdef USE_INTERNAL_UNICODE}
  unicodeducet, fpwidestring, cpall,
{$endif}
  sysutils;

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

function BytesAre(const aValue: RawByteString; aCodePage: TSystemCodePage; const aBytes: array of Byte): Boolean;
var
  lIdx: Integer;
begin
  Result := (StringCodePage(aValue) = aCodePage) and (Length(aValue) = Length(aBytes));
  if Result then
    for lIdx := 0 to High(aBytes) do
      if Ord(aValue[lIdx + 1]) <> aBytes[lIdx] then
        Exit(False);
end;

function SameAs(const aValue, aExpected: RawByteString): Boolean;
begin
  Result := (StringCodePage(aValue) = StringCodePage(aExpected)) and (Length(aValue) = Length(aExpected)) and
    ((Length(aValue) = 0) or (CompareByte(aValue[1], aExpected[1], Length(aValue)) = 0));
end;

var
  lUtf8, lUtf8Plain: UTF8String;
  l1252: T1252;
  lDefault: AnsiString;
  lRaw, lRawPlain, lEmpty: RawByteString;
begin
  { e-acute: C3 A9 in UTF-8, E9 in code page 1252 }
  SetLength(lUtf8, 2);
  lUtf8[1] := AnsiChar($C3);
  lUtf8[2] := AnsiChar($A9);
  SetCodePage(RawByteString(lUtf8), CP_UTF8, False);

  l1252 := lUtf8 + '';
  Check(1, BytesAre(l1252, 1252, [$E9]));
  l1252 := '' + lUtf8;
  Check(2, BytesAre(l1252, 1252, [$E9]));
  { a fresh 1252 operand, so that this row does not depend on rows 1 and 2 }
  SetLength(l1252, 1);
  l1252[1] := AnsiChar($E9);
  SetCodePage(RawByteString(l1252), 1252, False);
  lUtf8 := l1252 + '';
  Check(3, BytesAre(lUtf8, CP_UTF8, [$C3, $A9]));
  l1252 := lUtf8 + 'q';
  Check(4, BytesAre(l1252, 1252, [$E9, $71]));

  { an ansistring of the default code page, which is 1252 at run time here }
  SetMultiByteConversionCodePage(1252);
  SetLength(lDefault, 1);
  lDefault[1] := AnsiChar($E9);
  SetCodePage(RawByteString(lDefault), 1252, False);
  lUtf8 := lDefault + '';
  Check(5, BytesAre(lUtf8, CP_UTF8, [$C3, $A9]));

  { a RawByteString operand: converted by the code page it holds, as with an
    empty variable in place of the literal }
  lEmpty := '';
  SetLength(lRaw, 1);
  lRaw[1] := AnsiChar($E9);
  SetCodePage(lRaw, 1252, False);
  lUtf8 := lRaw + '';
  lUtf8Plain := lRaw + lEmpty;
  Check(6, BytesAre(lUtf8, CP_UTF8, [$C3, $A9]) and SameAs(lUtf8, lUtf8Plain));
  { a RawByteString result: the other operand as it is, as with an empty
    variable; a fresh UTF-8 operand }
  SetLength(lUtf8, 2);
  lUtf8[1] := AnsiChar($C3);
  lUtf8[2] := AnsiChar($A9);
  SetCodePage(RawByteString(lUtf8), CP_UTF8, False);
  lRaw := lUtf8 + '';
  lRawPlain := lUtf8 + lEmpty;
  Check(7, BytesAre(lRaw, CP_UTF8, [$C3, $A9]) and SameAs(lRaw, lRawPlain));

  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
