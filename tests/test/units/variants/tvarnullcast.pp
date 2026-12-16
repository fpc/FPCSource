{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ With NullStrictConvert off a Null casts as in Delphi: to a number, a date or a boolean
  as an empty variant does, to text as NullAsStringValue, held directly or in a variant by
  reference. VarCast and VarAsType raised EVariantError. With it on the cast is refused. }
program tvarnullcast;

{$mode delphi}

uses
  sysutils, variants;

const
  cVarQWord = $15;
  cNumbers : array[0..8] of Word = (varSmallInt, varInteger, varShortInt, varByte, varWord, varLongWord, varInt64, cVarQWord, varBoolean);
{$ifndef FPUNONE}
  cFloats : array[0..3] of Word = (varSingle, varDouble, varCurrency, varDate);
{$endif}
  cTexts : array[0..2] of Word = (varString, varOleStr, varUString);

var
  gFailed: Integer = 0;

procedure Failed(aRow: Integer; const aWhat: string);
begin
  WriteLn('row ', aRow, ' failed: ', aWhat);
  Inc(gFailed);
end;

procedure IsZero(aRow: Integer; const aSrc: Variant; aType: Word);
var
  lOut: Variant;
begin
  try
    lOut := 5;
    VarCast(lOut, aSrc, aType);
    if VarType(lOut) <> aType then
      Failed(aRow, 'type ' + IntToStr(VarType(lOut)) + ' for ' + IntToStr(aType))
    else if lOut <> 0 then
      Failed(aRow, 'value for ' + IntToStr(aType));
    lOut := StringOfChar('x', 100);
    lOut := VarAsType(aSrc, aType);
    if VarType(lOut) <> aType then
      Failed(aRow, 'VarAsType type ' + IntToStr(VarType(lOut)) + ' for ' + IntToStr(aType));
  except
    on E: Exception do
      Failed(aRow, 'raised ' + E.ClassName + ' for ' + IntToStr(aType));
  end;
end;

procedure IsText(aRow: Integer; const aSrc: Variant; aType: Word; const aText: string);
var
  lOut: Variant;
begin
  try
    lOut := StringOfChar('x', 100);
    VarCast(lOut, aSrc, aType);
    if VarType(lOut) <> aType then
      Failed(aRow, 'type ' + IntToStr(VarType(lOut)) + ' for ' + IntToStr(aType))
    else if VarToStr(lOut) <> aText then
      Failed(aRow, 'text for ' + IntToStr(aType));
  except
    on E: Exception do
      Failed(aRow, 'raised ' + E.ClassName + ' for ' + IntToStr(aType));
  end;
end;

procedure Refused(aRow: Integer; const aSrc: Variant; aType: Word);
var
  lOut: Variant;
begin
  try
    lOut := VarAsType(aSrc, aType);
    Failed(aRow, 'gave a value for ' + IntToStr(aType));
  except
    on E: EVariantTypeCastError do
      ;
    on E: Exception do
      Failed(aRow, 'raised ' + E.ClassName + ' for ' + IntToStr(aType));
  end;
end;

procedure AllRows(aRow: Integer; const aSrc: Variant);
var
  lIdx: Integer;
begin
  for lIdx := Low(cNumbers) to High(cNumbers) do
    IsZero(aRow, aSrc, cNumbers[lIdx]);
{$ifndef FPUNONE}
  for lIdx := Low(cFloats) to High(cFloats) do
    IsZero(aRow + 1, aSrc, cFloats[lIdx]);
{$endif}
  for lIdx := Low(cTexts) to High(cTexts) do
    IsText(aRow + 2, aSrc, cTexts[lIdx], NullAsStringValue);
end;

var
  lNull, lOut: Variant;
  lRef: TVarData;
  lIdx: Integer;
begin
  lNull := Null;
  lRef.vType := varVariant or varByRef;
  lRef.vPointer := @lNull;

  NullStrictConvert := False;
  AllRows(10, lNull);
  AllRows(20, Variant(lRef));
  NullAsStringValue := 'NUL';
  AllRows(30, lNull);
  AllRows(40, Variant(lRef));
  NullAsStringValue := '';

  { to Null and to Empty, as before }
  lOut := 5;
  VarCast(lOut, lNull, varNull);
  if not VarIsNull(lOut) then
    Failed(50, 'to null');
  lOut := 5;
  VarCast(lOut, lNull, varEmpty);
  if not VarIsEmpty(lOut) then
    Failed(51, 'to empty');
  lOut := 5;
  VarCast(lOut, Variant(lRef), varNull);
  if not VarIsNull(lOut) then
    Failed(52, 'by reference to null');

  { one variant as both }
  lOut := Null;
  NullAsStringValue := 'NUL';
  VarCast(lOut, lOut, varString);
  if (VarType(lOut) <> varString) or (lOut <> 'NUL') then
    Failed(53, 'itself to text');
  NullAsStringValue := '';
  lOut := Null;
  VarCast(lOut, lOut, varInteger);
  if (VarType(lOut) <> varInteger) or (lOut <> 0) then
    Failed(54, 'itself to integer');

  { into a variant whose value is not a string }
  lOut := 5;
  VarCast(lOut, lNull, varUString);
  if (VarType(lOut) <> varUString) or (VarToStr(lOut) <> '') then
    Failed(76, 'over an integer');

  { VarToStr reads NullAsStringValue, and an empty variant does not }
  NullAsStringValue := 'NUL';
  if VarToStr(lNull) <> 'NUL' then
    Failed(55, 'VarToStr of a Null');
  if VarToStr(Unassigned) <> '' then
    Failed(56, 'VarToStr of an empty variant');
  if VarToStrDef(lNull, 'd') <> 'd' then
    Failed(57, 'VarToStrDef of a Null');
  if VarToWideStr(lNull) <> 'NUL' then
    Failed(58, 'VarToWideStr of a Null');
  if VarToUnicodeStr(lNull) <> 'NUL' then
    Failed(59, 'VarToUnicodeStr of a Null');
  if VarToStr(Variant(lRef)) <> 'NUL' then
    Failed(70, 'VarToStr of a Null by reference');
  if VarToStrDef(Variant(lRef), 'd') <> 'd' then
    Failed(71, 'VarToStrDef of a Null by reference');
  if VarToWideStr(Variant(lRef)) <> 'NUL' then
    Failed(72, 'VarToWideStr of a Null by reference');
  if VarToUnicodeStr(Variant(lRef)) <> 'NUL' then
    Failed(73, 'VarToUnicodeStr of a Null by reference');
  if VarToWideStrDef(lNull, 'd') <> 'd' then
    Failed(77, 'VarToWideStrDef of a Null');
  if VarToUnicodeStrDef(lNull, 'd') <> 'd' then
    Failed(78, 'VarToUnicodeStrDef of a Null');
  if VarToWideStrDef(Variant(lRef), 'd') <> 'd' then
    Failed(79, 'VarToWideStrDef of a Null by reference');
  if VarToUnicodeStrDef(Variant(lRef), 'd') <> 'd' then
    Failed(80, 'VarToUnicodeStrDef of a Null by reference');
  lOut := WideString('w');
  if VarToWideStr(lOut) <> 'w' then
    Failed(81, 'VarToWideStr of text');
  if VarToUnicodeStr(lOut) <> 'w' then
    Failed(82, 'VarToUnicodeStr of text');
{$ifndef FPUNONE}
  if VarToDateTime(Variant(lRef)) <> 0 then
    Failed(83, 'VarToDateTime of a Null by reference');
{$endif}
{$ifndef FPUNONE}
  if VarToDateTime(lNull) <> 0 then
    Failed(75, 'VarToDateTime of a Null');
{$endif}
  NullStrictConvert := True;
  if VarToStr(lNull) <> 'NUL' then
    Failed(74, 'VarToStr of a Null, the check on');
  NullStrictConvert := False;
  NullAsStringValue := '';

  { on: refused }
  NullStrictConvert := True;
  for lIdx := Low(cNumbers) to High(cNumbers) do
  begin
    Refused(60, lNull, cNumbers[lIdx]);
    Refused(61, Variant(lRef), cNumbers[lIdx]);
  end;
  for lIdx := Low(cTexts) to High(cTexts) do
  begin
    Refused(62, lNull, cTexts[lIdx]);
    Refused(63, Variant(lRef), cTexts[lIdx]);
  end;
{$ifndef FPUNONE}
  for lIdx := Low(cFloats) to High(cFloats) do
  begin
    Refused(65, lNull, cFloats[lIdx]);
    Refused(66, Variant(lRef), cFloats[lIdx]);
  end;
  try
    VarToDateTime(lNull);
    Failed(67, 'VarToDateTime gave a value');
  except
    on E: EVariantTypeCastError do
      ;
    on E: Exception do
      Failed(67, 'VarToDateTime raised ' + E.ClassName);
  end;
{$endif}
  lOut := 5;
  VarCast(lOut, Variant(lRef), varNull);
  if not VarIsNull(lOut) then
    Failed(64, 'on, by reference to null');

  if gFailed = 0 then
    WriteLn('ok')
  else
    Halt(1);
end.
