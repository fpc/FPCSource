{ %target=win32,win64 }
{ A variant of a type the conversion routines have no arm for is handed to Windows, by
  VarCast, by assignment and by VarToDateTime: VT_INT, VT_UINT and VT_DECIMAL convert, and
  what Windows refuses raises the class that says why. Each row's outcome is Delphi 13's
  on win32 and win64, except where a comment says otherwise. }
program tvarviaos;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants;

type
  TTestDisp = class(TInterfacedObject, IDispatch)
    function GetTypeInfoCount(out aCount: LongInt): HResult; stdcall;
    function GetTypeInfo(aIndex, aLocaleID: LongInt; out aTypeInfo): HResult; stdcall;
    function GetIDsOfNames(const aIID: TGUID; aNames: Pointer; aNameCount, aLocaleID: LongInt;
      aDispIDs: Pointer): HResult; stdcall;
    function Invoke(aDispID: LongInt; const aIID: TGUID; aLocaleID: LongInt; aFlags: Word; var aParams;
      aVarResult, aExcepInfo, aArgErr: Pointer): HResult; stdcall;
  public
    { the value of the default property, of a type that holds no reference; without one
      the object refuses the property }
    HasValue: Boolean;
    Value: TVarData;
  end;

  TTestCustom = class(TCustomVariantType)
    procedure Clear(var aValue: TVarData); override;
    procedure Copy(var aDest: TVarData; const aSource: TVarData; const aIndirect: Boolean); override;
  end;

  TExpect = (eConverts, eBare, eTypeCast, eBadVarType, eOverflow);

var
  gFailed: Integer = 0;
  gInvokes: Integer = 0;

function TTestDisp.GetTypeInfoCount(out aCount: LongInt): HResult; stdcall;
begin
  aCount := 0;
  Result := S_OK;
end;

function TTestDisp.GetTypeInfo(aIndex, aLocaleID: LongInt; out aTypeInfo): HResult; stdcall;
begin
  Pointer(aTypeInfo) := nil;
  Result := E_NOTIMPL;
end;

function TTestDisp.GetIDsOfNames(const aIID: TGUID; aNames: Pointer; aNameCount, aLocaleID: LongInt;
  aDispIDs: Pointer): HResult; stdcall;
begin
  Result := E_NOTIMPL;
end;

function TTestDisp.Invoke(aDispID: LongInt; const aIID: TGUID; aLocaleID: LongInt; aFlags: Word; var aParams;
  aVarResult, aExcepInfo, aArgErr: Pointer): HResult; stdcall;
begin
  Inc(gInvokes);
  if HasValue and (aDispID = 0) and ((aFlags and 2) <> 0) and Assigned(aVarResult) then begin
    PVarData(aVarResult)^ := Value;
    Result := S_OK;
  end else
    Result := HResult($80020003);
end;

procedure TTestCustom.Clear(var aValue: TVarData);
begin
  aValue.vType := varEmpty;
end;

procedure TTestCustom.Copy(var aDest: TVarData; const aSource: TVarData; const aIndirect: Boolean);
begin
  aDest := aSource;
end;

procedure Fail(const aWhat: string);
begin
  WriteLn('FAILED: ', aWhat);
  Inc(gFailed);
end;

function ClassFor(aExpect: TExpect): ExceptClass;
begin
  case aExpect of
    eBare:       Result := EVariantError;
    eTypeCast:   Result := EVariantTypeCastError;
    eBadVarType: Result := EVariantBadVarTypeError;
    eOverflow:   Result := EVariantOverflowError;
  else
    Result := nil;
  end;
end;

procedure Verdict(const aWhat: string; aExpect: TExpect; const aGot, aWant: string; aRaised: Exception);
begin
  if Assigned(aRaised) then begin
    if (aExpect = eConverts) or (aRaised.ClassType <> ClassFor(aExpect)) then
      Fail(aWhat + ': raised ' + aRaised.ClassName);
  end else if aExpect <> eConverts then
    Fail(aWhat + ': gave ' + aGot + ', expected ' + ClassFor(aExpect).ClassName)
  else if aGot <> aWant then
    Fail(aWhat + ': gave ' + aGot + ', expected ' + aWant);
end;

procedure CheckCast(const aName: string; const aSource: Variant; aDestType: Integer; const aDestName, aWant: string;
  aExpect: TExpect);
var
  lDest: Variant;
  lGot: string;
begin
  lGot := '';
  try
    VarCast(lDest, aSource, aDestType);
    if VarType(lDest) <> aDestType then
      Fail(aName + ' VarCast ' + aDestName + ': type $' + IntToHex(VarType(lDest), 4));
    lGot := VarToStr(lDest);
    Verdict(aName + ' VarCast ' + aDestName, aExpect, lGot, aWant, nil);
  except
    on E: Exception do
      Verdict(aName + ' VarCast ' + aDestName, aExpect, '', aWant, E);
  end;
end;

{ Every simple type, with the outcome the source gives for it }
procedure CheckCasts(const aName: string; const aSource: Variant; aExpect: TExpect);
const
  cTypes: array[0..15] of Integer = (varSmallInt, varInteger, varSingle, varDouble, varCurrency, varOleStr,
    varBoolean, varShortInt, varByte, varWord, varLongWord, varInt64, varQWord, varString, varUString, varDate);
  cNames: array[0..15] of string = ('SmallInt', 'Integer', 'Single', 'Double', 'Currency', 'OleStr',
    'Boolean', 'ShortInt', 'Byte', 'Word', 'LongWord', 'Int64', 'QWord', 'String', 'UString', 'Date');
var
  lIdx: Integer;
  lWant: string;
begin
  for lIdx := 0 to High(cTypes) do begin
    if cTypes[lIdx] = varBoolean then
      lWant := 'True'
    else if cTypes[lIdx] = varDate then
      lWant := DateTimeToStr(7)
    else
      lWant := '7';
    CheckCast(aName, aSource, cTypes[lIdx], cNames[lIdx], lWant, aExpect);
  end;
end;

procedure CheckAssigns(const aName: string; const aSource: Variant; aExpect: TExpect);
var
  lInt: LongInt;
  lByte: Byte;
  lInt64: Int64;
  lQWord: QWord;
  lBool: Boolean;
  lSingle: Single;
  lDouble: Double;
  lCurr: Currency;
  lDate: TDateTime;
  lAnsi: AnsiString;
  lWide: WideString;
  lUni: UnicodeString;
begin
  try lInt := aSource; Verdict(aName + ' assign LongInt', aExpect, IntToStr(lInt), '7', nil);
  except on E: Exception do Verdict(aName + ' assign LongInt', aExpect, '', '7', E); end;
  try lByte := aSource; Verdict(aName + ' assign Byte', aExpect, IntToStr(lByte), '7', nil);
  except on E: Exception do Verdict(aName + ' assign Byte', aExpect, '', '7', E); end;
  try lInt64 := aSource; Verdict(aName + ' assign Int64', aExpect, IntToStr(lInt64), '7', nil);
  except on E: Exception do Verdict(aName + ' assign Int64', aExpect, '', '7', E); end;
  try lQWord := aSource; Verdict(aName + ' assign QWord', aExpect, IntToStr(lQWord), '7', nil);
  except on E: Exception do Verdict(aName + ' assign QWord', aExpect, '', '7', E); end;
  try lBool := aSource; Verdict(aName + ' assign Boolean', aExpect, BoolToStr(lBool, True), 'True', nil);
  except on E: Exception do Verdict(aName + ' assign Boolean', aExpect, '', 'True', E); end;
  try lSingle := aSource; Verdict(aName + ' assign Single', aExpect, FloatToStr(lSingle), '7', nil);
  except on E: Exception do Verdict(aName + ' assign Single', aExpect, '', '7', E); end;
  try lDouble := aSource; Verdict(aName + ' assign Double', aExpect, FloatToStr(lDouble), '7', nil);
  except on E: Exception do Verdict(aName + ' assign Double', aExpect, '', '7', E); end;
  try lCurr := aSource; Verdict(aName + ' assign Currency', aExpect, CurrToStr(lCurr), '7', nil);
  except on E: Exception do Verdict(aName + ' assign Currency', aExpect, '', '7', E); end;
  try lDate := aSource; Verdict(aName + ' assign TDateTime', aExpect, FloatToStr(lDate), '7', nil);
  except on E: Exception do Verdict(aName + ' assign TDateTime', aExpect, '', '7', E); end;
  try lAnsi := aSource; Verdict(aName + ' assign AnsiString', aExpect, string(lAnsi), '7', nil);
  except on E: Exception do Verdict(aName + ' assign AnsiString', aExpect, '', '7', E); end;
  try lWide := aSource; Verdict(aName + ' assign WideString', aExpect, string(lWide), '7', nil);
  except on E: Exception do Verdict(aName + ' assign WideString', aExpect, '', '7', E); end;
  try lUni := aSource; Verdict(aName + ' assign UnicodeString', aExpect, string(lUni), '7', nil);
  except on E: Exception do Verdict(aName + ' assign UnicodeString', aExpect, '', '7', E); end;
  try lDate := VarToDateTime(aSource); Verdict(aName + ' VarToDateTime', aExpect, FloatToStr(lDate), '7', nil);
  except on E: Exception do Verdict(aName + ' VarToDateTime', aExpect, '', '7', E); end;
end;

procedure CheckAll(const aName: string; const aSource: Variant; aExpect: TExpect);
begin
  CheckCasts(aName, aSource, aExpect);
  CheckAssigns(aName, aSource, aExpect);
end;

procedure CheckAssign64(const aName: string; const aSource: Variant; aExpect: TExpect; const aWant: string);
var
  lInt64: Int64;
begin
  try
    lInt64 := aSource;
    Verdict(aName + ' assign Int64', aExpect, IntToStr(lInt64), aWant, nil);
  except
    on E: Exception do
      Verdict(aName + ' assign Int64', aExpect, '', aWant, E);
  end;
end;

procedure CheckAssignQ(const aName: string; const aSource: Variant; aExpect: TExpect; const aWant: string);
var
  lQWord: QWord;
begin
  try
    lQWord := aSource;
    Verdict(aName + ' assign QWord', aExpect, IntToStr(lQWord), aWant, nil);
  except
    on E: Exception do
      Verdict(aName + ' assign QWord', aExpect, '', aWant, E);
  end;
end;

function Decimal(aLow: QWord; aNegative: Boolean = False; aScale: Byte = 0): Variant;
var
  lRaw: TVarData;
begin
  FillChar(lRaw, SizeOf(lRaw), 0);
  lRaw.vType := 14;
  lRaw.vQWord := aLow;
  PByte(@lRaw)[2] := aScale;
  if aNegative then
    PByte(@lRaw)[3] := $80;
  Result := Variant(lRaw);
end;

var
  lRef, lInner: TVarData;
  lV, lSame: Variant;
  lUnk: IUnknown;
  lDisp: IDispatch;
  lTestDisp: TTestDisp;
  lCustom: TTestCustom;
begin
  { the control: a type the routines read }
  lV := 7;
  CheckAll('Integer', lV, eConverts);

  { what Windows converts }
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := 22;
  lRef.vInteger := 7;
  CheckAll('VT_INT', Variant(lRef), eConverts);
  lRef.vType := 23;
  CheckAll('VT_UINT', Variant(lRef), eConverts);
  CheckAll('VT_DECIMAL', Decimal(7), eConverts);

  FillChar(lInner, SizeOf(lInner), 0);
  lInner.vType := 14;
  lInner.vInt64 := 7;
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := 14 or varByRef;
  lRef.vPointer := @lInner;
  CheckAll('VT_DECIMAL by reference', Variant(lRef), eConverts);
  lRef.vType := varVariant or varByRef;
  CheckAll('VT_DECIMAL in a variant by reference', Variant(lRef), eConverts);

  FillChar(lInner, SizeOf(lInner), 0);
  lInner.vType := 22;
  lInner.vInteger := 7;
  lRef.vType := varVariant or varByRef;
  lRef.vPointer := @lInner;
  CheckAll('VT_INT in a variant by reference', Variant(lRef), eConverts);
  lRef.vType := 22 or varByRef;
  lRef.vPointer := @lInner.vInteger;
  CheckAll('VT_INT by reference', Variant(lRef), eConverts);

  { what it refuses as a mismatch }
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := varError;
  lRef.vError := HResult($80020004);
  CheckAll('varError', Variant(lRef), eTypeCast);

  lV := VarArrayCreate([0, 1], varInteger);
  CheckAll('array', lV, eTypeCast);
  CheckAll('array by reference', VarArrayRef(lV), eTypeCast);
  lV := Unassigned;

  { and as a type it does not know }
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := $0030;
  CheckAll('$0030', Variant(lRef), eBadVarType);
  lRef.vType := $0200;
  CheckAll('$0200', Variant(lRef), eBadVarType);

  FillChar(lInner, SizeOf(lInner), 0);
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := varEmpty or varByRef;
  lRef.vPointer := @lInner;
  CheckAll('Empty by reference', Variant(lRef), eBadVarType);
  lRef.vType := varNull or varByRef;
  CheckAll('Null by reference', Variant(lRef), eBadVarType);

  lCustom := TTestCustom.Create;
  lInner.vType := lCustom.VarType;
  lRef.vType := lCustom.VarType or varByRef;
  CheckAll('a custom type by reference', Variant(lRef), eBadVarType);
  { a registered custom type is its handler's and is not handed to Windows: VarToDateTime
    asks the handler, which refuses; behind a variant held by reference this raises the
    bare class, where Delphi asks the handler }
  try VarToDateTime(Variant(lInner)); Verdict('a custom type VarToDateTime', eTypeCast, '', '', nil);
  except on E: Exception do Verdict('a custom type VarToDateTime', eTypeCast, '', '', E); end;
  lRef.vType := varVariant or varByRef;
  CheckAll('a variant by reference to a custom type', Variant(lRef), eBare);
  lInner.vType := varEmpty;
  lRef.vType := varEmpty;
  lCustom.Free;

  { an interface keeps the routines' own path, unlike Delphi: it reads an IDispatch's default
    property (the object refuses it here) and refuses an IUnknown, both with the bare class }
  lDisp := TTestDisp.Create;
  lV := lDisp;
  CheckAll('IDispatch', lV, eBare);
  lV := Unassigned;
  lDisp := nil;

  { the value of an IDispatch's default property is converted as that value is by itself,
    so one the routines have no arm for goes to Windows too (a late-bound field of a
    database row can be a VT_DECIMAL). The property is read once for each conversion:
    CheckAll makes 16 casts and 13 assignments }
  lTestDisp := TTestDisp.Create;
  lDisp := lTestDisp;
  lTestDisp.HasValue := True;
  lTestDisp.Value := TVarData(Decimal(7));
  lV := lDisp;
  gInvokes := 0;
  CheckAll('IDispatch with a VT_DECIMAL', lV, eConverts);
  if gInvokes <> 29 then
    Fail('IDispatch with a VT_DECIMAL: the property was read ' + IntToStr(gInvokes) + ' times');
  { the control: a value the routines read }
  FillChar(lTestDisp.Value, SizeOf(TVarData), 0);
  lTestDisp.Value.vType := varInteger;
  lTestDisp.Value.vInteger := 7;
  gInvokes := 0;
  CheckAll('IDispatch with an Integer', lV, eConverts);
  if gInvokes <> 29 then
    Fail('IDispatch with an Integer: the property was read ' + IntToStr(gInvokes) + ' times');
  { and one Windows refuses, with its class }
  FillChar(lTestDisp.Value, SizeOf(TVarData), 0);
  lTestDisp.Value.vType := varError;
  lTestDisp.Value.vError := HResult($80020004);
  CheckAll('IDispatch with a varError', lV, eTypeCast);
  { the same behind a variant held by reference }
  lTestDisp.Value := TVarData(Decimal(7));
  lInner := TVarData(lV);
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := varVariant or varByRef;
  lRef.vPointer := @lInner;
  CheckAll('IDispatch with a VT_DECIMAL, in a variant by reference', Variant(lRef), eConverts);
  lRef.vType := varEmpty;
  lInner.vType := varEmpty;
  { controls: a value the routines refuse is refused by them as before, also where it
    already has the wanted type }
  FillChar(lTestDisp.Value, SizeOf(TVarData), 0);
  lTestDisp.Value.vType := varNull;
  CheckCast('IDispatch with a Null', lV, varInteger, 'Integer', '', eBare);
  CheckAssign64('IDispatch with a Null', lV, eBare, '');
  lTestDisp.Value.vType := varDate;
  lTestDisp.Value.vDate := MaxDateTime + 1;
  CheckCast('IDispatch with a date out of range', lV, varDate, 'Date', '', eBare);
  { to an interface the object itself is cast, and its property is not read }
  gInvokes := 0;
  VarCast(lSame, lV, varUnknown);
  if (VarType(lSame) <> varUnknown) or (gInvokes <> 0) then
    Fail('IDispatch to IUnknown');
  lSame := Unassigned;
  lV := Unassigned;
  lDisp := nil;
  lUnk := TInterfacedObject.Create;
  lV := lUnk;
  CheckAll('IUnknown', lV, eBare);
  lV := Unassigned;
  lUnk := nil;

  { a value that does not fit. A qword goes through an int64, as in Delphi, so what is beyond
    the int64 range overflows for it too; for an int64 Delphi 13 gives the lowest int64 there }
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := 22;
  lRef.vInteger := -1;
  CheckCast('VT_INT -1', Variant(lRef), varInt64, 'Int64', '-1', eConverts);
  CheckCast('VT_INT -1', Variant(lRef), varLongWord, 'LongWord', '', eOverflow);
  CheckCast('VT_INT -1', Variant(lRef), varQWord, 'QWord', '', eOverflow);
  CheckCast('VT_INT -1', Variant(lRef), varByte, 'Byte', '', eOverflow);
  CheckAssignQ('VT_INT -1', Variant(lRef), eOverflow, '');
  lRef.vType := varEmpty;

  CheckCast('VT_DECIMAL 5e9', Decimal(5000000000), varInt64, 'Int64', '5000000000', eConverts);
  CheckCast('VT_DECIMAL 5e9', Decimal(5000000000), varQWord, 'QWord', '5000000000', eConverts);
  CheckCast('VT_DECIMAL 5e9', Decimal(5000000000), varInteger, 'Integer', '', eOverflow);
  CheckCast('VT_DECIMAL 5e9', Decimal(5000000000), varLongWord, 'LongWord', '', eOverflow);
  CheckAssign64('VT_DECIMAL 5e9', Decimal(5000000000), eConverts, '5000000000');
  CheckAssignQ('VT_DECIMAL 5e9', Decimal(5000000000), eConverts, '5000000000');

  CheckCast('VT_DECIMAL High(Int64)', Decimal(QWord(High(Int64))), varInt64, 'Int64', IntToStr(High(Int64)), eConverts);
  CheckCast('VT_DECIMAL High(Int64)', Decimal(QWord(High(Int64))), varQWord, 'QWord', IntToStr(High(Int64)), eConverts);
  CheckCast('VT_DECIMAL 1e19', Decimal(QWord(10000000000000000000)), varInt64, 'Int64', '', eOverflow);
  CheckCast('VT_DECIMAL 1e19', Decimal(QWord(10000000000000000000)), varQWord, 'QWord', '', eOverflow);
  CheckAssign64('VT_DECIMAL 1e19', Decimal(QWord(10000000000000000000)), eOverflow, '');
  CheckAssignQ('VT_DECIMAL 1e19', Decimal(QWord(10000000000000000000)), eOverflow, '');
  CheckCast('VT_DECIMAL High(QWord)', Decimal(High(QWord)), varQWord, 'QWord', '', eOverflow);
  CheckCast('VT_DECIMAL High(QWord)', Decimal(High(QWord)), varInt64, 'Int64', '', eOverflow);
  CheckCast('VT_DECIMAL -7', Decimal(7, True), varInt64, 'Int64', '-7', eConverts);
  CheckCast('VT_DECIMAL -7', Decimal(7, True), varQWord, 'QWord', '', eOverflow);
  CheckAssignQ('VT_DECIMAL -7', Decimal(7, True), eOverflow, '');

  { an unsigned value above the longint range }
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := 23;
  lRef.vLongWord := 3000000000;
  CheckCast('VT_UINT 3e9', Variant(lRef), varLongWord, 'LongWord', '3000000000', eConverts);
  CheckCast('VT_UINT 3e9', Variant(lRef), varInt64, 'Int64', '3000000000', eConverts);
  CheckCast('VT_UINT 3e9', Variant(lRef), varQWord, 'QWord', '3000000000', eConverts);
  CheckCast('VT_UINT 3e9', Variant(lRef), varInteger, 'Integer', '-1294967296', eConverts);
  lRef.vType := varEmpty;

  { a fraction: Windows rounds to an integer, half to even }
  CheckCast('VT_DECIMAL 7.5', Decimal(75, False, 1), varDouble, 'Double', FloatToStr(7.5), eConverts);
  CheckCast('VT_DECIMAL 7.5', Decimal(75, False, 1), varCurrency, 'Currency', CurrToStr(7.5), eConverts);
  CheckCast('VT_DECIMAL 7.5', Decimal(75, False, 1), varInteger, 'Integer', '8', eConverts);
  CheckCast('VT_DECIMAL 7.5', Decimal(75, False, 1), varInt64, 'Int64', '8', eConverts);
  CheckCast('VT_DECIMAL 6.5', Decimal(65, False, 1), varInt64, 'Int64', '6', eConverts);

  { a destination in use, and a variant cast onto itself }
  lSame := Decimal(7);
  VarCast(lSame, lSame, varInteger);
  if (VarType(lSame) <> varInteger) or (Integer(lSame) <> 7) then
    Fail('VT_DECIMAL cast onto itself');
  lSame := LongInt(9);
  VarCast(lSame, Decimal(7), varOleStr);
  if (VarType(lSame) <> varOleStr) or (string(lSame) <> '7') then
    Fail('VT_DECIMAL over a number, to OleStr');
  lSame := 'old';
  VarCast(lSame, Decimal(7), varString);
  if (VarType(lSame) <> varString) or (string(lSame) <> '7') then
    Fail('VT_DECIMAL over a string, to String');
  lSame := LongInt(9);
  VarCast(lSame, Decimal(7), varUString);
  if (VarType(lSame) <> varUString) or (string(lSame) <> '7') then
    Fail('VT_DECIMAL over a number, to UString');
  lSame := 'old';
  try
    VarCast(lSame, Decimal(5000000000), varInteger);
    Fail('VT_DECIMAL 5e9 over a string: no exception');
  except
    on E: EVariantOverflowError do
      ;
  end;
  if string(lSame) <> 'old' then
    Fail('a refused conversion changed the destination');

  { a nil reference is Windows' to refuse, for a type the routines have no arm for;
    one to a type they read stays with them, and a variant by a nil reference too }
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := 14 or varByRef;
  CheckCast('VT_DECIMAL by a nil reference', Variant(lRef), varInteger, 'Integer', '', eTypeCast);
  lRef.vType := varEmpty or varByRef;
  CheckCast('Empty by a nil reference', Variant(lRef), varInteger, 'Integer', '', eBadVarType);
  lRef.vType := varInteger or varByRef;
  CheckCast('Integer by a nil reference', Variant(lRef), varDouble, 'Double', '', eBare);
  lRef.vType := varVariant or varByRef;
  CheckCast('a variant by a nil reference', Variant(lRef), varDouble, 'Double', '', eBare);
  lRef.vType := varEmpty;

  { a cast to a type that is not simple keeps its own path: Windows would refuse this one }
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.vType := $0030;
  lSame := 1;
  VarCast(lSame, Variant(lRef), varEmpty);
  if not VarIsEmpty(lSame) then
    Fail('$0030 VarCast Empty');
  VarCast(lSame, Variant(lRef), varNull);
  if not VarIsNull(lSame) then
    Fail('$0030 VarCast Null');
  lRef.vType := varEmpty;

  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
