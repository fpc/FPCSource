{ Tests of the conversion of variants that the variants unit hands to Windows. }

unit utcVarSysConv;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Variants, fpcunit, testregistry, utcVariants;

type
  { TTestVariantSystemConversions }

  TTestVariantSystemConversions = class(TVariantTestCase)
  private
    procedure AssertCast(const aName: string; const aSource: Variant; aType: TVarType; const aExpected: string;
      aClass: ExceptClass = nil);
    procedure AssertAssigned(const aName: string; const aSource: Variant; aType: TVarType; const aExpected: string;
      aClass: ExceptClass = nil);
    procedure CheckAll(const aName: string; const aSource: Variant; aClass: ExceptClass = nil);
    procedure CheckDispatch(const aName: string; aObject: TValueDispatch; const aSource: Variant);
  published
    procedure TestConverted;
    procedure TestConvertedReferences;
    procedure TestMismatch;
    procedure TestUnknownTypes;
    procedure TestCustomTypes;
    procedure TestInterfaces;
    procedure TestDispatchValue;
    procedure TestDispatchRefusedValue;
    procedure TestDispatchToUnknown;
    procedure TestIntRange;
    procedure TestDecimalRange;
    procedure TestDecimalFraction;
    procedure TestDestination;
    procedure TestNilReference;
    procedure TestCastToEmptyAndNull;
  end;

implementation

const
  cVarInt = 22;
  cVarUInt = 23;
  cVarUnknownCode = $0030;
  cParamNotFound = HResult($80020004);
  cTypes: array[0..15] of TVarType = (varSmallInt, varInteger, varSingle, varDouble, varCurrency, varOleStr, varBoolean,
    varShortInt, varByte, varWord, varLongWord, varInt64, varQWord, varString, varUString, varDate);

// Make a variant with a decimal
function Decimal(aLow: QWord; aNegative: Boolean = False; aScale: Byte = 0): Variant;

var
  lData: TVarData;

begin
  FillChar(lData, SizeOf(lData), 0);
  lData.vType := varDecimal;
  lData.vQWord := aLow;
  PByte(@lData)[2] := aScale;
  if aNegative then
    PByte(@lData)[3] := $80;
  Result := Variant(lData);
end;


// Make a value of type aType without a conversion
function MakeRaw(aType: TVarType; aValue: LongInt): TVarData;

begin
  FillChar(Result, SizeOf(Result), 0);
  Result.vType := aType;
  Result.vInteger := aValue;
end;


// Assign aSource to a variable of the type for aType, and return its text
function AssignTo(const aSource: Variant; aType: TVarType): string;

var
  lInt: LongInt;
  lByte: Byte;
  lInt64: Int64;
  lQWord: QWord;
  lBool: Boolean;
  lSingle: Single;
  lDouble: Double;
  lCurrency: Currency;
  lDate: TDateTime;
  lAnsi: AnsiString;
  lWide: WideString;
  lUnicode: UnicodeString;

begin
  Result := '';
  case aType of
    varInteger:
      begin
      lInt := aSource;
      Result := IntToStr(lInt);
      end;
    varByte:
      begin
      lByte := aSource;
      Result := IntToStr(lByte);
      end;
    varInt64:
      begin
      lInt64 := aSource;
      Result := IntToStr(lInt64);
      end;
    varQWord:
      begin
      lQWord := aSource;
      Result := IntToStr(lQWord);
      end;
    varBoolean:
      begin
      lBool := aSource;
      Result := BoolToStr(lBool, True);
      end;
    varSingle:
      begin
      lSingle := aSource;
      Result := FloatToStr(lSingle);
      end;
    varDouble:
      begin
      lDouble := aSource;
      Result := FloatToStr(lDouble);
      end;
    varCurrency:
      begin
      lCurrency := aSource;
      Result := CurrToStr(lCurrency);
      end;
    varDate:
      begin
      lDate := aSource;
      Result := FloatToStr(lDate);
      end;
    varString:
      begin
      lAnsi := aSource;
      Result := lAnsi;
      end;
    varOleStr:
      begin
      lWide := aSource;
      Result := string(lWide);
      end;
    varUString:
      begin
      lUnicode := aSource;
      Result := string(lUnicode);
      end;
  end;
end;


{ TTestVariantSystemConversions }

{ Without aClass the cast has to give aExpected }
procedure TTestVariantSystemConversions.AssertCast(const aName: string; const aSource: Variant; aType: TVarType;
  const aExpected: string; aClass: ExceptClass);

var
  lDest: Variant;
  lRaised: TClass;
  lName: string;

begin
  lName := aName + ' cast to ' + VarTypeAsText(aType);
  lRaised := nil;
  try
    VarCast(lDest, aSource, aType);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(lName, aClass, lRaised);
  if aClass <> nil then
    Exit;
  AssertEquals(lName + ': type', aType, VarType(lDest));
  AssertEquals(lName, aExpected, VarToStr(lDest));
end;


{ Without aClass the assignment has to give aExpected }
procedure TTestVariantSystemConversions.AssertAssigned(const aName: string; const aSource: Variant; aType: TVarType;
  const aExpected: string; aClass: ExceptClass);

var
  lActual, lName: string;
  lRaised: TClass;

begin
  lName := aName + ' assigned to ' + VarTypeAsText(aType);
  lRaised := nil;
  try
    lActual := AssignTo(aSource, aType);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(lName, aClass, lRaised);
  if aClass = nil then
    AssertEquals(lName, aExpected, lActual);
end;


{ Convert a value of 7 with 16 casts and 13 assignments }
procedure TTestVariantSystemConversions.CheckAll(const aName: string; const aSource: Variant; aClass: ExceptClass);

const
  cAssignTypes: array[0..11] of TVarType = (varInteger, varByte, varInt64, varQWord, varBoolean, varSingle, varDouble,
    varCurrency, varDate, varString, varOleStr, varUString);

var
  lType: TVarType;
  lDate: TDateTime;
  lRaised: TClass;

begin
  for lType in cTypes do
    case lType of
      varBoolean: AssertCast(aName, aSource, lType, 'True', aClass);
      varDate: AssertCast(aName, aSource, lType, DateTimeToStr(7), aClass);
    else
      AssertCast(aName, aSource, lType, '7', aClass);
    end;
  for lType in cAssignTypes do
    if lType = varBoolean then
      AssertAssigned(aName, aSource, lType, 'True', aClass)
    else
      AssertAssigned(aName, aSource, lType, '7', aClass);
  lDate := 0;
  lRaised := nil;
  try
    lDate := VarToDateTime(aSource);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aName + ' with VarToDateTime', aClass, lRaised);
  if aClass = nil then
    AssertEquals(aName + ' with VarToDateTime', 7, lDate, 0);
end;


procedure TTestVariantSystemConversions.TestConverted;

begin
  CheckAll('Integer', 7);
  CheckAll('VT_INT', Variant(MakeRaw(cVarInt, 7)));
  CheckAll('VT_UINT', Variant(MakeRaw(cVarUInt, 7)));
  CheckAll('VT_DECIMAL', Decimal(7));
end;


procedure TTestVariantSystemConversions.TestConvertedReferences;

var
  lInner, lRef: TVarData;

begin
  lInner := TVarData(Decimal(7));
  MakeRef(lRef, varDecimal, @lInner);
  CheckAll('VT_DECIMAL by reference', Variant(lRef));
  MakeRef(lRef, varVariant, @lInner);
  CheckAll('VT_DECIMAL in a variant by reference', Variant(lRef));
  lInner := MakeRaw(cVarInt, 7);
  CheckAll('VT_INT in a variant by reference', Variant(lRef));
  MakeRef(lRef, cVarInt, @lInner.vInteger);
  CheckAll('VT_INT by reference', Variant(lRef));
end;


procedure TTestVariantSystemConversions.TestMismatch;

var
  lArray: Variant;

begin
  CheckAll('varError', VarAsError(cParamNotFound), EVariantTypeCastError);
  lArray := VarArrayCreate([0, 1], varInteger);
  CheckAll('Array', lArray, EVariantTypeCastError);
  CheckAll('Array by reference', VarArrayRef(lArray), EVariantTypeCastError);
end;


procedure TTestVariantSystemConversions.TestUnknownTypes;

var
  lInner, lRef: TVarData;

begin
  CheckAll('$0030', Variant(MakeRaw(cVarUnknownCode, 0)), EVariantBadVarTypeError);
  CheckAll('$0200', Variant(MakeRaw($0200, 0)), EVariantBadVarTypeError);
  FillChar(lInner, SizeOf(lInner), 0);
  MakeRef(lRef, varEmpty, @lInner);
  CheckAll('Empty by reference', Variant(lRef), EVariantBadVarTypeError);
  MakeRef(lRef, varNull, @lInner);
  CheckAll('Null by reference', Variant(lRef), EVariantBadVarTypeError);
end;


procedure TTestVariantSystemConversions.TestCustomTypes;

var
  lType: TPlainVariantType;
  lInner, lRef: TVarData;
  lRaised: TClass;

begin
  lType := TPlainVariantType.Create;
  try
    lInner := MakeRaw(lType.VarType, 0);
    MakeRef(lRef, lType.VarType, @lInner);
    CheckAll('Custom type by reference', Variant(lRef), EVariantBadVarTypeError);
    MakeRef(lRef, varVariant, @lInner);
    CheckAll('Variant by reference to a custom type', Variant(lRef), EVariantError);
    lRaised := nil;
    try
      VarToDateTime(Variant(lInner));
    except
      on E: Exception do
        lRaised := E.ClassType;
    end;
    AssertRaised('Custom type with VarToDateTime', EVariantTypeCastError, lRaised);
  finally
    lType.Free;
  end;
end;


procedure TTestVariantSystemConversions.TestInterfaces;

var
  lDispatch: IDispatch;
  lUnknown: IUnknown;

begin
  lDispatch := TValueDispatch.Create;
  CheckAll('IDispatch without a value', lDispatch, EVariantError);
  lUnknown := TInterfacedObject.Create;
  CheckAll('IUnknown', lUnknown, EVariantError);
end;


procedure TTestVariantSystemConversions.CheckDispatch(const aName: string; aObject: TValueDispatch; const aSource: Variant);

const
  cConversions = 29;

begin
  aObject.Invokes := 0;
  CheckAll(aName, aSource);
  AssertEquals(aName + ': reads of the property', cConversions, aObject.Invokes);
end;


procedure TTestVariantSystemConversions.TestDispatchValue;

var
  lObject: TValueDispatch;
  lDispatch: IDispatch;
  lVar: Variant;
  lRef: TVarData;

begin
  lObject := TValueDispatch.Create(Decimal(7));
  lDispatch := lObject;
  lVar := lDispatch;
  CheckDispatch('IDispatch with a VT_DECIMAL', lObject, lVar);
  MakeRef(lRef, varVariant, @lVar);
  CheckAll('IDispatch with a VT_DECIMAL in a variant by reference', Variant(lRef));
  lObject.Value := LongInt(7);
  CheckDispatch('IDispatch with an Integer', lObject, lVar);
end;


procedure TTestVariantSystemConversions.TestDispatchRefusedValue;

var
  lObject: TValueDispatch;
  lDispatch: IDispatch;
  lVar: Variant;

begin
  lObject := TValueDispatch.Create(VarAsError(cParamNotFound));
  lDispatch := lObject;
  lVar := lDispatch;
  CheckAll('IDispatch with a varError', lVar, EVariantTypeCastError);
  lObject.Value := Null;
  AssertCast('IDispatch with a Null', lVar, varInteger, '', EVariantError);
  AssertAssigned('IDispatch with a Null', lVar, varInt64, '', EVariantError);
  lObject.Value := VarFromDateTime(MaxDateTime + 1);
  AssertCast('IDispatch with a date out of range', lVar, varDate, '', EVariantError);
end;


procedure TTestVariantSystemConversions.TestDispatchToUnknown;

var
  lObject: TValueDispatch;
  lDispatch: IDispatch;
  lVar, lDest: Variant;

begin
  lObject := TValueDispatch.Create(7);
  lDispatch := lObject;
  lVar := lDispatch;
  VarCast(lDest, lVar, varUnknown);
  AssertEquals('Type', varUnknown, VarType(lDest));
  AssertEquals('Reads of the property', 0, lObject.Invokes);
end;


procedure TTestVariantSystemConversions.TestIntRange;

var
  lInt, lUInt: TVarData;

begin
  lInt := MakeRaw(cVarInt, -1);
  AssertCast('VT_INT -1', Variant(lInt), varInt64, '-1');
  AssertCast('VT_INT -1', Variant(lInt), varLongWord, '', EVariantOverflowError);
  AssertCast('VT_INT -1', Variant(lInt), varQWord, '', EVariantOverflowError);
  AssertCast('VT_INT -1', Variant(lInt), varByte, '', EVariantOverflowError);
  AssertAssigned('VT_INT -1', Variant(lInt), varQWord, '', EVariantOverflowError);
  lUInt := MakeRaw(cVarUInt, 0);
  lUInt.vLongWord := 3000000000;
  AssertCast('VT_UINT 3e9', Variant(lUInt), varLongWord, '3000000000');
  AssertCast('VT_UINT 3e9', Variant(lUInt), varInt64, '3000000000');
  AssertCast('VT_UINT 3e9', Variant(lUInt), varQWord, '3000000000');
  AssertCast('VT_UINT 3e9', Variant(lUInt), varInteger, '-1294967296');
end;


procedure TTestVariantSystemConversions.TestDecimalRange;

const
  c1e19 = QWord(10000000000000000000);

begin
  AssertCast('5e9', Decimal(5000000000), varInt64, '5000000000');
  AssertCast('5e9', Decimal(5000000000), varQWord, '5000000000');
  AssertCast('5e9', Decimal(5000000000), varInteger, '', EVariantOverflowError);
  AssertCast('5e9', Decimal(5000000000), varLongWord, '', EVariantOverflowError);
  AssertAssigned('5e9', Decimal(5000000000), varInt64, '5000000000');
  AssertAssigned('5e9', Decimal(5000000000), varQWord, '5000000000');
  AssertCast('High(Int64)', Decimal(High(Int64)), varInt64, IntToStr(High(Int64)));
  AssertCast('High(Int64)', Decimal(High(Int64)), varQWord, IntToStr(High(Int64)));
  AssertCast('1e19', Decimal(c1e19), varInt64, '', EVariantOverflowError);
  AssertCast('1e19', Decimal(c1e19), varQWord, '', EVariantOverflowError);
  AssertAssigned('1e19', Decimal(c1e19), varInt64, '', EVariantOverflowError);
  AssertAssigned('1e19', Decimal(c1e19), varQWord, '', EVariantOverflowError);
  AssertCast('High(QWord)', Decimal(High(QWord)), varInt64, '', EVariantOverflowError);
  AssertCast('High(QWord)', Decimal(High(QWord)), varQWord, '', EVariantOverflowError);
  AssertCast('-7', Decimal(7, True), varInt64, '-7');
  AssertCast('-7', Decimal(7, True), varQWord, '', EVariantOverflowError);
  AssertAssigned('-7', Decimal(7, True), varQWord, '', EVariantOverflowError);
end;


procedure TTestVariantSystemConversions.TestDecimalFraction;

begin
  AssertCast('7.5', Decimal(75, False, 1), varDouble, FloatToStr(7.5));
  AssertCast('7.5', Decimal(75, False, 1), varCurrency, CurrToStr(7.5));
  AssertCast('7.5', Decimal(75, False, 1), varInteger, '8');
  AssertCast('7.5', Decimal(75, False, 1), varInt64, '8');
  AssertCast('6.5', Decimal(65, False, 1), varInt64, '6');
end;


procedure TTestVariantSystemConversions.TestDestination;

  procedure CheckOver(const aName: string; const aOld: Variant; aType: TVarType);

  var
    lDest: Variant;

  begin
    lDest := aOld;
    VarCast(lDest, Decimal(7), aType);
    AssertEquals(aName + ': type', aType, VarType(lDest));
    AssertEquals(aName + ': value', '7', string(lDest));
  end;

var
  lDest: Variant;
  lRaised: TClass;

begin
  lDest := Decimal(7);
  VarCast(lDest, lDest, varInteger);
  AssertEquals('Cast onto itself: type', varInteger, VarType(lDest));
  AssertEquals('Cast onto itself: value', 7, Integer(lDest));
  CheckOver('OleStr over a number', LongInt(9), varOleStr);
  CheckOver('String over a string', 'old', varString);
  CheckOver('UString over a number', LongInt(9), varUString);
  lDest := 'old';
  lRaised := nil;
  try
    VarCast(lDest, Decimal(5000000000), varInteger);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised('5e9 over a string', EVariantOverflowError, lRaised);
  AssertEquals('Destination of a refused conversion', 'old', string(lDest));
end;


procedure TTestVariantSystemConversions.TestNilReference;

var
  lRef: TVarData;

begin
  MakeRef(lRef, varDecimal, nil);
  AssertCast('VT_DECIMAL by a nil reference', Variant(lRef), varInteger, '', EVariantTypeCastError);
  MakeRef(lRef, varEmpty, nil);
  AssertCast('Empty by a nil reference', Variant(lRef), varInteger, '', EVariantBadVarTypeError);
  MakeRef(lRef, varInteger, nil);
  AssertCast('Integer by a nil reference', Variant(lRef), varDouble, '', EVariantError);
  MakeRef(lRef, varVariant, nil);
  AssertCast('Variant by a nil reference', Variant(lRef), varDouble, '', EVariantError);
end;


procedure TTestVariantSystemConversions.TestCastToEmptyAndNull;

var
  lSource: TVarData;
  lDest: Variant;

begin
  lSource := MakeRaw(cVarUnknownCode, 0);
  lDest := 1;
  VarCast(lDest, Variant(lSource), varEmpty);
  AssertTrue('Empty', VarIsEmpty(lDest));
  VarCast(lDest, Variant(lSource), varNull);
  AssertTrue('Null', VarIsNull(lDest));
end;


initialization
  RegisterTest(TTestVariantSystemConversions);

end.
