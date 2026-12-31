{ Tests of the conversion of variants to and from other types, and between variant types. }

unit utcVarConv;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Math, TypInfo, Types, Variants, VarUtils, FmtBCD, fpcunit, testregistry, utcVariants;

type
  { TTestVariantNumbers }

  TTestVariantNumbers = class(TVariantTestCase)
  private
    procedure AssertNarrows(const aName: string; const aValue: Variant; const aCasts, aAssigns: string);
    procedure AssertOutcome(const aMessage, aText: string; aType: TVarType; const aValue: Variant);
    procedure AssertInt64(const aText, aInt64, aQWord: string);
    procedure CheckIntegerRef(aValue: LongInt);
    procedure CheckNot(aValue: Int64; aType: TVarType);
    procedure CheckOle(const aName, aText: string; aType: TVarType; const aValue: Variant);
    procedure CheckFloat(const aValue: Variant; aExpected: Double);
  published
    procedure TestAssignedTypes;
    procedure TestBetweenIntegers;
    procedure TestIntegerToBoolean;
    procedure TestFloats;
    procedure TestEnumeration;
    procedure TestDate;
    procedure TestNarrowIntegers;
    procedure TestNarrowFloats;
    procedure TestNarrowStrings;
    procedure TestNarrowReferences;
    procedure TestNarrowDispatch;
    procedure TestNarrowOle;
    procedure TestNarrowOtherWays;
    procedure TestOverflowMessages;
    procedure TestSetMasks;
    procedure TestStringToInt64;
    procedure TestAskedTypes;
    procedure TestIntegerReference;
    procedure TestDumpIntegerReference;
    procedure TestNot;
    procedure TestInt64ToOle;
    procedure TestChangeType;
  end;

  { TTestVariantStrings }

  TTestVariantStrings = class(TVariantTestCase)
  private
    procedure CheckDest(const aName: string; const aDest, aSource: Variant; const aExpected: UnicodeString);
    procedure CheckSelf(const aName: string; const aValue: Variant; const aExpected: UnicodeString);
    procedure CheckRefusedCast(const aName: string; const aDest: Variant);
    procedure CheckChangeType(const aSource: TVarData; const aExpected: UnicodeString);
  published
    procedure TestCastOverNumber;
    procedure TestCastOverString;
    procedure TestCastOverItself;
    procedure TestRefusedCast;
    procedure TestReleaseString;
    procedure TestChangeType;
    procedure TestRawByteString;
    procedure TestCurrencyAndDate;
    procedure TestReference;
    procedure TestDispatch;
    procedure TestDispatchWithoutValue;
  end;

  { TTestVariantNulls }

  TTestVariantNulls = class(TVariantTestCase)
  private
    FNull: Variant;
    FRef: TVarData;
    procedure CheckCasts(const aName: string; const aSource: Variant);
    procedure CheckRefused(const aName: string; const aSource: Variant);
  protected
    procedure SetUp; override;
  published
    procedure TestNullPtr;
    procedure TestInterfaces;
    procedure TestCastToEmpty;
    procedure TestAssignNull;
    procedure TestCasts;
    procedure TestCastsWithText;
    procedure TestCastToNullAndEmpty;
    procedure TestCastItself;
    procedure TestToString;
    procedure TestToDateTime;
    procedure TestStrict;
  end;

  { TTestVariantCurrency }

  TTestVariantCurrency = class(TVariantTestCase)
  private
    procedure AssertRefused(const aName: string; const aValue: Variant);
    procedure AssertAccepted(const aName: string; const aValue: Variant; aRaw: Int64; aTolerance: Int64 = 0);
    procedure AssertRounded(const aName: string; const aValue: Variant; aMode: TFPURoundingMode; aRaw: Int64; aRefused: Boolean);
    procedure AssertCustom(aType: TCustomVariantType; aValue: Double; aRaw: Int64; aRefused: Boolean);
    procedure AssertOperandRefused(const aName: string; const aValue: Variant);
  published
    procedure TestToString;
    procedure TestIntegers;
    procedure TestReferences;
    procedure TestFloats;
    procedure TestNaN;
    procedure TestRounding;
    procedure TestOperands;
    procedure TestCustomType;
  end;

  { TTestVariantDecimals }

  TTestVariantDecimals = class(TVariantTestCase)
  private
    procedure CheckCopyRef(const aName: string; aFirstWord: Word; aScale, aSign: Byte; aHigh: LongWord; aLow: QWord);
    procedure CheckChangeRef(aType: TVarType);
  published
    procedure TestVarUtils;
    procedure TestVariant;
    procedure TestCopyReference;
    procedure TestChangeReference;
  end;

  { TTestVariantToDateTime }

  TTestVariantToDateTime = class(TVariantTestCase)
  private
    procedure AssertDate(const aName: string; aExpected: TDateTime; const aValue: Variant);
    procedure AssertRefused(const aName: string; const aValue: Variant; aClass: ExceptClass);
  protected
    procedure SetUp; override;
  published
    procedure TestSimpleTypes;
    procedure TestCustomType;
    procedure TestOtherManager;
    procedure TestNull;
  end;

implementation

type
  TBit = (b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15,
    b16, b17, b18, b19, b20, b21, b22, b23, b24, b25, b26, b27, b28, b29, b30, b31);
  TBits = set of TBit;

  {$M+}
  TSetHolder = class
  private
    FBits: TBits;
  published
    property Bits: TBits read FBits write FBits;
  end;
  {$M-}

  { Hands its double to every conversion }
  TDoubleVariantType = class(TPlainVariantType)
  public
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

  { A day number that casts to a date, to an integer from 50000 on, and refuses when it is negative }
  TDayVariantType = class(TPlainVariantType)
  public
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

const
  cIntegerTypes: array[0..6] of TVarType = (varShortInt, varSmallInt, varInteger, varByte, varWord, varLongWord, varInt64);
  cIntegerNames: array[0..6] of string = ('shortint', 'smallint', 'longint', 'byte', 'word', 'dword', 'int64');
  cAllRefused = 'EVariantError EVariantError EVariantError EVariantError EVariantError EVariantError EVariantError';
  cNumberTypes: array[0..12] of TVarType = (varSmallInt, varInteger, varShortInt, varByte, varWord, varLongWord,
    varInt64, varQWord, varBoolean, varSingle, varDouble, varCurrency, varDate);
  cTextTypes: array[0..2] of TVarType = (varString, varOleStr, varUString);
  cMaxCurrency = Int64(922337203685477);
  cMaxRaw = Int64(9223372036854775000);
{$IF DEFINED(FPUX87) OR DEFINED(FPUSSE)}
  { The x87 scales a double without rounding it }
  cScaledInDouble = False;
  cScaleTolerance = 0;
{$ELSE}
  cScaledInDouble = True;
  cScaleTolerance = 2048;
{$ENDIF}

var
  Sink: LongInt;

// Return the text for an exception, 'OVF' for an EVariantOverflowError
function Outcome(aError: Exception): string;

begin
  if aError.ClassType = EVariantOverflowError then
    Result := 'OVF'
  else
    Result := aError.ClassName;
end;


// Return the result of VarAsType, or its exception
function ViaCast(const aValue: Variant; aType: TVarType): string;

var
  lResult: Variant;

begin
  try
    lResult := VarAsType(aValue, aType);
    if VarType(lResult) = aType then
      Result := VarToStr(lResult)
    else
      Result := 'vartype ' + IntToStr(VarType(lResult));
  except
    on E: Exception do
      Result := Outcome(E);
  end;
end;


// Return the result of VarCast, or its exception
function ViaVarCast(const aValue: Variant; aType: TVarType): string;

var
  lResult: Variant;

begin
  try
    VarCast(lResult, aValue, aType);
    Result := VarToStr(lResult);
  except
    on E: Exception do
      Result := Outcome(E);
  end;
end;


// Return the result of the assignment to a variable of the integer type aType, or its exception
function ViaAssign(const aValue: Variant; aType: TVarType): string;

var
  lShortInt: ShortInt;
  lSmallInt: SmallInt;
  lLongInt: LongInt;
  lByte: Byte;
  lWord: Word;
  lLongWord: LongWord;
  lInt64: Int64;
  lQWord: QWord;

begin
  Result := '';
  try
    case aType of
      varShortInt:
        begin
        lShortInt := aValue;
        Result := IntToStr(lShortInt);
        end;
      varSmallInt:
        begin
        lSmallInt := aValue;
        Result := IntToStr(lSmallInt);
        end;
      varInteger:
        begin
        lLongInt := aValue;
        Result := IntToStr(lLongInt);
        end;
      varByte:
        begin
        lByte := aValue;
        Result := IntToStr(lByte);
        end;
      varWord:
        begin
        lWord := aValue;
        Result := IntToStr(lWord);
        end;
      varLongWord:
        begin
        lLongWord := aValue;
        Result := IntToStr(lLongWord);
        end;
      varInt64:
        begin
        lInt64 := aValue;
        Result := IntToStr(lInt64);
        end;
      varQWord:
        begin
        lQWord := aValue;
        Result := IntToStr(lQWord);
        end;
    end;
  except
    on E: Exception do
      Result := Outcome(E);
  end;
end;


// Return the result of the assignment of an OleVariant to a variable of the integer type aType, or its exception
function ViaOle(const aValue: OleVariant; aType: TVarType): string;

var
  lByte: Byte;
  lLongWord: LongWord;
  lInt64: Int64;
  lQWord: QWord;

begin
  Result := '';
  try
    case aType of
      varByte:
        begin
        lByte := aValue;
        Result := IntToStr(lByte);
        end;
      varLongWord:
        begin
        lLongWord := aValue;
        Result := IntToStr(lLongWord);
        end;
      varInt64:
        begin
        lInt64 := aValue;
        Result := IntToStr(lInt64);
        end;
      varQWord:
        begin
        lQWord := aValue;
        Result := IntToStr(lQWord);
        end;
    end;
  except
    on E: Exception do
      Result := Outcome(E);
  end;
end;


// Return the result of the assignment to a TError, or its exception
function ViaError(const aValue: Variant): string;

var
  lError: TError;

begin
  try
    lError := aValue;
    Result := IntToStr(lError);
  except
    on E: Exception do
      Result := Outcome(E);
  end;
end;


// Return the result of the assignment to a NativeInt, or its exception
function ViaNativeInt(const aValue: Variant): string;

var
  lInt: NativeInt;

begin
  try
    lInt := aValue;
    Result := IntToStr(lInt);
  except
    on E: Exception do
      Result := Outcome(E);
  end;
end;


// Return the result of the assignment to a NativeUInt, or its exception
function ViaNativeUInt(const aValue: Variant): string;

var
  lInt: NativeUInt;

begin
  try
    lInt := aValue;
    Result := IntToStr(lInt);
  except
    on E: Exception do
      Result := Outcome(E);
  end;
end;


// Return the mask of a set property after setting it to aValue, or the exception
function ViaSetMask(const aValue: Variant): string;

var
  lHolder: TSetHolder;

begin
  lHolder := TSetHolder.Create;
  try
    try
      SetPropValue(lHolder, 'Bits', aValue);
      Result := IntToStr(Int64(LongWord(lHolder.Bits)));
    except
      on E: Exception do
        Result := Outcome(E);
    end;
  finally
    lHolder.Free;
  end;
end;


// Return the message of the exception of VarAsType
function CastMessage(const aValue: Variant; aType: TVarType): string;

begin
  Result := 'no exception';
  try
    VarAsType(aValue, aType);
  except
    on E: Exception do
      Result := E.Message;
  end;
end;


// Return the message of the exception of an assignment to a LongInt
function AssignMessage(const aValue: Variant): string;

var
  lInt: LongInt;

begin
  try
    lInt := aValue;
    Result := 'no exception, ' + IntToStr(lInt);
  except
    on E: Exception do
      Result := E.Message;
  end;
end;


// Fill the stack below the caller with a type code that VariantClear refuses
procedure DirtyStack; noinline;

var
  lBytes: array[0..4095] of Byte;
  lIndex: Integer;

begin
  FillChar(lBytes, SizeOf(lBytes), $0F);
  for lIndex := 0 to High(lBytes) do
    Inc(Sink, lBytes[lIndex]);
end;


// Make a variant of type varUString
function MakeUString(const aText: UnicodeString): Variant;

begin
  Result := Unassigned;
  TVarData(Result).vType := varUString;
  TVarData(Result).vUString := nil;
  UnicodeString(TVarData(Result).vUString) := aText;
end;


// Set aDest to a varUString, without a temporary in the caller
procedure SetUString(var aDest: Variant; const aText: UnicodeString);

begin
  aDest := MakeUString(aText);
end;


// Make a variant of type varQWord
function MakeQWord(aValue: QWord): Variant;

begin
  Result := Unassigned;
  TVarData(Result).vType := varQWord;
  TVarData(Result).vQWord := aValue;
end;


// Return the 64-bit representation of aValue
function RawOf(const aValue: Currency): Int64;

begin
  Result := PInt64(@aValue)^;
end;


// Check whether two representations have the same sign and differ by at most aTolerance
function Near(aActual, aExpected, aTolerance: Int64): Boolean;

begin
  Result := ((aActual < 0) = (aExpected < 0)) and (Abs(aActual - aExpected) <= aTolerance);
end;


// Make a decimal in the layout of Windows
procedure MakeDecimal(out aDecimal: TVarData; aFirstWord: Word; aScale, aSign: Byte; aHigh: LongWord; aLow: QWord);

begin
  FillChar(aDecimal, SizeOf(aDecimal), 0);
  PWord(@aDecimal)^ := aFirstWord;
  PByte(@aDecimal)[2] := aScale;
  PByte(@aDecimal)[3] := aSign;
  Move(aHigh, PByte(@aDecimal)[4], SizeOf(aHigh));
  Move(aLow, PByte(@aDecimal)[8], SizeOf(aLow));
end;


// Make a decimal in which every byte has a value
procedure MakeFullDecimal(out aDecimal: TVarData);

begin
  MakeDecimal(aDecimal, varDecimal, 4, $80, $01020304, $1122334455667788);
end;


// Check whether aDecimal is the decimal of MakeFullDecimal
function IsFullDecimal(const aDecimal: TVarData): Boolean;

var
  lExpected: TVarData;

begin
  MakeFullDecimal(lExpected);
  Result := CompareByte(aDecimal, lExpected, 16) = 0;
end;


// Check whether a decimal passed by value is the decimal of MakeFullDecimal
function IsFullDecimalByValue(aValue: Variant): Boolean;

begin
  Result := IsFullDecimal(TVarData(aValue));
end;


// Return aValue
function PassRaw(const aValue: RawByteString): RawByteString;

begin
  Result := aValue;
end;


// Variant manager routine that reads a date as a number
function NumberToDateTime(const aValue: Variant): TDateTime;

begin
  Result := Double(aValue);
end;


// Variant manager routine that refuses every cast
procedure RefuseCast(var aDest: Variant; const aSource: Variant; aVarType: LongInt);

begin
  raise EVariantTypeCastError.Create('Cast refused');
end;


{ TDoubleVariantType }

procedure TDoubleVariantType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);

begin
  Dest.vType := varDouble;
  Dest.vDouble := Source.vDouble;
end;


{ TDayVariantType }

procedure TDayVariantType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);

begin
  if (aVarType <> varDate) or (Source.vInteger < 0) then
    RaiseCastError;
  if Source.vInteger >= 50000 then
    begin
    Dest.vType := varInteger;
    Dest.vInteger := Source.vInteger;
    end
  else
    begin
    Dest.vType := varDate;
    Dest.vDate := Source.vInteger;
    end;
end;


{ TTestVariantNumbers }

{ aCasts and aAssigns have the results of VarAsType and of an assignment, in the order of cIntegerTypes }
procedure TTestVariantNumbers.AssertNarrows(const aName: string; const aValue: Variant; const aCasts, aAssigns: string);

var
  lCasts, lAssigns: TStringArray;
  lIndex: Integer;

begin
  lCasts := aCasts.Split([' ']);
  lAssigns := aAssigns.Split([' ']);
  AssertEquals(aName + ': number of casts', Length(cIntegerTypes), Length(lCasts));
  AssertEquals(aName + ': number of assignments', Length(cIntegerTypes), Length(lAssigns));
  for lIndex := 0 to High(cIntegerTypes) do
    begin
    AssertEquals(aName + ' with VarAsType to ' + cIntegerNames[lIndex], lCasts[lIndex], ViaCast(aValue, cIntegerTypes[lIndex]));
    AssertEquals(aName + ' assigned to ' + cIntegerNames[lIndex], lAssigns[lIndex], ViaAssign(aValue, cIntegerTypes[lIndex]));
    end;
end;


procedure TTestVariantNumbers.AssertOutcome(const aMessage, aText: string; aType: TVarType; const aValue: Variant);

begin
  AssertEquals(aMessage + ': type', aType, VarType(aValue));
  AssertEquals(aMessage + ': value', aText, VarToStr(aValue));
end;


procedure TTestVariantNumbers.TestAssignedTypes;

var
  lVar: Variant;
  lData: TVarData;

begin
  VariantInit(lData);
  AssertEquals('testv1: VariantInit', varEmpty, lData.vType);
  lVar := LongInt(1);
  AssertOutcome('testv2: LongInt', '1', varInteger, lVar);
  lVar := SmallInt(2);
  AssertOutcome('testv2: SmallInt', '2', varSmallInt, lVar);
  lVar := ShortInt(3);
  AssertOutcome('testv2: ShortInt', '3', varShortInt, lVar);
  lVar := Cardinal(4);
  AssertOutcome('testv2: Cardinal', '4', varLongWord, lVar);
  lVar := Word(5);
  AssertOutcome('testv2: Word', '5', varWord, lVar);
  lVar := Byte(6);
  AssertOutcome('testv2: Byte', '6', varByte, lVar);
  lVar := Int64(7);
  AssertOutcome('testv2: Int64', '7', varInt64, lVar);
  lVar := QWord(8);
  AssertOutcome('testv2: QWord', '8', varQWord, lVar);
end;


procedure TTestVariantNumbers.TestBetweenIntegers;

var
  lValues: array[1..8] of Variant;
  lIndex: Integer;
  lType: TVarType;

begin
  lValues[1] := LongInt(1);
  lValues[2] := SmallInt(2);
  lValues[3] := ShortInt(3);
  lValues[4] := Cardinal(4);
  lValues[5] := Word(5);
  lValues[6] := Byte(6);
  lValues[7] := Int64(7);
  lValues[8] := QWord(8);
  for lIndex := 1 to 8 do
    begin
    for lType in cIntegerTypes do
      AssertEquals('testv3, testv4: from ' + VarTypeAsText(VarType(lValues[lIndex])) + ' to ' + VarTypeAsText(lType),
        IntToStr(lIndex), ViaAssign(lValues[lIndex], lType));
    AssertEquals('testv3, testv4: from ' + VarTypeAsText(VarType(lValues[lIndex])) + ' to QWord',
      IntToStr(lIndex), ViaAssign(lValues[lIndex], varQWord));
    end;
end;


procedure TTestVariantNumbers.TestIntegerToBoolean;

  procedure CheckBoolean(const aName: string; aExpected: Boolean; const aValue: Variant);

  var
    lBoolean: Boolean;

  begin
    lBoolean := aValue;
    AssertEquals('testv5: ' + aName, aExpected, lBoolean);
  end;

var
  lValue: Integer;

begin
  for lValue := -1 to 1 do
    begin
    CheckBoolean('LongInt', lValue <> 0, LongInt(lValue));
    CheckBoolean('SmallInt', lValue <> 0, SmallInt(lValue));
    CheckBoolean('ShortInt', lValue <> 0, ShortInt(lValue));
    CheckBoolean('Int64', lValue <> 0, Int64(lValue));
    CheckBoolean('Cardinal', lValue <> 0, Cardinal(lValue));
    CheckBoolean('Word', lValue <> 0, Word(lValue));
    CheckBoolean('Byte', lValue <> 0, Byte(lValue));
    CheckBoolean('QWord', lValue <> 0, QWord(Int64(lValue)));
    end;
  AssertEquals('testv6: True to QWord', '18446744073709551615', ViaAssign(True, varQWord));
  AssertEquals('testv6: False to QWord', '0', ViaAssign(False, varQWord));
end;


procedure TTestVariantNumbers.CheckFloat(const aValue: Variant; aExpected: Double);

var
  lName: string;
  lRounded: Int64;
  lDouble: Double;
  lSingle: Single;
  lExtended: Extended;
  lBoolean: Boolean;

begin
  lName := 'testv8: ' + FloatToStr(aExpected);
  lRounded := Round(aExpected);
  AssertEquals(lName + ' to Int64', IntToStr(lRounded), ViaAssign(aValue, varInt64));
  AssertEquals(lName + ' to LongInt', IntToStr(LongInt(lRounded)), ViaAssign(aValue, varInteger));
  AssertEquals(lName + ' to SmallInt', IntToStr(SmallInt(lRounded)), ViaAssign(aValue, varSmallInt));
  AssertEquals(lName + ' to ShortInt', IntToStr(ShortInt(lRounded)), ViaAssign(aValue, varShortInt));
  AssertEquals(lName + ' to QWord', IntToStr(QWord(lRounded)), ViaAssign(aValue, varQWord));
  AssertEquals(lName + ' to Cardinal', IntToStr(Cardinal(lRounded)), ViaAssign(aValue, varLongWord));
  AssertEquals(lName + ' to Word', IntToStr(Word(lRounded)), ViaAssign(aValue, varWord));
  AssertEquals(lName + ' to Byte', IntToStr(Byte(lRounded)), ViaAssign(aValue, varByte));
  lDouble := aValue;
  AssertTrue(lName + ' to Double', lDouble = aExpected);
  lExtended := aValue;
  AssertTrue(lName + ' to Extended', lExtended = aExpected);
  lSingle := aValue;
  AssertEquals(lName + ' to Single', aExpected, lSingle, Abs(aExpected) * 1e-6 + 1e-38);
  lBoolean := aValue;
  AssertEquals(lName + ' to Boolean', aExpected <> 0, lBoolean);
end;


procedure TTestVariantNumbers.TestFloats;

const
  cValues: array[0..9] of Double = (0, 0.1, 0.02, 0.003, 0.0004, 10, 200, 3000, 40000, 1e-39);

var
  lValue: Double;
  lSingle: Single;
  lVar: Variant;

begin
  lVar := Double(2.0E-2);
  AssertEquals('testv7: type of a Double', varDouble, VarType(lVar));
  AssertTrue('testv7: value of a Double', TVarData(lVar).vDouble = Double(2.0E-2));
  lVar := Extended(3.0E-3);
  AssertEquals('testv7: type of an Extended', varDouble, VarType(lVar));
  AssertTrue('testv7: value of an Extended', TVarData(lVar).vDouble = Double(3.0E-3));
  lSingle := 4.0E-4;
  lVar := lSingle;
  AssertEquals('testv7: type of a Single', varDouble, VarType(lVar));
  AssertTrue('testv7: value of a Single', TVarData(lVar).vDouble = lSingle);
  lVar := VarAsType(123.456, varSingle);
  AssertEquals('tw4634: type of a cast to Single', varSingle, VarType(lVar));
  for lValue in cValues do
    begin
    CheckFloat(lValue, lValue);
    CheckFloat(-lValue, -lValue);
    end;
  for lSingle in [Single(0), Single(0.003), Single(3000)] do
    begin
    CheckFloat(lSingle, lSingle);
    CheckFloat(-lSingle, -lSingle);
    end;
end;


procedure TTestVariantNumbers.TestEnumeration;

type
  TMyEnum = (One, Two, Three);

var
  lVar: Variant;
  lEnum: TMyEnum;

begin
  lEnum := Two;
  lVar := lEnum;
  AssertTrue('tw2763: value in the variant', lVar = 1);
  lEnum := lVar;
  AssertEquals('tw2763: value from the variant', Ord(Two), Ord(lEnum));
end;


procedure TTestVariantNumbers.TestDate;

var
  lDate, lBack: TDateTime;
  lVar: Variant;

begin
  lDate := EncodeDate(2005, 4, 19) + EncodeTime(12, 34, 56, 0);
  lVar := lDate;
  AssertEquals('tw3898: type', varDate, VarType(lVar));
  lBack := lVar;
  AssertTrue('tw3898: value', lDate = lBack);
end;


procedure TTestVariantNumbers.TestNarrowIntegers;

begin
  AssertNarrows('longint 0', LongInt(0), '0 0 0 0 0 0 0', '0 0 0 0 0 0 0');
  AssertNarrows('longint 200', LongInt(200), 'OVF 200 200 200 200 200 200', '-56 200 200 200 200 200 200');
  AssertNarrows('longint -1', LongInt(-1), '-1 -1 -1 OVF OVF OVF -1', '-1 -1 -1 255 65535 4294967295 -1');
  AssertNarrows('longint 300', LongInt(300), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  AssertNarrows('longint 70000', LongInt(70000), 'OVF OVF 70000 OVF OVF 70000 70000', '112 4464 70000 112 4464 70000 70000');
  AssertNarrows('longint 127', LongInt(127), '127 127 127 127 127 127 127', '127 127 127 127 127 127 127');
  AssertNarrows('longint 128', LongInt(128), 'OVF 128 128 128 128 128 128', '-128 128 128 128 128 128 128');
  AssertNarrows('longint -128', LongInt(-128), '-128 -128 -128 OVF OVF OVF -128',
    '-128 -128 -128 128 65408 4294967168 -128');
  AssertNarrows('longint -129', LongInt(-129), 'OVF -129 -129 OVF OVF OVF -129', '127 -129 -129 127 65407 4294967167 -129');
  AssertNarrows('longint 255', LongInt(255), 'OVF 255 255 255 255 255 255', '-1 255 255 255 255 255 255');
  AssertNarrows('longint 256', LongInt(256), 'OVF 256 256 OVF 256 256 256', '0 256 256 0 256 256 256');
  AssertNarrows('longint 32767', LongInt(32767), 'OVF 32767 32767 OVF 32767 32767 32767',
    '-1 32767 32767 255 32767 32767 32767');
  AssertNarrows('longint 32768', LongInt(32768), 'OVF OVF 32768 OVF 32768 32768 32768',
    '0 -32768 32768 0 32768 32768 32768');
  AssertNarrows('longint -32768', LongInt(-32768), 'OVF -32768 -32768 OVF OVF OVF -32768',
    '0 -32768 -32768 0 32768 4294934528 -32768');
  AssertNarrows('longint -32769', LongInt(-32769), 'OVF OVF -32769 OVF OVF OVF -32769',
    '-1 32767 -32769 255 32767 4294934527 -32769');
  AssertNarrows('int64 65535', Int64(65535), 'OVF OVF 65535 OVF 65535 65535 65535', '-1 -1 65535 255 65535 65535 65535');
  AssertNarrows('int64 65536', Int64(65536), 'OVF OVF 65536 OVF OVF 65536 65536', '0 0 65536 0 0 65536 65536');
  AssertNarrows('int64 2147483647', Int64(2147483647), 'OVF OVF 2147483647 OVF OVF 2147483647 2147483647',
    '-1 -1 2147483647 255 65535 2147483647 2147483647');
  AssertNarrows('int64 -2147483648', Int64(-2147483648), 'OVF OVF -2147483648 OVF OVF OVF -2147483648',
    '0 0 -2147483648 0 0 2147483648 -2147483648');
  AssertNarrows('int64 -2147483649', Int64(-2147483649), 'OVF OVF OVF OVF OVF OVF -2147483649',
    'OVF OVF OVF OVF OVF 2147483647 -2147483649');
  AssertNarrows('int64 4294967295', Int64(4294967295), 'OVF OVF OVF OVF OVF 4294967295 4294967295',
    'OVF OVF OVF OVF OVF 4294967295 4294967295');
  AssertNarrows('int64 2147483648', Int64(2147483648), 'OVF OVF OVF OVF OVF 2147483648 2147483648',
    'OVF OVF OVF OVF OVF 2147483648 2147483648');
  AssertNarrows('int64 4294967296', Int64(4294967296), 'OVF OVF OVF OVF OVF OVF 4294967296',
    'OVF OVF OVF OVF OVF 0 4294967296');
  AssertNarrows('dword 4294967295', LongWord(4294967295), 'OVF OVF OVF OVF OVF 4294967295 4294967295',
    'OVF OVF OVF OVF OVF 4294967295 4294967295');
  AssertNarrows('qword 300', QWord(300), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  AssertNarrows('qword 255', QWord(255), 'OVF 255 255 255 255 255 255', '-1 255 255 255 255 255 255');
  AssertNarrows('qword 4294967295', QWord(4294967295), 'OVF OVF OVF OVF OVF 4294967295 4294967295',
    'OVF OVF OVF OVF OVF 4294967295 4294967295');
  AssertNarrows('qword 4294967296', QWord(4294967296), 'OVF OVF OVF OVF OVF OVF 4294967296',
    'OVF OVF OVF OVF OVF 0 4294967296');
  AssertNarrows('qword 18446744073709551615', High(QWord), 'OVF OVF OVF OVF OVF OVF -1',
    'OVF OVF OVF OVF OVF 4294967295 -1');
  AssertNarrows('boolean True', True, '-1 -1 -1 255 65535 4294967295 -1', '-1 -1 -1 255 65535 4294967295 -1');
  AssertNarrows('boolean False', False, '0 0 0 0 0 0 0', '0 0 0 0 0 0 0');
end;


procedure TTestVariantNumbers.TestNarrowFloats;

begin
  AssertNarrows('double 300', Double(300), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  AssertNarrows('double 1e10', Double(1e10), 'OVF OVF OVF OVF OVF OVF 10000000000',
    'OVF OVF OVF OVF OVF 1410065408 10000000000');
  AssertNarrows('double 127.5', Double(127.5), 'OVF 128 128 128 128 128 128', '-128 128 128 128 128 128 128');
  AssertNarrows('double -128.5', Double(-128.5), '-128 -128 -128 OVF OVF OVF -128',
    '-128 -128 -128 128 65408 4294967168 -128');
  AssertNarrows('double 4294967295.4', Double(4294967295.4), 'OVF OVF OVF OVF OVF 4294967295 4294967295',
    'OVF OVF OVF OVF OVF 4294967295 4294967295');
  AssertNarrows('single 300', Single(300), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  AssertNarrows('date 300', VarFromDateTime(300), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  AssertNarrows('currency 300', Currency(300), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  AssertNarrows('currency 1e14', Currency(100000000000000), 'OVF OVF OVF OVF OVF OVF 100000000000000',
    'OVF OVF OVF OVF OVF 276447232 100000000000000');
end;


procedure TTestVariantNumbers.TestNarrowStrings;

begin
  AssertNarrows('ansistring 300', AnsiString('300'), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  AssertNarrows('ansistring -1', AnsiString('-1'), '-1 -1 -1 OVF OVF OVF -1', '-1 -1 -1 255 65535 4294967295 -1');
  AssertNarrows('ansistring 4294967296', AnsiString('4294967296'), 'OVF OVF OVF OVF OVF OVF 4294967296',
    'OVF OVF OVF OVF OVF 0 4294967296');
  AssertNarrows('ansistring 2147483647', AnsiString('2147483647'), 'OVF OVF 2147483647 OVF OVF 2147483647 2147483647',
    '-1 -1 2147483647 255 65535 2147483647 2147483647');
  AssertNarrows('ansistring 2147483648', AnsiString('2147483648'), 'OVF OVF OVF OVF OVF 2147483648 2147483648',
    'OVF OVF OVF OVF OVF 2147483648 2147483648');
  AssertNarrows('ansistring -2147483648', AnsiString('-2147483648'), 'OVF OVF -2147483648 OVF OVF OVF -2147483648',
    '0 0 -2147483648 0 0 2147483648 -2147483648');
  AssertNarrows('ansistring -2147483649', AnsiString('-2147483649'), 'OVF OVF OVF OVF OVF OVF -2147483649',
    'OVF OVF OVF OVF OVF 2147483647 -2147483649');
  AssertNarrows('ansistring $FF', AnsiString('$FF'), 'OVF 255 255 255 255 255 255', '-1 255 255 255 255 255 255');
  AssertNarrows('ansistring $7FFFFFFF', AnsiString('$7FFFFFFF'), 'OVF OVF 2147483647 OVF OVF 2147483647 2147483647',
    '-1 -1 2147483647 255 65535 2147483647 2147483647');
  AssertNarrows('ansistring $FFFFFFFF', AnsiString('$FFFFFFFF'), '-1 -1 -1 OVF OVF 4294967295 4294967295',
    '-1 -1 -1 255 65535 4294967295 4294967295');
  AssertNarrows('ansistring -$1', AnsiString('-$1'), '-1 -1 -1 OVF OVF OVF -1', '-1 -1 -1 255 65535 4294967295 -1');
  AssertNarrows('ansistring -0', AnsiString('-0'), '0 0 0 0 0 0 0', '0 0 0 0 0 0 0');
  AssertNarrows('ansistring -$7FFFFFFF', AnsiString('-$7FFFFFFF'), 'OVF OVF -2147483647 OVF OVF OVF -2147483647',
    '1 1 -2147483647 1 1 2147483649 -2147483647');
  AssertNarrows('ansistring  300', AnsiString(' 300'), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  AssertNarrows('ansistring &377', AnsiString('&377'), 'OVF 255 255 255 255 255 255', '-1 255 255 255 255 255 255');
  AssertNarrows('ansistring 0x100', AnsiString('0x100'), 'OVF 256 256 OVF 256 256 256', '0 256 256 0 256 256 256');
  AssertNarrows('ansistring $100', AnsiString('$100'), 'OVF 256 256 OVF 256 256 256', '0 256 256 0 256 256 256');
  AssertNarrows('ansistring $80000000', AnsiString('$80000000'), 'OVF OVF -2147483648 OVF OVF 2147483648 2147483648',
    '0 0 -2147483648 0 0 2147483648 2147483648');
  AssertNarrows('ansistring $100000000', AnsiString('$100000000'), 'OVF OVF OVF OVF OVF OVF 4294967296',
    'OVF OVF OVF OVF OVF 0 4294967296');
  AssertNarrows('ansistring $1FFFFFFFF', AnsiString('$1FFFFFFFF'), 'OVF OVF OVF OVF OVF OVF 8589934591',
    'OVF OVF OVF OVF OVF 4294967295 8589934591');
  AssertNarrows('ansistring $FFFFFFFFFFFFFFFF', AnsiString('$FFFFFFFFFFFFFFFF'), 'OVF OVF OVF OVF OVF OVF -1',
    'OVF OVF OVF OVF OVF 4294967295 -1');
  AssertNarrows('ansistring -$80000000', AnsiString('-$80000000'), 'OVF OVF -2147483648 OVF OVF OVF -2147483648',
    '0 0 -2147483648 0 0 2147483648 -2147483648');
  AssertNarrows('ansistring -$80', AnsiString('-$80'), '-128 -128 -128 OVF OVF OVF -128',
    '-128 -128 -128 128 65408 4294967168 -128');
  AssertNarrows('ansistring -$FFFFFFFF', AnsiString('-$FFFFFFFF'), 'OVF OVF OVF OVF OVF OVF -4294967295',
    'OVF OVF OVF OVF OVF 1 -4294967295');
  AssertNarrows('ansistring $10000000000000000', AnsiString('$10000000000000000'), cAllRefused, cAllRefused);
  AssertNarrows('ansistring %11111111', AnsiString('%11111111'), 'OVF 255 255 255 255 255 255',
    '-1 255 255 255 255 255 255');
  AssertNarrows('ansistring 300 with a trailing blank', AnsiString('300 '), cAllRefused, cAllRefused);
  AssertNarrows('ansistring abc', AnsiString('abc'), cAllRefused, cAllRefused);
  AssertNarrows('widestring 300', WideString('300'), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  AssertNarrows('unicodestring 300', UnicodeString('300'), 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
end;


procedure TTestVariantNumbers.TestNarrowReferences;

const
  cCast300 = 'OVF 300 300 OVF 300 300 300';
  cAssign300 = '44 300 300 44 300 300 300';
  cCastTrue = '-1 -1 -1 255 65535 4294967295 -1';
  cCastMax = 'OVF OVF OVF OVF OVF OVF -1';
  cAssignMax = 'OVF OVF OVF OVF OVF 4294967295 -1';
  cCastHex = '-1 -1 -1 OVF OVF 4294967295 4294967295';
  cAssignHex = '-1 -1 -1 255 65535 4294967295 4294967295';
  cHigh = 'OVF OVF OVF OVF OVF 2147483648 2147483648';

var
  lRef: TVarData;
  lInner: Variant;
  lInt64: Int64;
  lQWord: QWord;
  lInt: LongInt;
  lBool: WordBool;
  lAnsi: AnsiString;
  lWide: WideString;
  lUnicode: UnicodeString;

begin
  lInt64 := 300;
  MakeRef(lRef, varInt64, @lInt64);
  AssertNarrows('int64 300 by reference', Variant(lRef), cCast300, cAssign300);
  lInt := 65536;
  MakeRef(lRef, varInteger, @lInt);
  AssertNarrows('longint 65536 by reference', Variant(lRef), 'OVF OVF 65536 OVF OVF 65536 65536', '0 0 65536 0 0 65536 65536');
  lInt := -1;
  AssertNarrows('longint -1 by reference', Variant(lRef), '-1 -1 -1 OVF OVF OVF -1', cCastTrue);
  lBool := True;
  MakeRef(lRef, varBoolean, @lBool);
  AssertNarrows('boolean True by reference', Variant(lRef), cCastTrue, cCastTrue);
  MakeRef(lRef, varVariant, @lInner);
  lInner := True;
  AssertNarrows('variant(boolean True) by reference', Variant(lRef), cCastTrue, cCastTrue);
  lInner := Int64(300);
  AssertNarrows('variant(int64 300) by reference', Variant(lRef), cCast300, cAssign300);
  lInner := High(QWord);
  AssertNarrows('variant(High(QWord)) by reference', Variant(lRef), cCastMax, cAssignMax);
  lInner := QWord(300);
  AssertNarrows('variant(qword 300) by reference', Variant(lRef), cCast300, cAssign300);
  lInner := '$FFFFFFFF';
  AssertNarrows('variant(string $FFFFFFFF) by reference', Variant(lRef), cCastHex, cAssignHex);
  lInner := '2147483648';
  AssertNarrows('variant(string 2147483648) by reference', Variant(lRef), cHigh, cHigh);
  lQWord := High(QWord);
  MakeRef(lRef, varQWord, @lQWord);
  AssertNarrows('High(QWord) by reference', Variant(lRef), cCastMax, cAssignMax);
  lQWord := 300;
  AssertNarrows('qword 300 by reference', Variant(lRef), cCast300, cAssign300);
  lWide := '$FFFFFFFF';
  MakeRef(lRef, varOleStr, @lWide);
  AssertNarrows('widestring $FFFFFFFF by reference', Variant(lRef), cCastHex, cAssignHex);
  lWide := '2147483648';
  AssertNarrows('widestring 2147483648 by reference', Variant(lRef), cHigh, cHigh);
  lAnsi := '300';
  MakeRef(lRef, varString, @lAnsi);
  AssertNarrows('ansistring 300 by reference', Variant(lRef), cCast300, cAssign300);
  lUnicode := '-1';
  MakeRef(lRef, varUString, @lUnicode);
  AssertNarrows('unicodestring -1 by reference', Variant(lRef), '-1 -1 -1 OVF OVF OVF -1', cCastTrue);
  MakeRef(lRef, varVariant, nil);
  AssertEquals('VarAsType of a nil reference', 'EVariantError', ViaCast(Variant(lRef), varByte));
  AssertEquals('Assignment of a nil reference', 'EVariantError', ViaAssign(Variant(lRef), varByte));
end;


procedure TTestVariantNumbers.TestNarrowDispatch;

const
  cCastMax = 'OVF OVF OVF OVF OVF OVF -1';
  cAssignMax = 'OVF OVF OVF OVF OVF 4294967295 -1';

var
  lDispatch: IDispatch;
  lVar: Variant;
  lRef: TVarData;

begin
  lDispatch := TValueDispatch.Create(True);
  lVar := lDispatch;
  AssertNarrows('dispatch(True)', lVar, '-1 -1 -1 255 65535 4294967295 -1', '-1 -1 -1 255 65535 4294967295 -1');
  lDispatch := TValueDispatch.Create(High(QWord));
  lVar := lDispatch;
  AssertNarrows('dispatch(High(QWord))', lVar, cCastMax, cAssignMax);
  MakeRef(lRef, varDispatch, @TVarData(lVar).vDispatch);
  AssertNarrows('dispatch(High(QWord)) by reference', Variant(lRef), cCastMax, cAssignMax);
  MakeRef(lRef, varVariant, @lVar);
  AssertNarrows('variant(dispatch(High(QWord))) by reference', Variant(lRef), cCastMax, cAssignMax);
  lDispatch := TValueDispatch.Create(LongInt(300));
  lVar := lDispatch;
  AssertNarrows('dispatch(longint 300)', lVar, 'OVF 300 300 OVF 300 300 300', '44 300 300 44 300 300 300');
  lDispatch := TValueDispatch.Create(lVar);
  lVar := lDispatch;
  AssertEquals('VarAsType of dispatch(dispatch)', 'EVariantError', ViaCast(lVar, varByte));
  AssertEquals('Assignment of dispatch(dispatch)', 'EVariantError', ViaAssign(lVar, varByte));
end;


procedure TTestVariantNumbers.TestNarrowOle;

begin
  AssertEquals('longint -1 to byte', '255', ViaOle(LongInt(-1), varByte));
  AssertEquals('longint -1 to dword', '4294967295', ViaOle(LongInt(-1), varLongWord));
  AssertEquals('longint 300 to byte', '44', ViaOle(LongInt(300), varByte));
  AssertEquals('longint 300 to dword', '300', ViaOle(LongInt(300), varLongWord));
  AssertEquals('int64 4294967296 to byte', 'OVF', ViaOle(Int64(4294967296), varByte));
  AssertEquals('int64 4294967296 to dword', '0', ViaOle(Int64(4294967296), varLongWord));
end;


procedure TTestVariantNumbers.TestNarrowOtherWays;

begin
  AssertEquals('VarCast of 4294967296 to word', 'OVF', ViaVarCast(Int64(4294967296), varWord));
  AssertEquals('VarCast of 300 to word', '300', ViaVarCast(LongInt(300), varWord));
  AssertEquals('4294967296 to TError', 'OVF', ViaError(Int64(4294967296)));
  AssertEquals('-5 to TError', '-5', ViaError(LongInt(-5)));
{$IFDEF CPU64}
  AssertEquals('4294967296 to NativeInt', '4294967296', ViaNativeInt(Int64(4294967296)));
  AssertEquals('4294967296 to NativeUInt', '4294967296', ViaNativeUInt(Int64(4294967296)));
  AssertEquals('-5 to NativeUInt', '18446744073709551611', ViaNativeUInt(LongInt(-5)));
{$ENDIF}
{$IFDEF CPU32}
  AssertEquals('4294967296 to NativeInt', 'OVF', ViaNativeInt(Int64(4294967296)));
  AssertEquals('4294967296 to NativeUInt', '0', ViaNativeUInt(Int64(4294967296)));
  AssertEquals('-5 to NativeUInt', '4294967291', ViaNativeUInt(LongInt(-5)));
{$ENDIF}
end;


procedure TTestVariantNumbers.TestOverflowMessages;

var
  lInt64: Int64;
  lRef: TVarData;

begin
  AssertEquals('VarAsType', 'Overflow while converting variant of type (Int64) into type (Byte)',
    CastMessage(Int64(4294967296), varByte));
  AssertEquals('Assignment', 'Overflow while converting variant of type (Int64) into type (Integer)',
    AssignMessage(Int64(4294967296)));
  lInt64 := 300;
  MakeRef(lRef, varInt64, @lInt64);
  AssertEquals('VarAsType of a reference', 'Overflow while converting variant of type (Ref to Int64) into type (ShortInt)',
    CastMessage(Variant(lRef), varShortInt));
end;


procedure TTestVariantNumbers.TestSetMasks;

var
  lBits: TBits;
  lMask: LongWord;
  lExpected: string;

begin
  lBits := [b0, b31];
  lMask := LongWord(lBits);
  lExpected := IntToStr(Int64(lMask));
  AssertEquals('longword', lExpected, ViaSetMask(lMask));
  AssertEquals('longint', lExpected, ViaSetMask(LongInt(lMask)));
  AssertEquals('int64', lExpected, ViaSetMask(Int64(lMask)));
  AssertEquals('int64 beyond 32 bits', lExpected, ViaSetMask(Int64(lMask) + Int64($100000000)));
  AssertEquals('qword', lExpected, ViaSetMask(QWord(lMask)));
  AssertEquals('double', lExpected, ViaSetMask(Double(lMask)));
end;


procedure TTestVariantNumbers.AssertInt64(const aText, aInt64, aQWord: string);

begin
  AssertEquals(aText + ' in a variant to int64', aInt64, ViaAssign(aText, varInt64));
  AssertEquals(aText + ' in an olevariant to int64', aInt64, ViaOle(aText, varInt64));
  AssertEquals(aText + ' in a variant to qword', aQWord, ViaAssign(aText, varQWord));
  AssertEquals(aText + ' in an olevariant to qword', aQWord, ViaOle(aText, varQWord));
end;


procedure TTestVariantNumbers.TestStringToInt64;

begin
  AssertInt64('-9223372036854775809', 'EVariantError', 'EVariantError');
  AssertInt64('-9223372036854775808', '-9223372036854775808', 'EVariantError');
  AssertInt64('-9000000000', '-9000000000', 'EVariantError');
  AssertInt64('-1', '-1', 'EVariantError');
  AssertInt64('0', '0', '0');
  AssertInt64('9223372036854775807', '9223372036854775807', '9223372036854775807');
  AssertInt64('9223372036854775808', 'EVariantError', '9223372036854775808');
  AssertInt64('18446744073709551615', 'EVariantError', '18446744073709551615');
  AssertInt64('18446744073709551616', 'EVariantError', 'EVariantError');
end;


procedure TTestVariantNumbers.TestAskedTypes;

var
  lType: TRecordingVariantType;
  lVar: TVarData;

  procedure CheckAsked(const aName: string; aAsked: TVarType; const aActual: string);

  begin
    AssertEquals(aName + ': value', '7', aActual);
    AssertEquals(aName + ': type asked for', aAsked, lType.Asked);
    lType.Asked := varEmpty;
  end;

begin
  lType := TRecordingVariantType.Create;
  try
    lType.Answer := 7;
    FillChar(lVar, SizeOf(lVar), 0);
    lVar.vType := lType.VarType;
    lVar.vInt64 := 7;
    CheckAsked('Variant to longint', varInteger, ViaAssign(Variant(lVar), varInteger));
    CheckAsked('Variant to dword', varInt64, ViaAssign(Variant(lVar), varLongWord));
    CheckAsked('Variant to int64', varInt64, ViaAssign(Variant(lVar), varInt64));
    CheckAsked('Variant to qword', varQWord, ViaAssign(Variant(lVar), varQWord));
    CheckAsked('OleVariant to dword', varInt64, ViaOle(OleVariant(lVar), varLongWord));
    CheckAsked('OleVariant to int64', varInt64, ViaOle(OleVariant(lVar), varInt64));
    CheckAsked('OleVariant to qword', varQWord, ViaOle(OleVariant(lVar), varQWord));
    CheckAsked('Variant to a set', varInteger, ViaSetMask(Variant(lVar)));
    lType.AnswerInt64 := True;
    lType.Answer := 4294967296;
    AssertEquals('Answer that does not fit', 'OVF', ViaAssign(Variant(lVar), varInteger));
  finally
    lType.Free;
  end;
end;


procedure TTestVariantNumbers.CheckIntegerRef(aValue: LongInt);

var
  lRef: TVarData;
  lVar: Variant absolute lRef;
  lResult: Variant;
  lName, lText: string;

begin
  lName := 'longint ' + IntToStr(aValue) + ' by reference';
  lText := IntToStr(aValue);
  MakeRef(lRef, varInteger, @aValue);
  AssertEquals(lName + ' to longint', lText, ViaAssign(lVar, varInteger));
  AssertEquals(lName + ' to int64', lText, ViaAssign(lVar, varInt64));
  AssertEquals(lName + ' to qword', IntToStr(QWord(Int64(aValue))), ViaAssign(lVar, varQWord));
  AssertEquals(lName + ' with VarToStr', lText, VarToStr(lVar));
  AssertEquals(lName + ' with VarToWideStr', UnicodeString(lText), UnicodeString(VarToWideStr(lVar)));
  AssertEquals(lName + ' with VarToUnicodeStr', UnicodeString(lText), VarToUnicodeStr(lVar));
  AssertOutcome(lName + ' as UnicodeString', lText, varUString, VarAsType(lVar, varUString));
  AssertEquals(lName + ' as Boolean', aValue <> 0, Boolean(VarAsType(lVar, varBoolean)));
  AssertOutcome(lName + ' as Int64', lText, varInt64, VarAsType(lVar, varInt64));
  if aValue >= 0 then
    AssertOutcome(lName + ' as LongWord', lText, varLongWord, VarAsType(lVar, varLongWord));
  AssertOutcome(lName + ' as Double', lText, varDouble, VarAsType(lVar, varDouble));
  AssertOutcome(lName + ' as Currency', lText, varCurrency, VarAsType(lVar, varCurrency));
  AssertEquals(lName + ' with VarToBcd', lText, BcdToStr(VarToBcd(lVar)));
  if Abs(Int64(aValue)) < 16777216 then
    begin
    AssertOutcome(lName + ' as Single', lText, varSingle, VarAsType(lVar, varSingle));
    lResult := VarAsType(lVar, varDate);
    AssertEquals(lName + ' as Date: type', varDate, VarType(lResult));
    AssertTrue(lName + ' as Date: value', TVarData(lResult).vDate = aValue);
    end;
  AssertOutcome(lName + ' negated', IntToStr(-aValue), varInteger, -lVar);
  AssertOutcome(lName + ' with not', IntToStr(not aValue), varInteger, not lVar);
end;


procedure TTestVariantNumbers.TestIntegerReference;

var
  lInt: LongInt;
  lRef: TVarData;
  lVar: Variant absolute lRef;

begin
  CheckIntegerRef(65536);
  CheckIntegerRef(-70000);
  CheckIntegerRef(2147483647);
  CheckIntegerRef(1);
  lInt := 1;
  MakeRef(lRef, varInteger, @lInt);
  AssertEquals('tw14536: SmallInt', 1, SmallInt(lVar));
  AssertEquals('tw14536: ShortInt', 1, ShortInt(lVar));
  AssertEquals('tw14536: Cardinal', 1, Int64(Cardinal(lVar)));
  AssertEquals('tw14536: Byte', 1, Byte(lVar));
  AssertEquals('tw14536: Single', 1, Single(lVar), 0);
  AssertEquals('tw14536: Double', 1, Double(lVar), 0);
  AssertEquals('tw14536: TDateTime', 1, TDateTime(lVar), 0);
  AssertTrue('tw14536: Currency', Currency(lVar) = 1);
  AssertEquals('tw14536: Boolean', True, Boolean(lVar));
  AssertEquals('tw14536: string', '1', string(lVar));
  AssertEquals('tw14536: WideString', UnicodeString('1'), UnicodeString(WideString(lVar)));
  AssertEquals('tw14536: ShortString', '1', string(ShortString(lVar)));
end;


procedure TTestVariantNumbers.TestDumpIntegerReference;

var
  lInt: LongInt;
  lRef: TVarData;
  lFile: Text;
  lFileName, lLine, lShown: string;

begin
  lInt := 65536;
  MakeRef(lRef, varInteger, @lInt);
  lFileName := GetTempFileName;
  AssignFile(lFile, lFileName);
  Rewrite(lFile);
  try
    DumpVariant(lFile, 'v', lRef);
    CloseFile(lFile);
    lShown := '';
    Reset(lFile);
    while not Eof(lFile) do
      begin
      ReadLn(lFile, lLine);
      if Pos('Value is: [', lLine) = 1 then
        lShown := lLine;
      end;
    CloseFile(lFile);
  finally
    DeleteFile(lFileName);
  end;
  AssertEquals('Value in the dump', 'Value is: [65536]', lShown);
end;


procedure TTestVariantNumbers.CheckNot(aValue: Int64; aType: TVarType);

var
  lText, lExpected: string;

begin
  lText := IntToStr(aValue);
  lExpected := IntToStr(not aValue);
  AssertOutcome('not ansistring ' + lText, lExpected, aType, not Variant(lText));
  AssertOutcome('not widestring ' + lText, lExpected, aType, not Variant(WideString(lText)));
  AssertOutcome('not double ' + lText, lExpected, aType, not Variant(Double(aValue)));
end;


procedure TTestVariantNumbers.TestNot;

begin
  CheckNot(65536, varInteger);
  CheckNot(-70000, varInteger);
  CheckNot(2147483647, varInteger);
  CheckNot(-2147483648, varInteger);
  CheckNot(1, varInteger);
  CheckNot(2147483648, varInt64);
  CheckNot(-2147483649, varInt64);
end;


procedure TTestVariantNumbers.CheckOle(const aName, aText: string; aType: TVarType; const aValue: Variant);

var
  lOle: OleVariant;

begin
  lOle := aValue;
  AssertEquals(aName + ' ' + aText + ': type', aType, TVarData(lOle).vType);
  AssertEquals(aName + ' ' + aText + ': value', aText, VarToStr(Variant(TVarData(lOle))));
end;


procedure TTestVariantNumbers.TestInt64ToOle;

begin
  CheckOle('int64', '65536', varInteger, Int64(65536));
  CheckOle('int64', '-70000', varInteger, Int64(-70000));
  CheckOle('int64', '2147483647', varInteger, Int64(2147483647));
  CheckOle('int64', '-2147483648', varInteger, Int64(-2147483648));
  CheckOle('int64', '2147483648', varInt64, Int64(2147483648));
  CheckOle('int64', '-2147483649', varInt64, Int64(-2147483649));
  CheckOle('qword', '65536', varInteger, QWord(65536));
  CheckOle('qword', '2147483647', varInteger, QWord(2147483647));
  CheckOle('qword', '2147483648', varInt64, QWord(2147483648));
  AssertOutcome('longint 65536 as LongWord', '65536', varLongWord, VarAsType(LongInt(65536), varLongWord));
end;


procedure TTestVariantNumbers.TestChangeType;

var
  lSource, lDest: TVarData;
  lResult: HRESULT;

begin
  VariantInit(lSource);
  lSource.vType := varInteger;
  lSource.vInteger := 7;
  VariantInit(lDest);
  DirtyStack;
  lResult := VariantChangeTypeEx(lDest, lSource, 0, 0, varInteger);
  AssertEquals('Result', VAR_OK, lResult);
  AssertEquals('Type', varInteger, lDest.vType);
  AssertEquals('Value', 7, lDest.vInteger);
  DirtyStack;
  lResult := VariantChangeTypeEx(lDest, lDest, 0, 0, varInt64);
  AssertEquals('Result of a change in place', VAR_OK, lResult);
  AssertEquals('Type after a change in place', varInt64, lDest.vType);
  AssertEquals('Value after a change in place', 7, lDest.vInt64);
  VariantClear(lDest);
end;


{ TTestVariantStrings }

procedure TTestVariantStrings.CheckDest(const aName: string; const aDest, aSource: Variant; const aExpected: UnicodeString);

var
  lDest: Variant;

begin
  lDest := aDest;
  VarCast(lDest, aSource, varUString);
  AssertEquals(aName + ': type', varUString, VarType(lDest));
  AssertEquals(aName + ': value', aExpected, UnicodeString(lDest));
end;


procedure TTestVariantStrings.CheckSelf(const aName: string; const aValue: Variant; const aExpected: UnicodeString);

var
  lDest: Variant;

begin
  lDest := aValue;
  VarCast(lDest, lDest, varUString);
  AssertEquals(aName + ': type', varUString, VarType(lDest));
  AssertEquals(aName + ': value', aExpected, UnicodeString(lDest));
end;


procedure TTestVariantStrings.TestCastOverNumber;

begin
  CheckDest('0', 0, 5, '5');
  CheckDest('ShortInt', ShortInt(7), 5, '5');
  CheckDest('Byte', Byte(7), 5, '5');
  CheckDest('SmallInt', SmallInt(7), 5, '5');
  CheckDest('Word', Word(7), 5, '5');
  CheckDest('LongInt', LongInt($12345678), 5, '5');
  CheckDest('LongWord', LongWord($87654321), 5, '5');
  CheckDest('Int64', Int64($123456789ABC), 5, '5');
  CheckDest('QWord', QWord($123456789ABC), 5, '5');
  CheckDest('Boolean', True, 5, '5');
  CheckDest('Double', Double(1.1), 5, '5');
  CheckDest('7 from an AnsiString', 7, 'abc', 'abc');
  CheckDest('7 from a WideString', 7, WideString('abc'), 'abc');
  CheckDest('7 from a UnicodeString', 7, MakeUString('abc'), 'abc');
end;


procedure TTestVariantStrings.TestCastOverString;

begin
  CheckDest('AnsiString', 'old', 5, '5');
  CheckDest('WideString', WideString('old'), 5, '5');
  CheckDest('UnicodeString', MakeUString('old'), 5, '5');
  CheckDest('UnicodeString from a UnicodeString', MakeUString('old'), MakeUString('abc'), 'abc');
end;


procedure TTestVariantStrings.TestCastOverItself;

begin
  CheckSelf('Integer', 5, '5');
  CheckSelf('Boolean', True, 'True');
  CheckSelf('AnsiString', 'abc', 'abc');
  CheckSelf('WideString', WideString('abc'), 'abc');
  CheckSelf('UnicodeString', MakeUString('abc'), 'abc');
end;


procedure TTestVariantStrings.CheckRefusedCast(const aName: string; const aDest: Variant);

var
  lDest: Variant;
  lBad: TVarData;
  lRaised: Boolean;

begin
  FillChar(lBad, SizeOf(lBad), 0);
  lBad.vType := varError;
  lDest := aDest;
  lRaised := False;
  try
    VarCast(lDest, Variant(lBad), varUString);
  except
    on E: EVariantError do
      lRaised := True;
  end;
  AssertTrue(aName + ': exception', lRaised);
  AssertEquals(aName + ': type of the destination', VarType(aDest), VarType(lDest));
  AssertTrue(aName + ': value of the destination', lDest = aDest);
end;


procedure TTestVariantStrings.TestRefusedCast;

begin
  CheckRefusedCast('String', 'old');
  CheckRefusedCast('Number', 7);
end;


procedure TTestVariantStrings.TestReleaseString;

var
  lDest: Variant;
  lAnsi: AnsiString;
  lUnicode: UnicodeString;
  lCount: SizeInt;

begin
  lAnsi := StringOfChar('x', 1000);
  lCount := StringRefCount(lAnsi);
  lDest := lAnsi;
  VarCast(lDest, 5, varUString);
  AssertEquals('References to the AnsiString', lCount, StringRefCount(lAnsi));
  lDest := Unassigned;
  lUnicode := UnicodeString(StringOfChar('y', 1000));
  lCount := StringRefCount(lUnicode);
  SetUString(lDest, lUnicode);
  AssertEquals('References with the UnicodeString in the variant', lCount + 1, StringRefCount(lUnicode));
  VarCast(lDest, 5, varUString);
  AssertEquals('References to the UnicodeString', lCount, StringRefCount(lUnicode));
end;


procedure TTestVariantStrings.CheckChangeType(const aSource: TVarData; const aExpected: UnicodeString);

var
  lDest: TVarData;
  lResult: HRESULT;

begin
  VariantInit(lDest);
  lResult := VariantChangeTypeEx(lDest, aSource, 0, 0, varUString);
{$IF DEFINED(WIN32) OR DEFINED(WIN64)}
  AssertEquals('Result for ' + string(aExpected), VAR_BADVARTYPE, lResult);
{$ELSE}
  AssertEquals('Result for ' + string(aExpected), VAR_OK, lResult);
  AssertEquals('Type for ' + string(aExpected), varUString, lDest.vType);
  AssertEquals('Value', aExpected, UnicodeString(lDest.vUString));
{$ENDIF}
  VariantClear(lDest);
end;


procedure TTestVariantStrings.TestChangeType;

var
  lSource: TVarData;

begin
  VariantInit(lSource);
  lSource.vType := varInteger;
  lSource.vInteger := 0;
  CheckChangeType(lSource, '0');
  lSource.vInteger := 7;
  CheckChangeType(lSource, '7');
  lSource.vType := varInt64;
  lSource.vInt64 := 81985529216486895;
  CheckChangeType(lSource, '81985529216486895');
end;


procedure TTestVariantStrings.TestRawByteString;

var
  lValue: Variant;
  lRaw: RawByteString;
  lAnsi: AnsiString;
  lText: UnicodeString;
  lRaised: Boolean;

begin
  DefaultSystemCodePage := CP_UTF8;
  lText := 'a'#$00E9#$20AC;
  lValue := lText;
  lRaw := lValue;
  AssertEquals('Code page', DefaultSystemCodePage, StringCodePage(lRaw));
  AssertEquals('Text', lText, UnicodeString(lRaw));
  lRaw := PassRaw(lValue);
  AssertEquals('Text of a parameter', lText, UnicodeString(lRaw));
  lRaw := AnsiToUtf8(lValue);
  AssertEquals('Code page from AnsiToUtf8', CP_UTF8, StringCodePage(lRaw));
  AssertEquals('Text from AnsiToUtf8', lText, UnicodeString(lRaw));
  lAnsi := 'xy';
  Insert(lValue, lAnsi, 2);
  AssertEquals('Text after Insert', 'x' + lText + 'y', UnicodeString(lAnsi));
  lValue := 42;
  lRaw := lValue;
  AssertEquals('Text of an integer', '42', string(lRaw));
  lValue := Null;
  lRaised := False;
  try
    lRaw := lValue;
  except
    on E: EVariantError do
      lRaised := True;
  end;
  AssertTrue('Exception for Null', lRaised);
end;


procedure TTestVariantStrings.TestCurrencyAndDate;

var
  lVar: Variant;
  lCurrency: Currency;
  lDate, lBack: TDateTime;

begin
  DefaultFormatSettings.DecimalSeparator := '.';
  DefaultFormatSettings.ThousandSeparator := ',';
  lVar := '1.0';
  lCurrency := lVar;
  AssertTrue('tw4093: currency', lCurrency = 1);
  lDate := EncodeDate(2005, 6, 16) + EncodeTime(10, 20, 30, 0);
  lVar := DateTimeToStr(lDate);
  lBack := lVar;
  AssertEquals('tw4093: date and time', DateTimeToStr(lDate), DateTimeToStr(lBack));
end;


procedure TTestVariantStrings.TestReference;

var
  lText: WideString;
  lRef: TVarData;

begin
  lText := 'abc';
  MakeRef(lRef, varOleStr, @lText);
  AssertEquals('WideString by reference', 'abc', VarToStr(Variant(lRef)));
end;


procedure TTestVariantStrings.TestDispatch;

var
  lDispatch: IDispatch;
  lVar: Variant;
  lRef: TVarData;
  lAnsi: AnsiString;
  lWide: WideString;
  lUnicode: UnicodeString;

begin
  lDispatch := TValueDispatch.Create('hello');
  lVar := lDispatch;
  AssertEquals('tw24622: type', varDispatch, VarType(lVar));
  lAnsi := lVar;
  AssertEquals('tw24622: AnsiString', 'hello', lAnsi);
  lWide := lVar;
  AssertEquals('tw24622: WideString', UnicodeString('hello'), UnicodeString(lWide));
  lUnicode := lVar;
  AssertEquals('tw24622: UnicodeString', UnicodeString('hello'), lUnicode);
  AssertEquals('tw24622: VarToStr', 'hello', VarToStr(lVar));
  AssertEquals('tw24622: VarAsType to varString', 'hello', string(VarAsType(lVar, varString)));
  AssertEquals('tw24622: VarAsType to varOleStr', varOleStr, VarType(VarAsType(lVar, varOleStr)));
  lDispatch := TValueDispatch.Create(42);
  lVar := lDispatch;
  AssertEquals('tw24622: Integer', 42, Integer(lVar));
  AssertEquals('tw24622: Int64', Int64(42), Int64(lVar));
  AssertEquals('tw24622: Double', 42, Double(lVar), 0);
  AssertEquals('tw24622: VarAsType to varInteger', 42, Integer(VarAsType(lVar, varInteger)));
  AssertEquals('tw24622: string of an integer', '42', string(lVar));
  MakeRef(lRef, varDispatch, @TVarData(lVar).vDispatch);
  AssertEquals('tw24622: Integer by reference', 42, Integer(Variant(lRef)));
end;


procedure TTestVariantStrings.TestDispatchWithoutValue;

var
  lDispatch: IDispatch;
  lVar: Variant;
  lAnsi: AnsiString;
  lRaised: Boolean;

begin
  lDispatch := TValueDispatch.Create;
  lVar := lDispatch;
  lRaised := False;
  try
    lAnsi := lVar;
  except
    on E: EVariantError do
      lRaised := True;
  end;
  AssertTrue('tw24622: exception', lRaised);
  AssertEquals('tw24622: no text', '', lAnsi);
end;


{ TTestVariantNulls }

procedure TTestVariantNulls.SetUp;

begin
  inherited SetUp;
  FNull := Null;
  MakeRef(FRef, varVariant, @FNull);
  NullStrictConvert := False;
  NullAsStringValue := '';
end;


procedure TTestVariantNulls.TestNullPtr;

var
  lVar: Variant;

begin
  lVar := nullptr;
  AssertTrue('tvariants: nullptr is Null', VarIsNull(lVar));
end;


procedure TTestVariantNulls.TestInterfaces;

var
  lVar: Variant;
  lObject: TInterfacedObject;
  lIntf: IInterface;

begin
  lObject := TInterfacedObject.Create;
  lIntf := lObject;
  lVar := lIntf;
  AssertEquals('tw3470: type', varUnknown, VarType(lVar));
  AssertEquals('tw3470: references', 2, lObject.RefCount);
  lIntf := nil;
  lVar := lIntf;
  AssertEquals('tw3494: type for nil', varUnknown, VarType(lVar));
  lIntf := lVar;
  AssertNullIntf('tw3494: nil', lIntf);
end;


procedure TTestVariantNulls.TestCastToEmpty;

begin
  AssertTrue('testv10: string to varEmpty', VarIsEmpty(VarAsType('', varEmpty)));
end;


procedure TTestVariantNulls.TestAssignNull;

var
  lInt: Integer;
  lMessage: string;

begin
  NullStrictConvert := True;
  lMessage := '';
  lInt := 5;
  try
    lInt := FNull;
  except
    on E: EVariantError do
      lMessage := E.Message;
  end;
  AssertTrue('tw4704: message of the EVariantError', lMessage <> '');
  AssertEquals('tw4704: value', 5, lInt);
end;


procedure TTestVariantNulls.CheckCasts(const aName: string; const aSource: Variant);

var
  lOut: Variant;
  lType: TVarType;

begin
  for lType in cNumberTypes do
    begin
    lOut := 5;
    VarCast(lOut, aSource, lType);
    AssertEquals(aName + ' with VarCast: type', lType, VarType(lOut));
    AssertTrue(aName + ' with VarCast to ' + VarTypeAsText(lType), lOut = 0);
    lOut := StringOfChar('x', 100);
    lOut := VarAsType(aSource, lType);
    AssertEquals(aName + ' with VarAsType: type', lType, VarType(lOut));
    end;
  for lType in cTextTypes do
    begin
    lOut := StringOfChar('x', 100);
    VarCast(lOut, aSource, lType);
    AssertEquals(aName + ' with VarCast to a text: type', lType, VarType(lOut));
    AssertEquals(aName + ' with VarCast to ' + VarTypeAsText(lType), NullAsStringValue, VarToStr(lOut));
    end;
end;


procedure TTestVariantNulls.TestCasts;

begin
  CheckCasts('Null', FNull);
  CheckCasts('Null by reference', Variant(FRef));
end;


procedure TTestVariantNulls.TestCastsWithText;

begin
  NullAsStringValue := 'NUL';
  CheckCasts('Null', FNull);
  CheckCasts('Null by reference', Variant(FRef));
end;


procedure TTestVariantNulls.TestCastToNullAndEmpty;

var
  lOut: Variant;

begin
  lOut := 5;
  VarCast(lOut, FNull, varNull);
  AssertTrue('To Null', VarIsNull(lOut));
  lOut := 5;
  VarCast(lOut, FNull, varEmpty);
  AssertTrue('To Empty', VarIsEmpty(lOut));
  lOut := 5;
  VarCast(lOut, Variant(FRef), varNull);
  AssertTrue('By reference to Null', VarIsNull(lOut));
  lOut := 5;
  VarCast(lOut, FNull, varUString);
  AssertEquals('Type of a UnicodeString over an integer', varUString, VarType(lOut));
  AssertEquals('Value of a UnicodeString over an integer', '', VarToStr(lOut));
end;


procedure TTestVariantNulls.TestCastItself;

var
  lOut: Variant;

begin
  NullAsStringValue := 'NUL';
  lOut := Null;
  VarCast(lOut, lOut, varString);
  AssertEquals('Type of the string', varString, VarType(lOut));
  AssertEquals('Value of the string', 'NUL', string(lOut));
  NullAsStringValue := '';
  lOut := Null;
  VarCast(lOut, lOut, varInteger);
  AssertEquals('Type of the integer', varInteger, VarType(lOut));
  AssertEquals('Value of the integer', 0, Integer(lOut));
end;


procedure TTestVariantNulls.TestToString;

var
  lData: TVarData;
  lRef: Variant absolute lData;
  lText: Variant;

begin
  lData := FRef;
  NullAsStringValue := 'NUL';
  AssertEquals('VarToStr', 'NUL', VarToStr(FNull));
  AssertEquals('VarToStr of Empty', '', VarToStr(Unassigned));
  AssertEquals('VarToStrDef', 'd', VarToStrDef(FNull, 'd'));
  AssertTrue('VarToWideStr', VarToWideStr(FNull) = 'NUL');
  AssertTrue('VarToUnicodeStr', VarToUnicodeStr(FNull) = 'NUL');
  AssertTrue('VarToWideStrDef', VarToWideStrDef(FNull, 'd') = 'd');
  AssertTrue('VarToUnicodeStrDef', VarToUnicodeStrDef(FNull, 'd') = 'd');
  AssertEquals('VarToStr by reference', 'NUL', VarToStr(lRef));
  AssertEquals('VarToStrDef by reference', 'd', VarToStrDef(lRef, 'd'));
  AssertTrue('VarToWideStr by reference', VarToWideStr(lRef) = 'NUL');
  AssertTrue('VarToUnicodeStr by reference', VarToUnicodeStr(lRef) = 'NUL');
  AssertTrue('VarToWideStrDef by reference', VarToWideStrDef(lRef, 'd') = 'd');
  AssertTrue('VarToUnicodeStrDef by reference', VarToUnicodeStrDef(lRef, 'd') = 'd');
  lText := WideString('w');
  AssertTrue('VarToWideStr of a text', VarToWideStr(lText) = 'w');
  AssertTrue('VarToUnicodeStr of a text', VarToUnicodeStr(lText) = 'w');
  NullStrictConvert := True;
  AssertEquals('VarToStr with NullStrictConvert', 'NUL', VarToStr(FNull));
end;


procedure TTestVariantNulls.TestToDateTime;

begin
  AssertTrue('VarToDateTime', VarToDateTime(FNull) = 0);
  AssertTrue('VarToDateTime by reference', VarToDateTime(Variant(FRef)) = 0);
end;


procedure TTestVariantNulls.CheckRefused(const aName: string; const aSource: Variant);

var
  lType: TVarType;

begin
  for lType in cNumberTypes do
    AssertEquals(aName + ' to ' + VarTypeAsText(lType), 'EVariantTypeCastError', ViaCast(aSource, lType));
  for lType in cTextTypes do
    AssertEquals(aName + ' to ' + VarTypeAsText(lType), 'EVariantTypeCastError', ViaCast(aSource, lType));
end;


procedure TTestVariantNulls.TestStrict;

var
  lOut: Variant;

begin
  NullStrictConvert := True;
  CheckRefused('Null', FNull);
  CheckRefused('Null by reference', Variant(FRef));
  lOut := 5;
  VarCast(lOut, Variant(FRef), varNull);
  AssertTrue('By reference to Null', VarIsNull(lOut));
end;


{ TTestVariantCurrency }

procedure TTestVariantCurrency.AssertRefused(const aName: string; const aValue: Variant);

var
  lCurrency: Currency;
  lRaised: TClass;

begin
  lRaised := nil;
  try
    lCurrency := aValue;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aName + ': assignment', EVariantOverflowError, lRaised);
  lRaised := nil;
  try
    lCurrency := Currency(aValue);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aName + ': typecast', EVariantOverflowError, lRaised);
  AssertEquals(aName + ': VarAsType', 'OVF', ViaCast(aValue, varCurrency));
end;


procedure TTestVariantCurrency.AssertAccepted(const aName: string; const aValue: Variant; aRaw: Int64; aTolerance: Int64);

var
  lCurrency: Currency;
  lOut: Variant;

begin
  lCurrency := aValue;
  AssertTrue(aName + ': assignment gives ' + IntToStr(RawOf(lCurrency)), Near(RawOf(lCurrency), aRaw, aTolerance));
  lCurrency := Currency(aValue);
  AssertTrue(aName + ': typecast gives ' + IntToStr(RawOf(lCurrency)), Near(RawOf(lCurrency), aRaw, aTolerance));
  lOut := VarAsType(aValue, varCurrency);
  lCurrency := TVarData(lOut).vCurrency;
  AssertTrue(aName + ': VarAsType gives ' + IntToStr(RawOf(lCurrency)), Near(RawOf(lCurrency), aRaw, aTolerance));
end;


procedure TTestVariantCurrency.TestToString;

var
  lCurrency: Currency;
  lVar: Variant;

begin
  DefaultFormatSettings.DecimalSeparator := '.';
  lCurrency := 822337203685477.5807;
  lVar := lCurrency;
  AssertEquals('tw40624: CurrToStr', '822337203685477.5807', CurrToStr(lCurrency));
  AssertEquals('tw40624: string of the variant', '822337203685477.5807', string(lVar));
end;


procedure TTestVariantCurrency.TestIntegers;

begin
  AssertAccepted('Highest int64', cMaxCurrency, cMaxCurrency * 10000);
  AssertAccepted('Lowest int64', -cMaxCurrency, -cMaxCurrency * 10000);
  AssertRefused('Highest int64 + 1', cMaxCurrency + 1);
  AssertRefused('Lowest int64 - 1', -cMaxCurrency - 1);
  AssertRefused('High(Int64)', High(Int64));
  AssertRefused('Low(Int64)', Low(Int64));
  AssertAccepted('qword 5', MakeQWord(5), 50000);
  AssertAccepted('Highest qword', MakeQWord(cMaxCurrency), cMaxCurrency * 10000);
  AssertRefused('Highest qword + 1', MakeQWord(cMaxCurrency + 1));
  AssertRefused('High(QWord)', MakeQWord(High(QWord)));
  AssertAccepted('int64 5', Int64(5), 50000);
  AssertAccepted('int64 -5', Int64(-5), -50000);
  AssertAccepted('High(LongInt)', High(LongInt), Int64(High(LongInt)) * 10000);
end;


procedure TTestVariantCurrency.TestReferences;

var
  lRef: TVarData;
  lInt64: Int64;
  lQWord: QWord;
  lInner: Variant;
  lSingle: Single;
  lDouble: Double;

begin
  MakeRef(lRef, varInt64, @lInt64);
  lInt64 := cMaxCurrency;
  AssertAccepted('Highest int64', Variant(lRef), cMaxCurrency * 10000);
  lInt64 := cMaxCurrency + 1;
  AssertRefused('Highest int64 + 1', Variant(lRef));
  MakeRef(lRef, varQWord, @lQWord);
  lQWord := cMaxCurrency;
  AssertAccepted('Highest qword', Variant(lRef), cMaxCurrency * 10000);
  lQWord := cMaxCurrency + 1;
  AssertRefused('Highest qword + 1', Variant(lRef));
  lInner := cMaxCurrency + 1;
  MakeRef(lRef, varVariant, @lInner);
  AssertRefused('Variant with the highest int64 + 1', Variant(lRef));
  lSingle := 1e15;
  MakeRef(lRef, varSingle, @lSingle);
  AssertRefused('Single 1e15', Variant(lRef));
  lDouble := 1e15;
  MakeRef(lRef, varDate, @lDouble);
  AssertRefused('Date 1e15', Variant(lRef));
  MakeRef(lRef, varDouble, @lDouble);
  AssertRefused('Double 1e15', Variant(lRef));
  lDouble := 922337203685477.5;
  AssertAccepted('Double that fits', Variant(lRef), cMaxRaw, cScaleTolerance);
end;


procedure TTestVariantCurrency.TestFloats;

var
  lVar: Variant;

begin
  AssertAccepted('Highest double', Double(922337203685477.5), cMaxRaw, cScaleTolerance);
  AssertAccepted('Lowest double', Double(-922337203685477.5), -cMaxRaw, cScaleTolerance);
  AssertRefused('First double above the range', Double(922337203685477.625));
  AssertRefused('First double below the range', Double(-922337203685477.625));
  AssertRefused('Double 1e300', Double(1e300));
  TVarData(lVar).vType := varSingle;
  TVarData(lVar).vSingle := 1e15;
  AssertRefused('Single 1e15', lVar);
  TVarData(lVar).vSingle := 1.23455;
  AssertAccepted('Single 1.23455', lVar, 12345);
  TVarData(lVar).vType := varDate;
  TVarData(lVar).vDate := 1e15;
  AssertRefused('Date 1e15', lVar);
end;


procedure TTestVariantCurrency.TestNaN;

var
  lDouble: Double;
  lRef: TVarData;
  lMasked: Boolean;
  lMask: TFPUExceptionMask;

begin
  lDouble := NaN;
  MakeRef(lRef, varDouble, @lDouble);
  lMask := GetExceptionMask;
  for lMasked := False to True do
    begin
    if lMasked then
      SetExceptionMask(lMask + [exInvalidOp])
    else
      SetExceptionMask(lMask - [exInvalidOp]);
    AssertRefused('NaN, exception masked: ' + BoolToStr(lMasked, True), lDouble);
    AssertRefused('NaN by reference, exception masked: ' + BoolToStr(lMasked, True), Variant(lRef));
    end;
end;


procedure TTestVariantCurrency.AssertRounded(const aName: string; const aValue: Variant; aMode: TFPURoundingMode; aRaw: Int64;
  aRefused: Boolean);

var
  lOldMode: TFPURoundingMode;
  lCurrency: Currency;
  lRaised: TClass;

begin
  lCurrency := 0;
  lRaised := nil;
  lOldMode := GetRoundMode;
  SetRoundMode(aMode);
  try
    if GetRoundMode <> aMode then
      Exit;
    try
      lCurrency := aValue;
    except
      on E: Exception do
        lRaised := E.ClassType;
    end;
  finally
    SetRoundMode(lOldMode);
  end;
  if aRefused then
    AssertRaised(aName, EVariantOverflowError, lRaised)
  else
    begin
    AssertRaised(aName, nil, lRaised);
    AssertTrue(aName + ' gives ' + IntToStr(RawOf(lCurrency)), Near(RawOf(lCurrency), aRaw, cScaleTolerance));
    end;
end;


procedure TTestVariantCurrency.TestRounding;

begin
  AssertRounded('Highest double, rounding up', Double(922337203685477.5), rmUp, cMaxRaw, cScaledInDouble);
  AssertRounded('Lowest double, rounding down', Double(-922337203685477.5), rmDown, -cMaxRaw, False);
end;


procedure TTestVariantCurrency.AssertOperandRefused(const aName: string; const aValue: Variant);

var
  lCurrency, lResult: Variant;
  lEqual: Boolean;
  lRaised: TClass;

begin
  lCurrency := Currency(1);
  lRaised := nil;
  try
    lResult := aValue + lCurrency;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aName + ': add', EVariantOverflowError, lRaised);
  lRaised := nil;
  try
    lResult := lCurrency - aValue;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aName + ': subtract', EVariantOverflowError, lRaised);
  lRaised := nil;
  try
    lEqual := aValue = lCurrency;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aName + ': equal', EVariantOverflowError, lRaised);
end;


procedure TTestVariantCurrency.TestOperands;

begin
  AssertOperandRefused('Double 1e15', Double(1e15));
  AssertOperandRefused('Highest int64 + 1', cMaxCurrency + 1);
  AssertOperandRefused('Highest qword + 1', MakeQWord(cMaxCurrency + 1));
end;


procedure TTestVariantCurrency.AssertCustom(aType: TCustomVariantType; aValue: Double; aRaw: Int64; aRefused: Boolean);

var
  lVar: TVarData;
  lCurrency: Currency;
  lExplicit: Boolean;
  lRaised: TClass;
  lName: string;

begin
  FillChar(lVar, SizeOf(lVar), 0);
  lVar.vType := aType.VarType;
  lVar.vDouble := aValue;
  for lExplicit := False to True do
    begin
    lName := FloatToStr(aValue) + ', typecast: ' + BoolToStr(lExplicit, True);
    lCurrency := 0;
    lRaised := nil;
    try
      if lExplicit then
        lCurrency := Currency(Variant(lVar))
      else
        lCurrency := Variant(lVar);
    except
      on E: Exception do
        lRaised := E.ClassType;
    end;
    if aRefused then
      AssertRaised(lName, EVariantOverflowError, lRaised)
    else
      begin
      AssertRaised(lName, nil, lRaised);
      AssertEquals(lName, aRaw, RawOf(lCurrency));
      end;
    end;
end;


procedure TTestVariantCurrency.TestCustomType;

var
  lType: TDoubleVariantType;

begin
  lType := TDoubleVariantType.Create;
  try
    AssertCustom(lType, 2.5, 25000, False);
    AssertCustom(lType, 1e15, 0, True);
  finally
    lType.Free;
  end;
end;


{ TTestVariantDecimals }

procedure TTestVariantDecimals.TestVarUtils;

var
  lSource, lDest: TVarData;

begin
  MakeFullDecimal(lSource);
  VariantInit(lDest);
  AssertEquals('Result of VariantCopy', VAR_OK, VariantCopy(lDest, lSource));
  AssertTrue('Copy', IsFullDecimal(lDest));
  AssertEquals('Result of VariantClear', VAR_OK, VariantClear(lDest));
  AssertEquals('Type after VariantClear', varEmpty, lDest.vType);
  MakeDecimal(lSource, varDecimal, 1, 0, 0, 0);
  VariantInit(lDest);
  AssertTrue('Change to a UnicodeString is refused', VariantChangeTypeEx(lDest, lSource, 0, 0, varUString) <> VAR_OK);
end;


procedure TTestVariantDecimals.TestVariant;

var
  lVar, lCopy: Variant;
  lArray, lArrayCopy: array of Variant;

begin
  MakeFullDecimal(TVarData(lVar));
  lCopy := lVar;
  AssertTrue('Copy', IsFullDecimal(TVarData(lCopy)));
  AssertTrue('Value parameter', IsFullDecimalByValue(lVar));
  SetLength(lArray, 2);
  lArray[0] := lVar;
  lArrayCopy := Copy(lArray);
  AssertTrue('Copy of an array', IsFullDecimal(TVarData(lArrayCopy[0])));
  VarClear(lCopy);
  AssertEquals('Type after VarClear', varEmpty, TVarData(lCopy).vType);
  lVar := 5;
  AssertEquals('Value assigned over a decimal', 5, Integer(lVar));
end;


procedure TTestVariantDecimals.CheckCopyRef(const aName: string; aFirstWord: Word; aScale, aSign: Byte; aHigh: LongWord;
  aLow: QWord);

var
  lDecimal, lKept, lRef, lDest: TVarData;

begin
  MakeDecimal(lDecimal, aFirstWord, aScale, aSign, aHigh, aLow);
  lKept := lDecimal;
  MakeRef(lRef, varDecimal, @lDecimal);
  FillChar(lDest, SizeOf(lDest), $AA);
  lDest.vType := varEmpty;
  AssertEquals(aName + ': result', VAR_OK, VariantCopyInd(lDest, lRef));
  AssertEquals(aName + ': type', varDecimal, lDest.vType);
  AssertTrue(aName + ': bytes', CompareByte(PByte(@lDest)[2], PByte(@lDecimal)[2], 14) = 0);
  AssertTrue(aName + ': source', CompareByte(lDecimal, lKept, 16) = 0);
end;


procedure TTestVariantDecimals.TestCopyReference;

begin
  CheckCopyRef('7.5', 0, 1, 0, 0, 75);
  CheckCopyRef('Every byte in use', 0, 3, $80, $FFFFFFFF, High(QWord));
  CheckCopyRef('First word that is not a type', $1234, 2, 0, 1, 5);
end;


procedure TTestVariantDecimals.CheckChangeRef(aType: TVarType);

var
  lDecimal, lRef, lDest: TVarData;
  lResult: HRESULT;

begin
  MakeDecimal(lDecimal, 0, 1, 0, 0, 75);
  MakeRef(lRef, varDecimal, @lDecimal);
  VariantInit(lDest);
  lResult := VariantChangeTypeEx(lDest, lRef, 0, 0, aType);
  if lResult <> VAR_OK then
    AssertTrue('Refused with result $' + IntToHex(lResult, 8), (lResult = VAR_TYPEMISMATCH) or (lResult = VAR_BADVARTYPE))
  else
    begin
    AssertEquals('Type', aType, lDest.vType);
    if aType = varDouble then
      AssertTrue('Double', lDest.vDouble = 7.5)
    else
      AssertEquals('UnicodeString', UnicodeString('7.5'), UnicodeString(lDest.vUString));
    end;
  VariantClear(lDest);
end;


procedure TTestVariantDecimals.TestChangeReference;

begin
  CheckChangeRef(varUString);
  CheckChangeRef(varDouble);
end;


{ TTestVariantToDateTime }

procedure TTestVariantToDateTime.SetUp;

begin
  inherited SetUp;
  DefaultFormatSettings.ShortDateFormat := 'yyyy/mm/dd';
  DefaultFormatSettings.DateSeparator := '/';
end;


procedure TTestVariantToDateTime.AssertDate(const aName: string; aExpected: TDateTime; const aValue: Variant);

begin
  AssertEquals(aName, aExpected, VarToDateTime(aValue), 0);
end;


procedure TTestVariantToDateTime.AssertRefused(const aName: string; const aValue: Variant; aClass: ExceptClass);

var
  lRaised: TClass;

begin
  lRaised := nil;
  try
    VarToDateTime(aValue);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aName, aClass, lRaised);
end;


procedure TTestVariantToDateTime.TestSimpleTypes;

var
  lInner: Variant;
  lRef: TVarData;

begin
  AssertDate('Double', 45001.5, 45001.5);
  AssertDate('Before day 0', -1.25, -1.25);
  AssertDate('Integer', 45002, 45002);
  AssertDate('Date', 45002.5, VarFromDateTime(45002.5));
  AssertRefused('Date out of range', VarFromDateTime(MaxDateTime + 1), EVariantError);
  lInner := 45003;
  MakeRef(lRef, varVariant, @lInner);
  AssertDate('Variant by reference', 45003, Variant(lRef));
  AssertDate('Empty', 0, Unassigned);
  AssertDate('Text', 45004, DateToStr(45004));
end;


procedure TTestVariantToDateTime.TestCustomType;

var
  lType: TDayVariantType;
  lData: TVarData;
  lDate: TDateTime;

begin
  lType := TDayVariantType.Create;
  try
    FillChar(lData, SizeOf(lData), 0);
    lData.vType := lType.VarType;
    lData.vInteger := 45000;
    lDate := Variant(lData);
    AssertEquals('Assignment', 45000, lDate, 0);
    AssertDate('VarToDateTime', 45000, Variant(lData));
    lData.vInteger := 50001;
    AssertDate('Type that answers with an integer', 50001, Variant(lData));
    lData.vInteger := -1;
    AssertRefused('Type that refuses', Variant(lData), EVariantTypeCastError);
  finally
    lType.Free;
  end;
end;


procedure TTestVariantToDateTime.TestOtherManager;

var
  lOld, lNew: TVariantManager;
  lType: TDayVariantType;
  lData: TVarData;

begin
  lType := TDayVariantType.Create;
  GetVariantManager(lOld);
  lNew := lOld;
  lNew.vartotdatetime := @NumberToDateTime;
  lNew.varcast := @RefuseCast;
  SetVariantManager(lNew);
  try
    AssertDate('Text', 45004, DateToStr(45004));
    AssertDate('Double', 45001.5, 45001.5);
    FillChar(lData, SizeOf(lData), 0);
    lData.vType := lType.VarType;
    lData.vInteger := 45000;
    AssertDate('Custom type', 45000, Variant(lData));
  finally
    SetVariantManager(lOld);
    lType.Free;
  end;
end;


procedure TTestVariantToDateTime.TestNull;

begin
  NullStrictConvert := False;
  AssertDate('Null', 0, Null);
  NullStrictConvert := True;
  AssertRefused('Null with NullStrictConvert', Null, EVariantTypeCastError);
end;


initialization
  RegisterTests([TTestVariantNumbers, TTestVariantStrings, TTestVariantNulls, TTestVariantCurrency, TTestVariantDecimals,
    TTestVariantToDateTime]);
end.
