{
    Tests of custom and invokeable variant types and of the streaming of variants,
    and the common ancestor of the test cases for variants.
}

unit utcVariants;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Math, TypInfo, Variants, fpcunit, testregistry;

type
  { TVariantTestCase }

  TVariantTestCase = class(TTestCase)
  private
    FExceptionMask: TFPUExceptionMask;
    FFormatSettings: TFormatSettings;
    FNullStrictConvert: Boolean;
    FNullAsStringValue: string;
    FCodePage: TSystemCodePage;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  public
    // Make aRef a reference of type aType to the data at aData, without clearing its old value
    class procedure MakeRef(out aRef: TVarData; aType: TVarType; aData: Pointer);
    // Assert that aRaised has exactly the class aExpected, nil meaning no exception
    class procedure AssertRaised(const aMessage: string; aExpected: ExceptClass; aRaised: TClass);
  end;

  { Object with a default property, for variants that hold an IDispatch }
  TValueDispatch = class(TInterfacedObject, IDispatch)
  public
    // Value of the default property
    Value: Variant;
    // False when the object refuses its default property
    HasValue: Boolean;
    // Number of calls of Invoke
    Invokes: Integer;
    // Create an object without default property
    constructor Create;
    // Create an object whose default property is aValue
    constructor Create(const aValue: Variant);
    // Report no type information
    function GetTypeInfoCount(out aCount: LongInt): HResult; stdcall;
    // Not implemented
    function GetTypeInfo(aIndex, aLocaleID: LongInt; out aTypeInfo): HResult; stdcall;
    // Not implemented
    function GetIDsOfNames(const aIID: TGUID; aNames: Pointer; aNameCount, aLocaleID: LongInt; aDispIDs: Pointer): HResult; stdcall;
    // Return the default property
    function Invoke(aDispID: LongInt; const aIID: TGUID; aLocaleID: LongInt; aFlags: Word; var aParams;
      aVarResult, aExcepInfo, aArgErr: Pointer): HResult; stdcall;
  end;

  { Custom variant type with its value in the variant itself }
  TPlainVariantType = class(TCustomVariantType)
  public
    // Empty the variant
    procedure Clear(var V: TVarData); override;
    // Copy the variant as it is
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
  end;

  { Custom variant type that records the type a cast asks for, and answers with Answer }
  TRecordingVariantType = class(TPlainVariantType)
  public
    // Type of the last cast
    Asked: TVarType;
    // Int64 value of the answer
    Answer: Int64;
    // True when the answer is an int64 whatever type is asked for
    AnswerInt64: Boolean;
    // Record aVarType and answer
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

  { Custom variant type that casts to the text 'value <number>' }
  TTextVariantType = class(TPlainVariantType)
  public
    // Convert the text to aVarType
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

  { Custom variant type that refuses every cast }
  TStubbornVariantType = class(TPlainVariantType)
  public
    // Raise EVariantTypeCastError
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

  { Custom variant type that casts to and from any type, with only a type code }
  TCastableVariantType = class(TPlainVariantType)
  public
    // Make an empty value of this type
    procedure Cast(var Dest: TVarData; const Source: TVarData); override;
    // Make an empty value of aVarType
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

  { Custom variant type with the properties IntField, FloatField and BoolField }
  TFieldVariantType = class(TInvokeableVariantType)
  public
    // Empty the variant
    procedure Clear(var V: TVarData); override;
    // Copy the variant as it is
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
    // Read a field
    function GetProperty(var Dest: TVarData; const V: TVarData; const Name: string): Boolean; override;
    // Write a field
    function SetProperty(var V: TVarData; const Name: string; const Value: TVarData): Boolean; override;
  end;

  { TTestVariantTypes }

  TTestVariantTypes = class(TVariantTestCase)
  private
    procedure AssertRefused(const aMessage: string; aCode: TVarType);
  published
    procedure TestRegistration;
    procedure TestCastable;
    procedure TestProperties;
    procedure TestSetPropertyMask;
  end;

  { TTestVariantStreaming }

  TTestVariantStreaming = class(TVariantTestCase)
  private
    procedure AssertStreamed(const aMessage: string; const aValue: Variant; const aText: UnicodeString; aType: TVarType);
    procedure AssertStreamedAsText(const aMessage: string; const aText: WideString);
    procedure AssertNotStreamed(const aMessage: string; const aValue: Variant);
  published
    procedure TestIntegers;
    procedure TestStrings;
    procedure TestTextForm;
    procedure TestByReference;
    procedure TestCustomTypes;
    procedure TestRefused;
  end;

  { Payload of a test custom variant }
  TTestVarValue = class
  public
    // Stored value
    Value: Double;
    // Create a payload with value aValue
    constructor Create(aValue: Double);
  end;

  { Custom variant type whose CastTo returns varDouble or varOleStr regardless of the requested type }
  TTestVariantType = class(TCustomVariantType)
  public
    // Free the payload
    procedure Clear(var V: TVarData); override;
    // Copy the payload
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
    // Create a custom variant from a simple variant
    procedure Cast(var Dest: TVarData; const Source: TVarData); override;
    // Convert a custom variant to a simple variant
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const AVarType: TVarType); override;
    // Apply opAdd or opMultiply on two custom variants
    procedure BinaryOp(var Left: TVarData; const Right: TVarData; const Operation: TVarOp); override;
  end;

  { TTestCustomVariants }

  TTestCustomVariants = class(TTestCase)
  private
    FVar: Variant;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestHookUp;
    procedure TestToInteger;
    procedure TestToInt64;
    procedure TestToQWord;
    procedure TestToBoolean;
    procedure TestToDouble;
    procedure TestToCurrency;
    procedure TestToDateTime;
    procedure TestToAnsiString;
    procedure TestToShortString;
    procedure TestToWideString;
    procedure TestToUnicodeString;
    procedure TestImplicitLeftOperand;
    procedure TestImplicitRightOperand;
    procedure TestImplicitMultiply;
    procedure TestImplicitResultToInteger;
  end;

  { Invokeable variant type: Probe records its argument, Append adds '!' to a by-reference string }
  TTestInvokeType = class(TInvokeableVariantType)
  public
    // Reset the variant
    procedure Clear(var V: TVarData); override;
    // Copy the variant
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
    // Handle the Probe and Append procedures
    function DoProcedure(const V: TVarData; const Name: AnsiString; const Arguments: TVarDataArray): Boolean; override;
  end;

  { TTestInvokeableVariants }

  TTestInvokeableVariants = class(TTestCase)
  private
    FVar: Variant;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAnsiStringArgument;
    procedure TestUnicodeStringArgument;
    procedure TestVarAnsiStringArgument;
    procedure TestVarUnicodeStringArgument;
  end;

// Create a test custom variant holding aValue
function TestVar(aValue: Double): Variant;

implementation

type
  { Component with a published variant }
  TVariantHolder = class(TComponent)
  private
    FValue: Variant;
  published
    property Value: Variant read FValue write FValue;
  end;

const
{$IFDEF MSWINDOWS}
  ExpectedAnsiType = varOleStr;
  ExpectedUnicodeType = varOleStr;
{$ELSE}
  ExpectedAnsiType = varString;
  ExpectedUnicodeType = varUString;
{$ENDIF}

var
  TestVariantType: TTestVariantType;
  TestInvokeType: TTestInvokeType;
  ProbeType: TVarType;
  ProbeValue: UnicodeString;

// Create a test custom variant holding aValue
function TestVar(aValue: Double): Variant;

begin
  VarClear(Result);
  TVarData(Result).vType := TestVariantType.VarType;
  TVarData(Result).vPointer := TTestVarValue.Create(aValue);
end;


// Return the value stored in custom variant aData
function TestVarValue(const aData: TVarData): Double;

begin
  Result := TTestVarValue(aData.vPointer).Value;
end;


{ TVariantTestCase }

procedure TVariantTestCase.SetUp;

begin
  inherited SetUp;
  FExceptionMask := GetExceptionMask;
  FFormatSettings := DefaultFormatSettings;
  FNullStrictConvert := NullStrictConvert;
  FNullAsStringValue := NullAsStringValue;
  FCodePage := DefaultSystemCodePage;
end;


procedure TVariantTestCase.TearDown;

begin
  DefaultSystemCodePage := FCodePage;
  NullAsStringValue := FNullAsStringValue;
  NullStrictConvert := FNullStrictConvert;
  DefaultFormatSettings := FFormatSettings;
  SetExceptionMask(FExceptionMask);
  inherited TearDown;
end;


class procedure TVariantTestCase.MakeRef(out aRef: TVarData; aType: TVarType; aData: Pointer);

begin
  FillChar(aRef, SizeOf(aRef), 0);
  aRef.vType := aType or varByRef;
  aRef.vPointer := aData;
end;


class procedure TVariantTestCase.AssertRaised(const aMessage: string; aExpected: ExceptClass; aRaised: TClass);

  function NameOf(aClass: TClass): string;

  begin
    if aClass = nil then
      Result := 'no exception'
    else
      Result := aClass.ClassName;
  end;

begin
  AssertEquals(aMessage, NameOf(aExpected), NameOf(aRaised));
end;


{ TValueDispatch }

constructor TValueDispatch.Create;

begin
  inherited Create;
end;


constructor TValueDispatch.Create(const aValue: Variant);

begin
  inherited Create;
  Value := aValue;
  HasValue := True;
end;


function TValueDispatch.GetTypeInfoCount(out aCount: LongInt): HResult; stdcall;

begin
  aCount := 0;
  Result := S_OK;
end;


function TValueDispatch.GetTypeInfo(aIndex, aLocaleID: LongInt; out aTypeInfo): HResult; stdcall;

begin
  Pointer(aTypeInfo) := nil;
  Result := E_NOTIMPL;
end;


function TValueDispatch.GetIDsOfNames(const aIID: TGUID; aNames: Pointer; aNameCount, aLocaleID: LongInt;
  aDispIDs: Pointer): HResult; stdcall;

begin
  Result := E_NOTIMPL;
end;


function TValueDispatch.Invoke(aDispID: LongInt; const aIID: TGUID; aLocaleID: LongInt; aFlags: Word; var aParams;
  aVarResult, aExcepInfo, aArgErr: Pointer): HResult; stdcall;

const
  cPropertyGet = 2;
  cMemberNotFound = HResult($80020003);

begin
  Inc(Invokes);
  if not HasValue or (aDispID <> 0) or (aFlags and cPropertyGet = 0) then
    exit(cMemberNotFound);
  if Assigned(aVarResult) then
    PVariant(aVarResult)^ := Value;
  Result := S_OK;
end;


{ TPlainVariantType }

procedure TPlainVariantType.Clear(var V: TVarData);

begin
  V.vType := varEmpty;
end;


procedure TPlainVariantType.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);

begin
  Dest := Source;
end;


{ TRecordingVariantType }

procedure TRecordingVariantType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);

begin
  Asked := aVarType;
  if AnswerInt64 then
    Dest.vType := varInt64
  else
    Dest.vType := aVarType;
  if Dest.vType = varInteger then
    Dest.vInteger := Answer
  else
    Dest.vInt64 := Answer;
end;


{ TTextVariantType }

procedure TTextVariantType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);

var
  lText: Variant;

begin
  lText := 'value ' + IntToStr(Source.vInteger);
  FillChar(Dest, SizeOf(Dest), 0);
  VarCast(Variant(Dest), lText, aVarType);
end;


{ TStubbornVariantType }

procedure TStubbornVariantType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);

begin
  RaiseCastError;
end;


{ TCastableVariantType }

procedure TCastableVariantType.Cast(var Dest: TVarData; const Source: TVarData);

begin
  VarClear(Variant(Dest));
  Dest.vType := VarType;
end;


procedure TCastableVariantType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);

begin
  VarClear(Variant(Dest));
  Dest.vType := aVarType;
end;


{ TFieldVariantType }

procedure TFieldVariantType.Clear(var V: TVarData);

begin
  V.vType := varEmpty;
end;


procedure TFieldVariantType.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);

begin
  Dest := Source;
end;


function TFieldVariantType.GetProperty(var Dest: TVarData; const V: TVarData; const Name: string): Boolean;

begin
  Result := V.vType = VarType;
  if not Result then
    exit;
  case Name of
    'IntField': Variant(Dest) := V.vInt64;
    'FloatField': Variant(Dest) := V.vDouble;
    'BoolField': Variant(Dest) := V.vBoolean;
  else
    Result := False;
  end;
end;


function TFieldVariantType.SetProperty(var V: TVarData; const Name: string; const Value: TVarData): Boolean;

begin
  Result := V.vType = VarType;
  if not Result then
    exit;
  case Name of
    'IntField': V.vInt64 := Variant(Value);
    'FloatField': V.vDouble := Variant(Value);
    'BoolField': V.vBoolean := Variant(Value);
  else
    Result := False;
  end;
end;


{ TTestVariantTypes }

procedure TTestVariantTypes.AssertRefused(const aMessage: string; aCode: TVarType);

var
  lRaised: TClass;

begin
  lRaised := nil;
  try
    TPlainVariantType.Create(aCode).Free;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aMessage, EVariantError, lRaised);
end;


procedure TTestVariantTypes.TestRegistration;

var
  lType, lOther, lFound: TCustomVariantType;
  lCode: TVarType;

begin
  lOther := nil;
  lType := TPlainVariantType.Create;
  try
    lCode := lType.VarType;
    AssertTrue('First type code', lCode >= $10F);
    AssertRefused('Type code that is too low', $10E);
    AssertRefused('Type code that is too high', $1000);
    AssertRefused('Type code that is in use', lCode);
    AssertTrue('Found by type code', FindCustomVariantType(lCode, lFound));
    AssertSame('Type found by type code', lType, lFound);
    AssertTrue('Found by name in another case', FindCustomVariantType('tpLAINvARIANTtYPE', lFound));
    AssertSame('Type found by name', lType, lFound);
    FreeAndNil(lType);
    AssertRefused('Type code of a freed type', lCode);
    AssertFalse('Freed type found by type code', FindCustomVariantType(lCode, lFound));
    AssertFalse('Freed type found by name', FindCustomVariantType('TPlainVariantType', lFound));
    lType := TPlainVariantType.Create(lCode + 1);
    AssertEquals('Requested type code', lCode + 1, lType.VarType);
    lOther := TPlainVariantType.Create;
    AssertEquals('The type code in use is skipped', lCode + 2, lOther.VarType);
  finally
    lOther.Free;
    lType.Free;
  end;
end;


procedure TTestVariantTypes.TestCastable;

var
  lType: TCastableVariantType;
  lSource, lCustom, lBack: Variant;

begin
  lType := TCastableVariantType.Create;
  try
    lSource := LongInt(42);
    lCustom := VarAsType(lSource, lType.VarType);
    AssertEquals('tw38429: VarAsType to the custom type', lType.VarType, VarType(lCustom));
    lBack := VarAsType(lCustom, varInteger);
    AssertEquals('tw38429: VarAsType from the custom type', varInteger, VarType(lBack));
    lCustom := Unassigned;
    VarCast(lCustom, lSource, lType.VarType);
    AssertEquals('tw38429: VarCast to the custom type', lType.VarType, VarType(lCustom));
    lBack := Unassigned;
    VarCast(lBack, lCustom, varInteger);
    AssertEquals('tw38429: VarCast from the custom type', varInteger, VarType(lBack));
    lCustom := Unassigned;
  finally
    lType.Free;
  end;
end;


procedure TTestVariantTypes.TestProperties;

var
  lType: TFieldVariantType;
  lVar: Variant;
  lByte: Byte;
  lShort: ShortInt;
  lWord: Word;
  lLong: LongInt;
  lSingle: Single;
  lDouble: Double;
  lInt64: Int64;
  lDate: TDateTime;
  lBool: Boolean;

begin
  lType := TFieldVariantType.Create;
  try
    TVarData(lVar).vType := lType.VarType;
    lVar.IntField := 100;
    AssertTrue('tw26773: constant', lVar.IntField = 100);
    lByte := 128;
    lVar.IntField := lByte;
    AssertTrue('tw26773: byte', lVar.IntField = lByte);
    lShort := 127;
    lVar.IntField := lShort;
    AssertTrue('tw26773: shortint', lVar.IntField = lShort);
    lWord := 32768;
    lVar.IntField := lWord;
    AssertTrue('tw26773: word', lVar.IntField = lWord);
    lLong := LongInt($B100DBAD);
    lVar.IntField := lLong;
    AssertTrue('tw26773: longint', lVar.IntField = lLong);
    lSingle := 12345789.5;
    lVar.FloatField := lSingle;
    AssertTrue('tw26773: single', lVar.FloatField = lSingle);
    lDouble := 999991234889879.5;
    lVar.FloatField := lDouble;
    AssertTrue('tw26773: double', lVar.FloatField = lDouble);
    lInt64 := $813245678901234;
    lVar.IntField := lInt64;
    AssertTrue('tw26773: int64', lVar.IntField = lInt64);
    lDate := 45000.75;
    lVar.FloatField := lDate;
    AssertTrue('tw26773: date', lVar.FloatField = lDate);
    lBool := False;
    lVar.BoolField := lBool;
    AssertEquals('tw26773: boolean', lBool, Boolean(lVar.BoolField));
    lVar := Unassigned;
  finally
    lType.Free;
  end;
end;


type
  TMaskBit = 0..31;
  TMaskBits = set of TMaskBit;

  {$M+}
  TMaskHolder = class
  private
    FBits: TMaskBits;
  published
    // Set with 32 elements
    property Bits: TMaskBits read FBits write FBits;
  end;
  {$M-}

procedure TTestVariantTypes.TestSetPropertyMask;

  procedure CheckMask(const aMessage: string; aBits: TMaskBits);

  var
    lHolder: TMaskHolder;
    lValue: Variant;

  begin
    lHolder := TMaskHolder.Create;
    try
      lValue := LongInt(aBits);
      SetPropValue(lHolder, 'Bits', lValue);
      AssertEquals(aMessage, LongInt(aBits), LongInt(lHolder.Bits));
    finally
      lHolder.Free;
    end;
  end;

begin
  CheckMask('Element 16', [16]);
  CheckMask('Elements 0 and 31', [0, 31]);
end;


{ TTestVariantStreaming }

procedure TTestVariantStreaming.AssertStreamed(const aMessage: string; const aValue: Variant; const aText: UnicodeString;
  aType: TVarType);

var
  lSource, lTarget: TVariantHolder;
  lStream: TMemoryStream;

begin
  lTarget := nil;
  lStream := nil;
  lSource := TVariantHolder.Create(nil);
  try
    lTarget := TVariantHolder.Create(nil);
    lStream := TMemoryStream.Create;
    lSource.Value := aValue;
    lStream.WriteComponent(lSource);
    lStream.Position := 0;
    lStream.ReadComponent(lTarget);
    AssertEquals(aMessage + ': value', aText, UnicodeString(lTarget.Value));
    AssertEquals(aMessage + ': type', aType, VarType(lTarget.Value));
  finally
    lStream.Free;
    lTarget.Free;
    lSource.Free;
  end;
end;


procedure TTestVariantStreaming.AssertStreamedAsText(const aMessage: string; const aText: WideString);

var
  lSource, lTarget: TVariantHolder;
  lStream, lText, lBinary: TMemoryStream;

begin
  lTarget := nil;
  lStream := nil;
  lText := nil;
  lBinary := nil;
  lSource := TVariantHolder.Create(nil);
  try
    lTarget := TVariantHolder.Create(nil);
    lStream := TMemoryStream.Create;
    lText := TMemoryStream.Create;
    lBinary := TMemoryStream.Create;
    lSource.Value := aText;
    lStream.WriteComponent(lSource);
    lStream.Position := 0;
    ObjectBinaryToText(lStream, lText);
    lText.Position := 0;
    ObjectTextToBinary(lText, lBinary);
    lBinary.Position := 0;
    lBinary.ReadComponent(lTarget);
    AssertEquals(aMessage, UnicodeString(aText), UnicodeString(lTarget.Value));
  finally
    lBinary.Free;
    lText.Free;
    lStream.Free;
    lTarget.Free;
    lSource.Free;
  end;
end;


procedure TTestVariantStreaming.AssertNotStreamed(const aMessage: string; const aValue: Variant);

var
  lSource: TVariantHolder;
  lStream: TMemoryStream;
  lRaised: TClass;

begin
  lRaised := nil;
  lStream := nil;
  lSource := TVariantHolder.Create(nil);
  try
    lStream := TMemoryStream.Create;
    lSource.Value := aValue;
    try
      lStream.WriteComponent(lSource);
    except
      on E: Exception do
        lRaised := E.ClassType;
    end;
  finally
    lStream.Free;
    lSource.Free;
  end;
  AssertRaised(aMessage, EWriteError, lRaised);
end;


procedure TTestVariantStreaming.TestIntegers;

begin
  AssertStreamed('varByte', VarAsType(200, varByte), '200', varInteger);
  AssertStreamed('varWord', VarAsType(60000, varWord), '60000', varInteger);
  AssertStreamed('varInteger', VarAsType(-7, varInteger), '-7', varInteger);
  AssertStreamed('Small varLongWord', VarAsType(5, varLongWord), '5', varInteger);
  AssertStreamed('Highest varLongWord that fits a varInteger', VarAsType(2147483647, varLongWord), '2147483647', varInteger);
  AssertStreamed('Lowest varLongWord beyond a varInteger', VarAsType(Int64(2147483648), varLongWord), '2147483648', varInt64);
  AssertStreamed('Highest varLongWord', VarAsType(Int64(4294967295), varLongWord), '4294967295', varInt64);
end;


procedure TTestVariantStreaming.TestStrings;

begin
  AssertStreamed('varOleStr', VarAsType('abc', varOleStr), 'abc', varOleStr);
  AssertStreamed('varUString', VarAsType(UnicodeString('a'#$20AC'b'), varUString), 'a'#$20AC'b', varOleStr);
end;


procedure TTestVariantStreaming.TestTextForm;

begin
  AssertStreamedAsText('255 characters', WideString(StringOfChar('x', 255)));
  AssertStreamedAsText('256 characters', WideString(StringOfChar('x', 256)));
end;


procedure TTestVariantStreaming.TestByReference;

var
  lRef: TVarData;
  lWord: Word;

begin
  lWord := 9;
  MakeRef(lRef, varWord, @lWord);
  AssertStreamed('varWord by reference', Variant(lRef), '9', varInteger);
end;


procedure TTestVariantStreaming.TestCustomTypes;

var
  lText, lStubborn: TCustomVariantType;
  lVar: TVarData;

begin
  lStubborn := nil;
  lText := TTextVariantType.Create;
  try
    lStubborn := TStubbornVariantType.Create;
    FillChar(lVar, SizeOf(lVar), 0);
    lVar.vType := lText.VarType;
    lVar.vInteger := 42;
    AssertStreamed('Custom type with a text', Variant(lVar), 'value 42', varOleStr);
    lVar.vType := lStubborn.VarType;
    AssertNotStreamed('Custom type without a text', Variant(lVar));
  finally
    lStubborn.Free;
    lText.Free;
  end;
end;


procedure TTestVariantStreaming.TestRefused;

begin
  AssertNotStreamed('varError', VarAsError(5));
  AssertNotStreamed('Array of varInteger', VarArrayCreate([0, 1], varInteger));
  AssertNotStreamed('Array of varByte', VarArrayCreate([0, 1], varByte));
end;


{ TTestVarValue }

constructor TTestVarValue.Create(aValue: Double);

begin
  Value := aValue;
end;


{ TTestVariantType }

procedure TTestVariantType.Clear(var V: TVarData);

begin
  TTestVarValue(V.vPointer).Free;
  V.vPointer := nil;
  V.vType := varEmpty;
end;


procedure TTestVariantType.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);

begin
  Dest.vType := VarType;
  Dest.vPointer := TTestVarValue.Create(TestVarValue(Source));
end;


procedure TTestVariantType.Cast(var Dest: TVarData; const Source: TVarData);

var
  lValue: Double;

begin
  lValue := Double(Variant(Source));
  VarClear(Variant(Dest));
  Dest.vType := VarType;
  Dest.vPointer := TTestVarValue.Create(lValue);
end;


procedure TTestVariantType.CastTo(var Dest: TVarData; const Source: TVarData; const AVarType: TVarType);

begin
  case AVarType of
    varString, varOleStr, varUString:
      Variant(Dest) := WideString(FloatToStr(TestVarValue(Source)));
  else
    Variant(Dest) := TestVarValue(Source);
  end;
end;


procedure TTestVariantType.BinaryOp(var Left: TVarData; const Right: TVarData; const Operation: TVarOp);

begin
  case Operation of
    opAdd:
      TTestVarValue(Left.vPointer).Value := TestVarValue(Left) + TestVarValue(Right);
    opMultiply:
      TTestVarValue(Left.vPointer).Value := TestVarValue(Left) * TestVarValue(Right);
  else
    RaiseInvalidOp;
  end;
end;


{ TTestCustomVariants }

procedure TTestCustomVariants.SetUp;

begin
  FVar := TestVar(42);
end;


procedure TTestCustomVariants.TearDown;

begin
  VarClear(FVar);
end;


procedure TTestCustomVariants.TestHookUp;

begin
  AssertEquals('Custom type', TestVariantType.VarType, VarType(FVar));
  AssertEquals('Value', 42, TestVarValue(TVarData(FVar)), 0);
end;


procedure TTestCustomVariants.TestToInteger;

var
  lInt: Integer;

begin
  lInt := FVar;
  AssertEquals('Implicit integer', 42, lInt);
  AssertEquals('Explicit integer', 42, Integer(FVar));
end;


procedure TTestCustomVariants.TestToInt64;

var
  lInt: Int64;

begin
  lInt := FVar;
  AssertEquals('Implicit int64', 42, lInt);
  AssertEquals('Explicit int64', 42, Int64(FVar));
end;


procedure TTestCustomVariants.TestToQWord;

var
  lInt: QWord;

begin
  lInt := FVar;
  AssertEquals('Implicit qword', 42, lInt);
end;


procedure TTestCustomVariants.TestToBoolean;

var
  lBool: Boolean;

begin
  lBool := FVar;
  AssertTrue('Non-zero is true', lBool);
  FVar := TestVar(0);
  AssertFalse('Zero is false', Boolean(FVar));
end;


procedure TTestCustomVariants.TestToDouble;

var
  lDouble: Double;

begin
  lDouble := FVar;
  AssertEquals('Implicit double', 42, lDouble, 0);
end;


procedure TTestCustomVariants.TestToCurrency;

var
  lCurr: Currency;

begin
  lCurr := FVar;
  AssertEquals('Implicit currency', 42, lCurr, 0);
end;


procedure TTestCustomVariants.TestToDateTime;

var
  lDate: TDateTime;

begin
  lDate := FVar;
  AssertEquals('Implicit date', 42, lDate, 0);
end;


procedure TTestCustomVariants.TestToAnsiString;

var
  lStr: AnsiString;

begin
  lStr := FVar;
  AssertEquals('Implicit ansistring', '42', lStr);
  AssertEquals('Explicit ansistring', '42', AnsiString(FVar));
end;


procedure TTestCustomVariants.TestToShortString;

var
  lStr: ShortString;

begin
  lStr := FVar;
  AssertEquals('Implicit shortstring', '42', lStr);
end;


procedure TTestCustomVariants.TestToWideString;

var
  lStr: WideString;

begin
  lStr := FVar;
  AssertEquals('Implicit widestring', '42', lStr);
end;


procedure TTestCustomVariants.TestToUnicodeString;

var
  lStr: UnicodeString;

begin
  lStr := FVar;
  AssertEquals('Implicit unicodestring', '42', lStr);
end;


procedure TTestCustomVariants.TestImplicitLeftOperand;

var
  lRes: Variant;

begin
  lRes := 1 + FVar;
  AssertEquals('Result has custom type', TestVariantType.VarType, VarType(lRes));
  AssertEquals('Result value', 43, TestVarValue(TVarData(lRes)), 0);
  AssertEquals('Operand unchanged', 42, TestVarValue(TVarData(FVar)), 0);
end;


procedure TTestCustomVariants.TestImplicitRightOperand;

var
  lRes: Variant;

begin
  lRes := FVar + 1.5;
  AssertEquals('Result has custom type', TestVariantType.VarType, VarType(lRes));
  AssertEquals('Result value', 43.5, TestVarValue(TVarData(lRes)), 0);
  AssertEquals('Operand unchanged', 42, TestVarValue(TVarData(FVar)), 0);
end;


procedure TTestCustomVariants.TestImplicitMultiply;

var
  lLeft: Variant;
  lRes: Variant;

begin
  lLeft := 2;
  lRes := lLeft * FVar;
  AssertEquals('Result value', 84, TestVarValue(TVarData(lRes)), 0);
  AssertEquals('Left operand unchanged', 2, Integer(lLeft));
end;


procedure TTestCustomVariants.TestImplicitResultToInteger;

var
  lInt: Integer;

begin
  lInt := 1 + FVar;
  AssertEquals('Sum converted to integer', 43, lInt);
end;


// Return the string value of late-bound call argument aArg
function ArgString(const aArg: TVarData): UnicodeString;

var
  lByRef: Boolean;

begin
  lByRef := (aArg.vType and varByRef) <> 0;
  case aArg.vType and varTypeMask of
    varOleStr:
      if lByRef then
        Result := PWideChar(PPointer(aArg.vPointer)^)
      else
        Result := aArg.vOleStr;
    varUString:
      if lByRef then
        Result := PUnicodeString(aArg.vPointer)^
      else
        Result := UnicodeString(aArg.vUString);
    varString:
      if lByRef then
        Result := UnicodeString(PAnsiString(aArg.vPointer)^)
      else
        Result := UnicodeString(AnsiString(aArg.vString));
  else
    Result := '';
  end;
end;


// Append '!' to the by-reference string argument aArg
function AppendToArg(const aArg: TVarData): Boolean;

begin
  Result := (aArg.vType and varByRef) <> 0;
  if not Result then
    exit;
  case aArg.vType and varTypeMask of
    varOleStr:
      PWideString(aArg.vPointer)^ := PWideString(aArg.vPointer)^ + '!';
    varUString:
      PUnicodeString(aArg.vPointer)^ := PUnicodeString(aArg.vPointer)^ + '!';
    varString:
      PAnsiString(aArg.vPointer)^ := PAnsiString(aArg.vPointer)^ + '!';
  else
    Result := False;
  end;
end;


{ TTestInvokeType }

procedure TTestInvokeType.Clear(var V: TVarData);

begin
  V.vType := varEmpty;
end;


procedure TTestInvokeType.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);

begin
  Dest.vType := VarType;
end;


function TTestInvokeType.DoProcedure(const V: TVarData; const Name: AnsiString; const Arguments: TVarDataArray): Boolean;

begin
  Result := Length(Arguments) = 1;
  if not Result then
    exit;
  ProbeType := Arguments[0].vType;
  ProbeValue := ArgString(Arguments[0]);
  if SameText(Name, 'Probe') then
    Result := True
  else if SameText(Name, 'Append') then
    Result := AppendToArg(Arguments[0])
  else
    Result := False;
end;


{ TTestInvokeableVariants }

procedure TTestInvokeableVariants.SetUp;

begin
  VarClear(FVar);
  TVarData(FVar).vType := TestInvokeType.VarType;
  ProbeType := varEmpty;
  ProbeValue := '';
end;


procedure TTestInvokeableVariants.TearDown;

begin
  VarClear(FVar);
end;


procedure TTestInvokeableVariants.TestAnsiStringArgument;

var
  lStr: AnsiString;

begin
  lStr := 'abc';
  FVar.Probe(lStr + 'def');
  AssertEquals('AnsiString argument type', ExpectedAnsiType, ProbeType);
  AssertEquals('AnsiString argument value', 'abcdef', ProbeValue);
end;


procedure TTestInvokeableVariants.TestUnicodeStringArgument;

var
  lStr: UnicodeString;

begin
  lStr := 'caf' + WideChar($E9);
  FVar.Probe(lStr + 's');
  AssertEquals('UnicodeString argument type', ExpectedUnicodeType, ProbeType);
  AssertEquals('UnicodeString argument value', 'caf' + WideChar($E9) + 's', ProbeValue);
end;


procedure TTestInvokeableVariants.TestVarAnsiStringArgument;

var
  lStr: AnsiString;

begin
  lStr := 'abc';
  FVar.Append(lStr);
  AssertEquals('var AnsiString argument type', ExpectedAnsiType or varByRef, ProbeType);
  AssertEquals('var AnsiString argument value', 'abc', ProbeValue);
  AssertEquals('var AnsiString argument written back', 'abc!', lStr);
end;


procedure TTestInvokeableVariants.TestVarUnicodeStringArgument;

var
  lStr: UnicodeString;

begin
  lStr := 'caf' + WideChar($E9);
  FVar.Append(lStr);
  AssertEquals('var UnicodeString argument type', ExpectedUnicodeType or varByRef, ProbeType);
  AssertEquals('var UnicodeString argument value', 'caf' + WideChar($E9), ProbeValue);
  AssertEquals('var UnicodeString argument written back', 'caf' + WideChar($E9) + '!', lStr);
end;


initialization
  TestVariantType := TTestVariantType.Create;
  TestInvokeType := TTestInvokeType.Create;
  RegisterTest(TTestCustomVariants);
  RegisterTest(TTestInvokeableVariants);
  RegisterTest(TTestVariantTypes);
  RegisterTest(TTestVariantStreaming);
finalization
  FreeAndNil(TestInvokeType);
  FreeAndNil(TestVariantType);
end.
