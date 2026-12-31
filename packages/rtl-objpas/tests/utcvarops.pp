{ Tests of the arithmetic, logical and comparison operators on variants. }

unit utcVarOps;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Math, Variants, FmtBCD, fpcunit, testregistry, utcVariants;

type
  { TTestVariantOperators }

  TTestVariantOperators = class(TVariantTestCase)
  private
    procedure AssertZero(const aMessage: string; const aValue: Variant; aType: TVarType);
    procedure AssertDouble(const aMessage: string; aExpected: Double; const aValue: Variant);
    procedure AssertDivRaises(const aMessage: string; const aLeft, aRight: Variant; aOperation: TVarOp; aClass: ExceptClass);
    procedure CheckNilRef(aType: TVarType; aDirect, aNot: Boolean);
  published
    procedure TestMixedTypes;
    procedure TestAdd;
    procedure TestNull;
    procedure TestEqual;
    procedure TestBooleanCondition;
    procedure TestDateEqual;
    procedure TestDivideBooleans;
    procedure TestDivideEmpty;
    procedure TestNilReference;
    procedure TestReference;
  end;

  { TTestVariantCompare }

  TTestVariantCompare = class(TVariantTestCase)
  private
    procedure AssertCompare(const aMessage: string; const aLeft, aRight: Variant; aOperation: TVarOp; aExpected: Boolean);
    procedure AssertCompareRaises(const aMessage: string; const aLeft, aRight: Variant; aOperation: TVarOp; aClass: ExceptClass);
    procedure AssertWitnessReleased(const aMessage: string; const aLeft, aRight: Variant; aClass: ExceptClass);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestPromotion;
    procedure TestRefusedPromotion;
    procedure TestEmpty;
    procedure TestNull;
    procedure TestFmtBcd;
    procedure TestUnregistered;
    procedure TestReference;
    procedure TestArray;
    procedure TestSameType;
    procedure TestWrongCast;
    procedure TestDefaultCast;
    procedure TestReleaseAfterCast;
    procedure TestCastOwnType;
    procedure TestCastToOtherType;
    procedure TestCastToOwnType;
  end;

implementation

const
  { Type code in the custom range without a registered type }
  cUnregistered = $0200;

type
  { Raised by a cast of a value with an unregistered type code }
  ECastAsked = class(Exception);
  { Raised by a CompareOp that must not be reached }
  ECompareReached = class(Exception);
  { Raised by a promotion that is asked for another operation than a comparison }
  EWrongOperation = class(Exception);

  { Accepts the default promotions }
  TPromotingType = class(TPlainVariantType)
  public
    procedure Cast(var Dest: TVarData; const Source: TVarData); override;
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
    function LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
    function RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
  end;

  { Refuses every promotion }
  TRefusingType = class(TPromotingType)
  public
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
    function LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
    function RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
  end;

  { Accepts the default promotions, with a Cast that makes an integer }
  TWrongCastType = class(TPromotingType)
  public
    procedure Cast(var Dest: TVarData; const Source: TVarData); override;
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
  end;

  { Refuses every promotion, with a CastTo that makes the string Witness }
  TWitnessType = class(TRefusingType)
  public
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

  { Asks for the right operand as a string }
  TStringPromotingType = class(TPromotingType)
  public
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
    function RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
  end;

  { Has the casts and promotions of TCustomVariantType }
  TDefaultType = class(TPlainVariantType)
  public
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
  end;

  { Has the casts of TCustomVariantType, and refuses every promotion }
  TDefaultRefusingType = class(TDefaultType)
  public
    function LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
    function RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
  end;

var
  Promoting: TPromotingType;
  Refusing: TRefusingType;
  WrongCast: TWrongCastType;
  WitnessType: TWitnessType;
  StringPromoting: TStringPromotingType;
  DefaultType: TDefaultType;
  DefaultRefusing: TDefaultRefusingType;
  Witness: AnsiString;

// Raise EWrongOperation when aOperation is not a comparison
procedure CheckComparing(aOperation: TVarOp);

begin
  if aOperation <> opCompare then
    raise EWrongOperation.Create('Promotion for another operation than a comparison');
end;


// Make a value of the custom type aType
function Make(aType: TCustomVariantType; aValue: Integer): Variant;

begin
  Result := Unassigned;
  TVarData(Result).vType := aType.VarType;
  TVarData(Result).vInteger := aValue;
end;


// Make a value of type aType without a conversion
function MakeRaw(aType: TVarType; aValue: Integer): TVarData;

begin
  FillChar(Result, SizeOf(Result), 0);
  Result.vType := aType;
  Result.vInteger := aValue;
end;


// Make an FMTBcd variant
function MakeBcd(const aValue: string): Variant;

begin
  Result := VarFMTBcdCreate(StrToBcd(aValue));
end;


// Apply a division operator
function Divide(const aLeft, aRight: Variant; aOperation: TVarOp): Variant;

begin
  case aOperation of
    opDivide: Result := aLeft / aRight;
    opIntDivide: Result := aLeft div aRight;
  else
    Result := aLeft mod aRight;
  end;
end;


// Apply a comparison operator
function Compare(const aLeft, aRight: Variant; aOperation: TVarOp): Boolean;

begin
  case aOperation of
    opCmpEq: Result := aLeft = aRight;
    opCmpLt: Result := aLeft < aRight;
  else
    Result := aLeft > aRight;
  end;
end;


{ TPromotingType }

procedure TPromotingType.Cast(var Dest: TVarData; const Source: TVarData);

var
  lValue: Integer;

begin
  if Source.vType = cUnregistered then
    raise ECastAsked.Create('Cast from an unregistered type code');
  lValue := Variant(Source);
  VarDataClear(Dest);
  Dest.vType := VarType;
  Dest.vInteger := lValue;
end;


procedure TPromotingType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);

var
  lValue: Variant;

begin
  lValue := Source.vInteger;
  VarDataClear(Dest);
  Variant(Dest) := VarAsType(lValue, aVarType);
end;


function TPromotingType.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;

begin
  if (Left.vType <> VarType) or (Right.vType <> VarType) then
    raise EVariantTypeCastError.Create('Operand of another type');
  case Operation of
    opCmpEq: Result := Left.vInteger = Right.vInteger;
    opCmpNe: Result := Left.vInteger <> Right.vInteger;
    opCmpLt: Result := Left.vInteger < Right.vInteger;
    opCmpLe: Result := Left.vInteger <= Right.vInteger;
    opCmpGt: Result := Left.vInteger > Right.vInteger;
    opCmpGe: Result := Left.vInteger >= Right.vInteger;
  else
    Result := False;
  end;
end;


function TPromotingType.LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;

begin
  CheckComparing(Operation);
  Result := inherited LeftPromotion(V, Operation, RequiredVarType);
end;


function TPromotingType.RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;

begin
  CheckComparing(Operation);
  Result := inherited RightPromotion(V, Operation, RequiredVarType);
end;


{ TRefusingType }

function TRefusingType.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;

begin
  raise ECompareReached.Create('CompareOp of a type that refuses every promotion');
end;


function TRefusingType.LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;

begin
  CheckComparing(Operation);
  RequiredVarType := VarType;
  Result := False;
end;


function TRefusingType.RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;

begin
  CheckComparing(Operation);
  RequiredVarType := VarType;
  Result := False;
end;


{ TWrongCastType }

procedure TWrongCastType.Cast(var Dest: TVarData; const Source: TVarData);

var
  lValue: Integer;

begin
  lValue := Variant(Source);
  VarDataClear(Dest);
  Dest.vType := varInteger;
  Dest.vInteger := lValue;
end;


function TWrongCastType.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;

begin
  raise ECompareReached.Create('CompareOp with an operand of another type');
end;


{ TWitnessType }

procedure TWitnessType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);

begin
  VarDataClear(Dest);
  Variant(Dest) := Witness;
end;


{ TStringPromotingType }

function TStringPromotingType.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;

begin
  if (Right.vType <> varString) or (Right.vString <> Pointer(Witness)) then
    raise EVariantTypeCastError.Create('Right operand is not Witness');
  raise ECompareReached.Create('CompareOp after the promotion to Witness');
end;


function TStringPromotingType.RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;

begin
  CheckComparing(Operation);
  RequiredVarType := varString;
  Result := True;
end;


{ TDefaultType }

function TDefaultType.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;

begin
  raise ECompareReached.Create('CompareOp with an operand that Cast refuses');
end;


{ TDefaultRefusingType }

function TDefaultRefusingType.LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;

begin
  CheckComparing(Operation);
  RequiredVarType := VarType;
  Result := False;
end;


function TDefaultRefusingType.RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;

begin
  CheckComparing(Operation);
  RequiredVarType := VarType;
  Result := False;
end;


{ TTestVariantOperators }

procedure TTestVariantOperators.AssertZero(const aMessage: string; const aValue: Variant; aType: TVarType);

begin
  AssertEquals(aMessage + ': type', aType, VarType(aValue));
  AssertTrue(aMessage + ': value', aValue = 0);
end;


procedure TTestVariantOperators.AssertDouble(const aMessage: string; aExpected: Double; const aValue: Variant);

begin
  AssertEquals(aMessage + ': type', varDouble, VarType(aValue));
  AssertTrue(aMessage + ': value', Double(aValue) = aExpected);
end;


procedure TTestVariantOperators.AssertDivRaises(const aMessage: string; const aLeft, aRight: Variant; aOperation: TVarOp;
  aClass: ExceptClass);

var
  lRaised: TClass;

begin
  lRaised := nil;
  try
    Divide(aLeft, aRight, aOperation);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aMessage, aClass, lRaised);
end;


procedure TTestVariantOperators.TestMixedTypes;

var
  lLeft, lRight: Variant;

begin
  lLeft := Integer(1);
  lRight := 2.0;
  AssertEquals('tw11033: or', 3, Integer(lLeft or lRight));
  AssertEquals('tw11033: and', 0, Integer(lLeft and lRight));
  AssertEquals('tw11033: xor', 3, Integer(lLeft xor lRight));
  AssertEquals('tw11033: div', 0, Integer(lLeft div lRight));
  AssertEquals('tw11033: mod', 1, Integer(lLeft mod lRight));
  AssertEquals('tw11033: shl', 4, Integer(lLeft shl lRight));
  AssertEquals('tw11033: shr', 0, Integer(lLeft shr lRight));
end;


procedure TTestVariantOperators.TestAdd;

var
  lValue, lSum: Variant;

begin
  lValue := 255;
  lSum := 255 + lValue;
  AssertTrue('tw3833: integers', lSum = 510);
  lValue := '256';
  lSum := 'Hello:' + lValue;
  AssertTrue('tw3833: strings', lSum = 'Hello:256');
  lValue := 255.0;
  lSum := 255.0 + lValue;
  AssertTrue('tw3833: floats', lSum = 510);
end;


procedure TTestVariantOperators.TestNull;

var
  lNumber, lNull: Variant;

begin
  lNumber := 5;
  lNull := Null;
  AssertTrue('tw4678: sum with a Null', VarIsNull(lNumber + lNull + 1));
end;


procedure TTestVariantOperators.TestEqual;

var
  lLeft, lRight: Variant;

begin
  lLeft := True;
  lRight := True;
  AssertTrue('tw3953a: booleans', lLeft = lRight);
  lLeft := Null;
  lRight := Null;
  AssertTrue('tw3953b: Nulls', lLeft = lRight);
end;


procedure TTestVariantOperators.TestBooleanCondition;

var
  lNumber, lTrue, lFalse: Variant;

begin
  lNumber := 1;
  lTrue := True;
  lFalse := False;
  AssertTrue('tw4487: comparison and True', (lNumber = 1) and lTrue);
  AssertFalse('tw4487: comparison and False', (lNumber = 1) and lFalse);
end;


procedure TTestVariantOperators.TestDateEqual;

var
  lDate: TDateTime;
  lVar: Variant;
  lMSec: Integer;

begin
  lDate := EncodeDate(1999, 2, 6) + EncodeTime(20, 0, 0, 1);
  for lMSec := 1 to 5 do
    begin
    lVar := EncodeDate(1999, 2, 6) + EncodeTime(20, 0, 0, lMSec);
    AssertEquals('tw13110: dates 1 and ' + IntToStr(lMSec) + ' ms after the hour', lMSec = 1, lDate = lVar);
    end;
end;


procedure TTestVariantOperators.TestDivideBooleans;

var
  lTrue, lFalse, lThree, lResult: Variant;

begin
  lTrue := True;
  lFalse := False;
  lThree := LongInt(3);
  AssertDouble('True / True', 1, lTrue / lTrue);
  AssertDouble('3 / True', -3, lThree / lTrue);
  AssertDouble('True / -1', 1, lTrue / LongInt(-1));
  SetExceptionMask(GetExceptionMask + [exZeroDivide]);
  lResult := lThree / lFalse;
  AssertTrue('3 / False with the exception masked', IsInfinite(lResult) and (lResult > 0));
{$IF DEFINED(CPUI386) OR DEFINED(CPUX86_64)}
  SetExceptionMask(GetExceptionMask - [exZeroDivide]);
  AssertDivRaises('3 / False with the exception unmasked', lThree, lFalse, opDivide, EZeroDivide);
{$ENDIF}
end;


procedure TTestVariantOperators.TestDivideEmpty;

var
  lEmpty, lInt, lFloat, lResult: Variant;
  lRef: TVarData;

begin
  lEmpty := Unassigned;
  lInt := Int64(3);
  lFloat := 1.5;
  AssertZero('Empty div 3', lEmpty div lInt, varInt64);
  AssertZero('Empty mod 3', lEmpty mod lInt, varInt64);
  AssertZero('Empty / 3', lEmpty / lInt, varDouble);
  AssertZero('Empty / 1.5', lEmpty / lFloat, varDouble);
  AssertZero('Empty div 1.5', lEmpty div lFloat, varInteger);
  AssertDivRaises('3 div Empty', lInt, lEmpty, opIntDivide, EDivByZero);
  AssertDivRaises('3 mod Empty', lInt, lEmpty, opModulus, EDivByZero);
  AssertDivRaises('1.5 div Empty', lFloat, lEmpty, opIntDivide, EDivByZero);
  SetExceptionMask(GetExceptionMask + [exZeroDivide]);
  lResult := lInt / lEmpty;
  AssertEquals('Type of 3 / Empty with the exception masked', varDouble, VarType(lResult));
  AssertTrue('3 / Empty with the exception masked', IsInfinite(lResult) and (lResult > 0));
{$IF DEFINED(CPUI386) OR DEFINED(CPUX86_64)}
  SetExceptionMask(GetExceptionMask - [exZeroDivide]);
  AssertDivRaises('3 / Empty with the exception unmasked', lInt, lEmpty, opDivide, EZeroDivide);
{$ENDIF}
  AssertDivRaises('Empty / Empty', lEmpty, lEmpty, opDivide, EZeroDivide);
  AssertDivRaises('Empty div Empty', lEmpty, lEmpty, opIntDivide, EDivByZero);
  AssertDivRaises('Empty mod Empty', lEmpty, lEmpty, opModulus, EDivByZero);
  AssertTrue('Empty / Null', VarIsNull(lEmpty / Null));
  AssertTrue('Null div Empty', VarIsNull(Null div lEmpty));
  MakeRef(lRef, varVariant, @lEmpty);
  AssertZero('Empty by reference div 3', Variant(lRef) div lInt, varInt64);
  AssertDivRaises('3 div Empty by reference', lInt, Variant(lRef), opIntDivide, EDivByZero);
end;


procedure TTestVariantOperators.CheckNilRef(aType: TVarType; aDirect, aNot: Boolean);

var
  lVar, lResult: Variant;
  lManager: TVariantManager;
  lRaised: TClass;

begin
  MakeRef(TVarData(lVar), aType, nil);
  GetVariantManager(lManager);
  lRaised := nil;
  try
    if aDirect and aNot then
      lManager.VarNot(lVar)
    else if aDirect then
      lManager.VarNeg(lVar)
    else if aNot then
      lResult := not lVar
    else
      lResult := -lVar;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  TVarData(lVar).vType := varEmpty;
  AssertRaised(Format('Type $%.4x by a nil reference, not: %s, direct: %s', [aType, BoolToStr(aNot, True), BoolToStr(aDirect, True)]),
    EVariantBadVarTypeError, lRaised);
end;


procedure TTestVariantOperators.TestNilReference;

const
  cTypes: array[0..16] of TVarType = (varSmallInt, varInteger, varSingle, varDouble, varDate, varCurrency, varOleStr,
    varBoolean, varVariant, varShortInt, varByte, varWord, varLongWord, varInt64, varQWord, varString, varUString);

var
  lType: TVarType;
  lDirect, lNot: Boolean;

begin
  for lType in cTypes do
    for lDirect := False to True do
      for lNot := False to True do
        CheckNilRef(lType, lDirect, lNot);
end;


procedure TTestVariantOperators.TestReference;

var
  lRef: TVarData;
  lInt: LongInt;
  lBool: WordBool;
  lInner: Variant;

begin
  lInt := 5;
  MakeRef(lRef, varInteger, @lInt);
  AssertEquals('Type of the negated 5', varInteger, VarType(-Variant(lRef)));
  AssertEquals('5 negated', -5, Integer(-Variant(lRef)));
  AssertEquals('Type of not 5', varInteger, VarType(not Variant(lRef)));
  AssertEquals('not 5', not LongInt(5), Integer(not Variant(lRef)));
  lInt := 0;
  AssertEquals('Type of the negated 0', varInteger, VarType(-Variant(lRef)));
  AssertEquals('0 negated', 0, Integer(-Variant(lRef)));
  AssertEquals('Type of not 0', varInteger, VarType(not Variant(lRef)));
  AssertEquals('not 0', -1, Integer(not Variant(lRef)));
  MakeRef(lRef, varBoolean, @lBool);
  for lBool in Boolean do
    begin
    AssertEquals('Type of a negated boolean', varSmallInt, VarType(-Variant(lRef)));
    AssertEquals('Boolean negated', -Ord(Boolean(lBool)), Integer(-Variant(lRef)));
    AssertEquals('Type of not boolean', varBoolean, VarType(not Variant(lRef)));
    AssertEquals('not boolean', not Boolean(lBool), Boolean(not Variant(lRef)));
    end;
  lInner := 3;
  MakeRef(lRef, varVariant, @lInner);
  AssertEquals('Variant negated', -3, Integer(-Variant(lRef)));
  AssertEquals('not variant', not LongInt(3), Integer(not Variant(lRef)));
end;


{ TTestVariantCompare }

procedure TTestVariantCompare.SetUp;

begin
  inherited SetUp;
  Witness := IntToStr(12345);
  Promoting := TPromotingType.Create;
  Refusing := TRefusingType.Create;
  WrongCast := TWrongCastType.Create;
  WitnessType := TWitnessType.Create;
  StringPromoting := TStringPromotingType.Create;
  DefaultType := TDefaultType.Create;
  DefaultRefusing := TDefaultRefusingType.Create;
end;


procedure TTestVariantCompare.TearDown;

begin
  FreeAndNil(DefaultRefusing);
  FreeAndNil(DefaultType);
  FreeAndNil(StringPromoting);
  FreeAndNil(WitnessType);
  FreeAndNil(WrongCast);
  FreeAndNil(Refusing);
  FreeAndNil(Promoting);
  Witness := '';
  inherited TearDown;
end;


procedure TTestVariantCompare.AssertCompare(const aMessage: string; const aLeft, aRight: Variant; aOperation: TVarOp;
  aExpected: Boolean);

begin
  AssertEquals(aMessage, aExpected, Compare(aLeft, aRight, aOperation));
end;


procedure TTestVariantCompare.AssertCompareRaises(const aMessage: string; const aLeft, aRight: Variant; aOperation: TVarOp;
  aClass: ExceptClass);

var
  lRaised: TClass;

begin
  lRaised := nil;
  try
    Compare(aLeft, aRight, aOperation);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aMessage, aClass, lRaised);
end;


procedure TTestVariantCompare.AssertWitnessReleased(const aMessage: string; const aLeft, aRight: Variant; aClass: ExceptClass);

var
  lBefore: SizeInt;

begin
  lBefore := StringRefCount(Witness);
  AssertCompareRaises(aMessage, aLeft, aRight, opCmpEq, aClass);
  AssertEquals(aMessage + ': references to the cast value', lBefore, StringRefCount(Witness));
end;


procedure TTestVariantCompare.TestPromotion;

begin
  AssertCompare('Promoting 2 > refusing 1', Make(Promoting, 2), Make(Refusing, 1), opCmpGt, True);
  AssertCompare('Promoting 7 = 7', Make(Promoting, 7), 7, opCmpEq, True);
  AssertCompare('Refusing 1 < promoting 2', Make(Refusing, 1), Make(Promoting, 2), opCmpLt, True);
  AssertCompare('5 < promoting 7', 5, Make(Promoting, 7), opCmpLt, True);
end;


procedure TTestVariantCompare.TestRefusedPromotion;

begin
  AssertCompare('Refusing 3 < 5', Make(Refusing, 3), 5, opCmpLt, True);
  AssertCompare('5 < refusing 3', 5, Make(Refusing, 3), opCmpLt, False);
end;


procedure TTestVariantCompare.TestEmpty;

begin
  AssertCompare('Empty < promoting -7', Unassigned, Make(Promoting, -7), opCmpLt, True);
  AssertCompare('Promoting -7 > Empty', Make(Promoting, -7), Unassigned, opCmpGt, True);
  AssertCompare('Promoting 0 = Empty', Make(Promoting, 0), Unassigned, opCmpEq, False);
end;


procedure TTestVariantCompare.TestNull;

var
  lNull: Variant;
  lRef: TVarData;

begin
  AssertCompare('Null < promoting 3', Null, Make(Promoting, 3), opCmpLt, True);
  AssertCompare('Promoting 3 > Null', Make(Promoting, 3), Null, opCmpGt, True);
  lNull := Null;
  MakeRef(lRef, varVariant, @lNull);
  AssertCompare('Null by reference < array', Variant(lRef), VarArrayOf([1]), opCmpLt, True);
end;


procedure TTestVariantCompare.TestFmtBcd;

begin
  AssertCompare('Bcd 2 > promoting 1', MakeBcd('2'), Make(Promoting, 1), opCmpGt, True);
  AssertCompare('Bcd 2 = promoting 2', MakeBcd('2'), Make(Promoting, 2), opCmpEq, True);
  AssertCompare('Promoting 1 < Bcd 2', Make(Promoting, 1), MakeBcd('2'), opCmpLt, True);
  AssertCompare('Bcd 0 = Empty', MakeBcd('0'), Unassigned, opCmpEq, False);
  AssertCompare('Empty < Bcd -1', Unassigned, MakeBcd('-1'), opCmpLt, True);
end;


procedure TTestVariantCompare.TestUnregistered;

var
  lUnknown, lPromoting, lRefusing, lInt, lEmpty: TVarData;

begin
  lUnknown := MakeRaw(cUnregistered, 7);
  lPromoting := MakeRaw(Promoting.VarType, 3);
  lRefusing := MakeRaw(Refusing.VarType, 3);
  lInt := MakeRaw(varInteger, 3);
  lEmpty := MakeRaw(varEmpty, 0);
  AssertCompareRaises('Unregistered = promoting', Variant(lUnknown), Variant(lPromoting), opCmpEq, EVariantInvalidOpError);
  AssertCompareRaises('Unregistered < refusing', Variant(lUnknown), Variant(lRefusing), opCmpLt, EVariantInvalidOpError);
  AssertCompareRaises('Refusing < unregistered', Variant(lRefusing), Variant(lUnknown), opCmpLt, EVariantInvalidOpError);
  AssertCompareRaises('Unregistered = 3', Variant(lUnknown), Variant(lInt), opCmpEq, EVariantInvalidOpError);
  AssertCompareRaises('3 < unregistered', Variant(lInt), Variant(lUnknown), opCmpLt, EVariantInvalidOpError);
  AssertCompareRaises('Promoting = unregistered', Variant(lPromoting), Variant(lUnknown), opCmpEq, ECastAsked);
  AssertCompare('Empty < unregistered', Variant(lEmpty), Variant(lUnknown), opCmpLt, True);
  AssertCompare('Unregistered > Empty', Variant(lUnknown), Variant(lEmpty), opCmpGt, True);
end;


procedure TTestVariantCompare.TestReference;

var
  lUnknown, lUnknownRef, lPromoting, lPromotingRef, lRefusing, lNull, lNullRef: TVarData;

begin
  lUnknown := MakeRaw(cUnregistered, 7);
  MakeRef(lUnknownRef, varVariant, @lUnknown);
  lPromoting := MakeRaw(Promoting.VarType, 3);
  MakeRef(lPromotingRef, varVariant, @lPromoting);
  lRefusing := MakeRaw(Refusing.VarType, 3);
  lNull := MakeRaw(varNull, 0);
  MakeRef(lNullRef, varVariant, @lNull);
  AssertCompareRaises('Unregistered by reference = promoting', Variant(lUnknownRef), Variant(lPromoting), opCmpEq,
    EVariantInvalidOpError);
  AssertCompareRaises('Refusing < unregistered by reference', Variant(lRefusing), Variant(lUnknownRef), opCmpLt,
    EVariantInvalidOpError);
  AssertCompare('Null by reference < promoting', Variant(lNullRef), Variant(lPromoting), opCmpLt, True);
  AssertCompare('5 = promoting 3 by reference', 5, Variant(lPromotingRef), opCmpEq, False);
  AssertCompare('3 = promoting 3 by reference', 3, Variant(lPromotingRef), opCmpEq, True);
end;


procedure TTestVariantCompare.TestArray;

var
  lArray: Variant;

begin
  lArray := VarArrayOf([1]);
  AssertCompareRaises('Empty < array', Unassigned, lArray, opCmpLt, EVariantInvalidOpError);
  AssertCompareRaises('Array > Empty', lArray, Unassigned, opCmpGt, EVariantInvalidOpError);
  AssertCompareRaises('Empty = array', Unassigned, lArray, opCmpEq, EVariantInvalidOpError);
  AssertCompareRaises('Refusing < array', Make(Refusing, 3), lArray, opCmpLt, EVariantInvalidOpError);
  AssertCompareRaises('Array > refusing', lArray, Make(Refusing, 3), opCmpGt, EVariantInvalidOpError);
end;


procedure TTestVariantCompare.TestSameType;

begin
  AssertCompare('Promoting = promoting', Make(Promoting, 3), Make(Promoting, 3), opCmpEq, True);
  AssertCompareRaises('Refusing = refusing', Make(Refusing, 1), Make(Refusing, 1), opCmpEq, EVariantInvalidOpError);
end;


procedure TTestVariantCompare.TestWrongCast;

begin
  AssertCompareRaises('Cast to another type, left', Make(WrongCast, 1), 5, opCmpEq, EVariantTypeCastError);
  AssertCompareRaises('Cast to another type, right', 5, Make(WrongCast, 1), opCmpEq, EVariantTypeCastError);
  AssertCompareRaises('CastTo to another type, left', Make(WitnessType, 5), 5, opCmpEq, EVariantTypeCastError);
  AssertCompareRaises('CastTo to another type, right', 5, Make(WitnessType, 5), opCmpEq, EVariantTypeCastError);
end;


procedure TTestVariantCompare.TestDefaultCast;

var
  lRaised: TClass;
  lSum: Variant;

begin
  AssertCompareRaises('Default casts = 3', Make(DefaultType, 3), 3, opCmpEq, EVariantTypeCastError);
  AssertCompareRaises('3 < default casts', 3, Make(DefaultType, 3), opCmpLt, EVariantTypeCastError);
  AssertCompareRaises('Bcd = default casts', MakeBcd('2'), Make(DefaultType, 1), opCmpEq, EVariantTypeCastError);
  AssertCompareRaises('Promoting = default casts', Make(Promoting, 2), Make(DefaultType, 1), opCmpEq, EVariantTypeCastError);
  AssertCompareRaises('Default casts without promotion < 3', Make(DefaultRefusing, 1), 3, opCmpLt, EVariantTypeCastError);
  AssertCompareRaises('3 < default casts without promotion', 3, Make(DefaultRefusing, 1), opCmpLt, EVariantTypeCastError);
  lRaised := nil;
  try
    lSum := Make(DefaultType, 3) + 3;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised('Default casts + 3', EVariantTypeCastError, lRaised);
end;


procedure TTestVariantCompare.TestReleaseAfterCast;

begin
  AssertWitnessReleased('Exception in CompareOp', Make(StringPromoting, 1), Make(WitnessType, 5), ECompareReached);
  AssertWitnessReleased('Refused result of a cast', Make(WitnessType, 5), 5, EVariantTypeCastError);
end;


procedure TTestVariantCompare.TestCastOwnType;

var
  lSource: Variant;
  lDest: TVarData;

begin
  lSource := Make(DefaultType, 3);
  FillChar(lDest, SizeOf(lDest), 0);
  DefaultType.Cast(lDest, TVarData(lSource));
  AssertEquals('Type', DefaultType.VarType, lDest.vType);
  AssertEquals('Value', 3, lDest.vInteger);
end;


procedure TTestVariantCompare.TestCastToOtherType;

var
  lRaised: TClass;

begin
  lRaised := nil;
  try
    VarAsType(Make(DefaultType, 3), varInteger);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised('VarAsType', EVariantTypeCastError, lRaised);
end;


procedure TTestVariantCompare.TestCastToOwnType;

var
  lSource, lOther: Variant;
  lDest: TVarData;

begin
  lSource := Make(DefaultType, 3);
  lOther := 4;
  FillChar(lDest, SizeOf(lDest), 0);
  DefaultType.CastTo(lDest, TVarData(lSource), DefaultType.VarType);
  AssertEquals('Type of a cast to its own type', DefaultType.VarType, lDest.vType);
  AssertEquals('Value of a cast to its own type', 3, lDest.vInteger);
  lDest.vType := varEmpty;
  DefaultType.CastTo(lDest, TVarData(lOther), varInt64);
  AssertEquals('Type of a cast of another type', varInt64, lDest.vType);
  AssertEquals('Value of a cast of another type', 4, lDest.vInt64);
end;


initialization
  RegisterTests([TTestVariantOperators, TTestVariantCompare]);
end.
