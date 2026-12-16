{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ comparing a custom variant with a value of another type follows the
  promotion protocol, as the arithmetic operators do: the custom type's
  LeftPromotion or RightPromotion decides the type the other operand is cast
  to before CompareOp sees it; past the Null and Empty cases, a custom type
  that refuses is cast to a simple operand's type; a cast that yields another
  type than the one asked for is refused; two values of one type that refuses
  every promotion are not compared; where a promotion is refused, an array
  operand is refused before any cast to its type; an Empty operand is less
  than any value in the custom range; a type code in the custom range that
  names no registered type is not taken for a simple one; a reference to a
  variant (varVariant or varByRef) is compared as the variant it refers to;
  what a comparison casts is released; and
  TCustomVariantType's Cast refuses a value that is neither of its own type,
  of a registered custom type nor varAny, and its CastTo a value of its own
  type for another type }
program tvarcmppromo;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants, FmtBcd;

type
  { takes the default promotions: the other operand is cast to this type }
  TNumA = class(TCustomVariantType)
  public
    procedure Clear(var V: TVarData); override;
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
    procedure Cast(var Dest: TVarData; const Source: TVarData); override;
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const AVarType: TVarType); override;
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
    function LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
    function RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
  end;

  { refuses every promotion, so its CompareOp is never asked }
  TNumB = class(TNumA)
  public
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
    function LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
    function RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
  end;

  { takes the default promotions, but its Cast yields an Integer }
  TNumC = class(TNumA)
  public
    procedure Cast(var Dest: TVarData; const Source: TVarData); override;
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
  end;

  { refuses every promotion, and its CastTo yields the string Witness whatever
    is asked }
  TNumD = class(TNumB)
  public
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const AVarType: TVarType); override;
  end;

  { asks for the other operand as a string, and refuses to compare once it has
    been given Witness }
  TNumG = class(TNumA)
  public
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
    function RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
  end;

  { keeps TCustomVariantType's Cast, CastTo and promotions: a simple operand,
    cast to this type for its CompareOp, is refused by that Cast, and a value
    of this type cast to another type is refused by that CastTo }
  TNumE = class(TCustomVariantType)
  public
    procedure Clear(var V: TVarData); override;
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
  end;

  { refuses every promotion and keeps TCustomVariantType's CastTo: cast to a
    simple operand's type, its value is refused by that CastTo }
  TNumF = class(TNumE)
  public
    function LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
    function RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean; override;
  end;

  { raised by TNumA.Cast for an unregistered type code, so that a row can tell
    the cast was asked for, whatever the system's conversion would raise }
  ECastAsked = class(Exception);
  { raised by a CompareOp that the comparison must not reach }
  ECompareReached = class(Exception);
  { raised by a promotion asked for another operation than a comparison }
  EWrongOperation = class(Exception);

const
  { a type code in the custom range that no type is registered for }
  cUnregistered = $0200;

var
  NumA: TNumA;
  NumB: TNumB;
  NumC: TNumC;
  NumD: TNumD;
  NumE: TNumE;
  NumF: TNumF;
  NumG: TNumG;
  { a string made at run time, so that its reference count tells whether a
    comparison released the copies it made }
  Witness: AnsiString;

procedure TNumA.Clear(var V: TVarData);
begin
  SimplisticClear(V);
end;

procedure TNumA.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);
begin
  { the value is held in the record itself }
  Dest := Source;
end;

procedure TNumA.Cast(var Dest: TVarData; const Source: TVarData);
var
  i: Integer;
begin
  if Source.VType = cUnregistered then
    raise ECastAsked.Create('cast from an unregistered type code');
  i := Variant(Source);
  VarDataClear(Dest);
  Dest.VType := VarType;
  Dest.VInteger := i;
end;

procedure TNumA.CastTo(var Dest: TVarData; const Source: TVarData; const AVarType: TVarType);
var
  v: Variant;
begin
  v := Source.VInteger;
  VarDataClear(Dest);
  Variant(Dest) := VarAsType(v, AVarType);
end;

{ a type that reads only its own values }
function TNumA.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;
var
  l, r: Integer;
begin
  if (Left.VType <> VarType) or (Right.VType <> VarType) then
    raise EVariantTypeCastError.Create('operand not of this type');
  l := Left.VInteger;
  r := Right.VInteger;
  case Operation of
    opCmpEq: Result := l = r;
    opCmpNe: Result := l <> r;
    opCmpLt: Result := l < r;
    opCmpLe: Result := l <= r;
    opCmpGt: Result := l > r;
    opCmpGe: Result := l >= r;
  else
    Result := False;
  end;
end;

function TNumA.LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;
begin
  if Operation <> opCompare then
    raise EWrongOperation.Create('LeftPromotion not asked for opCompare');
  Result := inherited LeftPromotion(V, Operation, RequiredVarType);
end;

function TNumA.RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;
begin
  if Operation <> opCompare then
    raise EWrongOperation.Create('RightPromotion not asked for opCompare');
  Result := inherited RightPromotion(V, Operation, RequiredVarType);
end;

function TNumB.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;
begin
  raise ECompareReached.Create('CompareOp of a type that refused');
end;

function TNumB.LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;
begin
  if Operation <> opCompare then
    raise EWrongOperation.Create('LeftPromotion not asked for opCompare');
  RequiredVarType := VarType;
  Result := False;
end;

function TNumB.RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;
begin
  if Operation <> opCompare then
    raise EWrongOperation.Create('RightPromotion not asked for opCompare');
  RequiredVarType := VarType;
  Result := False;
end;

procedure TNumC.Cast(var Dest: TVarData; const Source: TVarData);
var
  i: Integer;
begin
  i := Variant(Source);
  VarDataClear(Dest);
  Dest.VType := varInteger;
  Dest.VInteger := i;
end;

function TNumC.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;
begin
  raise ECompareReached.Create('CompareOp given an operand of another type');
end;

procedure TNumD.CastTo(var Dest: TVarData; const Source: TVarData; const AVarType: TVarType);
begin
  VarDataClear(Dest);
  Variant(Dest) := Witness;
end;

function TNumG.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;
begin
  if (Right.VType <> varString) or (Right.VString <> Pointer(Witness)) then
    raise EVariantTypeCastError.Create('right operand not promoted to Witness');
  raise ECompareReached.Create('CompareOp after the promotion to Witness');
end;

function TNumG.RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;
begin
  if Operation <> opCompare then
    raise EWrongOperation.Create('RightPromotion not asked for opCompare');
  RequiredVarType := varString;
  Result := True;
end;

procedure TNumE.Clear(var V: TVarData);
begin
  SimplisticClear(V);
end;

procedure TNumE.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);
begin
  Dest := Source;
end;

function TNumE.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;
begin
  raise ECompareReached.Create('CompareOp given an operand its Cast refuses');
end;

function TNumF.LeftPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;
begin
  if Operation <> opCompare then
    raise EWrongOperation.Create('LeftPromotion not asked for opCompare');
  RequiredVarType := VarType;
  Result := False;
end;

function TNumF.RightPromotion(const V: TVarData; const Operation: TVarOp; out RequiredVarType: TVarType): Boolean;
begin
  if Operation <> opCompare then
    raise EWrongOperation.Create('RightPromotion not asked for opCompare');
  RequiredVarType := VarType;
  Result := False;
end;

function Make(aType: TCustomVariantType; aValue: Integer): Variant;
begin
  VarClear(Result);
  TVarData(Result).VType := aType.VarType;
  TVarData(Result).VInteger := aValue;
end;

var
  Failed: Integer;
  v: Variant;

procedure Check(aRow: Integer; const aName: string; aGot, aWant: Boolean);
begin
  if aGot <> aWant then
  begin
    WriteLn('row ', aRow, ' ', aName, ': got ', aGot, ', want ', aWant);
    if Failed = 0 then
      Failed := aRow;
  end;
end;

function Compare(const aLeft, aRight: Variant; aOp: TVarOp): Boolean;
begin
  case aOp of
    opCmpEq: Result := aLeft = aRight;
    opCmpLt: Result := aLeft < aRight;
    opCmpGt: Result := aLeft > aRight;
  else
    raise Exception.Create('no such comparison in this test');
  end;
end;

procedure Row(aRow: Integer; const aName: string; const aLeft, aRight: Variant; aOp: TVarOp; aWant: Boolean);
begin
  try
    Check(aRow, aName, Compare(aLeft, aRight, aOp), aWant);
  except
    on E: Exception do
    begin
      WriteLn('row ', aRow, ' ', aName, ': ', E.ClassName, ': ', E.Message);
      if Failed = 0 then
        Failed := aRow;
    end;
  end;
end;

{ an answer, or any exception but exactly aWant, fails the row }
procedure RowRaisesV(aRow: Integer; const aName: string; const aLeft, aRight: Variant; aOp: TVarOp;
  aWant: ExceptClass);
var
  lGot: Boolean;
begin
  try
    lGot := Compare(aLeft, aRight, aOp);
    WriteLn('row ', aRow, ' ', aName, ': answered ', lGot, ', want ', aWant.ClassName);
    if Failed = 0 then
      Failed := aRow;
  except
    on E: Exception do
      if E.ClassType <> aWant then
      begin
        WriteLn('row ', aRow, ' ', aName, ': ', E.ClassName, ': ', E.Message, ', want ', aWant.ClassName);
        if Failed = 0 then
          Failed := aRow;
      end;
  end;
end;

type
  { an operand: a type code and a value, as itself or behind a reference to a
    variant (varVariant or varByRef) }
  TOperand = record
    VarType: TVarType;
    Value: Integer;
    ByRef: Boolean;
  end;

function Op(aVarType: TVarType; aValue: Integer; aByRef: Boolean = False): TOperand;
begin
  Result.VarType := aVarType;
  Result.Value := aValue;
  Result.ByRef := aByRef;
end;

{ builds aOperand into aData, using aInner for the referred value }
procedure Build(const aOperand: TOperand; var aData, aInner: TVarData);
begin
  FillChar(aInner, SizeOf(aInner), 0);
  aInner.VType := aOperand.VarType;
  aInner.VInteger := aOperand.Value;
  if aOperand.ByRef then
  begin
    FillChar(aData, SizeOf(aData), 0);
    aData.VType := varVariant or varByRef;
    aData.VPointer := @aInner;
  end
  else
    aData := aInner;
end;

{ every operand built by hand, never copied: a copy of an unregistered type
  code raises before the comparison is reached; an answer, or any exception
  but exactly aWant, fails the row }
procedure RowRaises(aRow: Integer; const aName: string; const aLeft, aRight: TOperand; aOp: TVarOp;
  aWant: ExceptClass);
var
  lLeft, lLeftInner, lRight, lRightInner: TVarData;
begin
  Build(aLeft, lLeft, lLeftInner);
  Build(aRight, lRight, lRightInner);
  try
    RowRaisesV(aRow, aName, Variant(lLeft), Variant(lRight), aOp, aWant);
  finally
    lLeft.VType := varEmpty;
    lLeftInner.VType := varEmpty;
    lRight.VType := varEmpty;
    lRightInner.VType := varEmpty;
  end;
end;

{ as RowRaises, for a comparison that answers: anything but aWant fails }
procedure RowAnswers(aRow: Integer; const aName: string; const aLeft, aRight: TOperand; aOp: TVarOp;
  aWant: Boolean);
var
  lLeft, lLeftInner, lRight, lRightInner: TVarData;
begin
  Build(aLeft, lLeft, lLeftInner);
  Build(aRight, lRight, lRightInner);
  try
    Row(aRow, aName, Variant(lLeft), Variant(lRight), aOp, aWant);
  finally
    lLeft.VType := varEmpty;
    lLeftInner.VType := varEmpty;
    lRight.VType := varEmpty;
    lRightInner.VType := varEmpty;
  end;
end;

{ as RowRaisesV, where the comparison casts an operand to Witness: Witness's
  reference count must be what it was before, so the copy is released }
procedure RowNoRef(aRow: Integer; const aName: string; const aLeft, aRight: Variant; aWant: ExceptClass);
var
  lBefore, lAfter: SizeInt;
begin
  lBefore := StringRefCount(Witness);
  RowRaisesV(aRow, aName, aLeft, aRight, opCmpEq, aWant);
  lAfter := StringRefCount(Witness);
  if lAfter <> lBefore then
  begin
    WriteLn('row ', aRow, ' ', aName, ': Witness referenced ', lAfter, ' times after, ', lBefore, ' before');
    if Failed = 0 then
      Failed := aRow;
  end;
end;

{ a reference to Null is compared as Null, also with an array }
procedure RowRefNullArray(aRow: Integer);
var
  lNull, lRef: TVarData;
begin
  FillChar(lNull, SizeOf(lNull), 0);
  lNull.VType := varNull;
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.VType := varVariant or varByRef;
  lRef.VPointer := @lNull;
  Row(aRow, 'ref(Null) < VarArrayOf([1])', Variant(lRef), VarArrayOf([1]), opCmpLt, True);
end;

{ TCustomVariantType's Cast still copies a value of its own type }
procedure RowCastOwn(aRow: Integer);
var
  lSource: Variant;
  lDest: TVarData;
begin
  lSource := Make(NumE, 3);
  FillChar(lDest, SizeOf(lDest), 0);
  try
    NumE.Cast(lDest, TVarData(lSource));
    if (lDest.VType <> NumE.VarType) or (lDest.VInteger <> 3) then
    begin
      WriteLn('row ', aRow, ' E.Cast(E(3)): type ', lDest.VType, ' value ', lDest.VInteger);
      if Failed = 0 then
        Failed := aRow;
    end;
  except
    on E: Exception do
    begin
      WriteLn('row ', aRow, ' E.Cast(E(3)): ', E.ClassName, ': ', E.Message);
      if Failed = 0 then
        Failed := aRow;
    end;
  end;
  lDest.VType := varEmpty;
end;

{ TCustomVariantType's CastTo refuses a value of its own type for another
  type, also outside comparisons }
procedure RowCastToOther(aRow: Integer);
var
  lResult: Variant;
begin
  try
    lResult := VarAsType(Make(NumE, 3), varInteger);
    WriteLn('row ', aRow, ' VarAsType(E(3), varInteger): answered, want EVariantTypeCastError');
    if Failed = 0 then
      Failed := aRow;
  except
    on E: Exception do
      if E.ClassType <> EVariantTypeCastError then
      begin
        WriteLn('row ', aRow, ' VarAsType(E(3), varInteger): ', E.ClassName, ': ', E.Message,
          ', want EVariantTypeCastError');
        if Failed = 0 then
          Failed := aRow;
      end;
  end;
end;

{ TCustomVariantType's CastTo still copies a value of its own type asked for
  its own type, and still converts a value of another type }
procedure RowCastToOwn(aRow: Integer);
var
  lSource, lOther: Variant;
  lDest: TVarData;
begin
  lSource := Make(NumE, 3);
  lOther := 4;
  FillChar(lDest, SizeOf(lDest), 0);
  try
    NumE.CastTo(lDest, TVarData(lSource), NumE.VarType);
    if (lDest.VType <> NumE.VarType) or (lDest.VInteger <> 3) then
    begin
      WriteLn('row ', aRow, ' E.CastTo(E(3), E): type ', lDest.VType, ' value ', lDest.VInteger);
      if Failed = 0 then
        Failed := aRow;
    end;
    lDest.VType := varEmpty;
    NumE.CastTo(lDest, TVarData(lOther), varInt64);
    if (lDest.VType <> varInt64) or (lDest.VInt64 <> 4) then
    begin
      WriteLn('row ', aRow, ' E.CastTo(4, varInt64): type ', lDest.VType, ' value ', lDest.VInt64);
      if Failed = 0 then
        Failed := aRow;
    end;
  except
    on E: Exception do
    begin
      WriteLn('row ', aRow, ' E.CastTo: ', E.ClassName, ': ', E.Message);
      if Failed = 0 then
        Failed := aRow;
    end;
  end;
  lDest.VType := varEmpty;
end;

begin
  Failed := 0;
  Witness := IntToStr(12345);
  NumA := TNumA.Create;
  NumB := TNumB.Create;
  NumC := TNumC.Create;
  NumD := TNumD.Create;
  NumE := TNumE.Create;
  NumF := TNumF.Create;
  NumG := TNumG.Create;
  { a custom left operand: its RightPromotion casts the right one }
  Row(1, 'A(2) > B(1)', Make(NumA, 2), Make(NumB, 1), opCmpGt, True);
  Row(2, 'A(7) = 7', Make(NumA, 7), 7, opCmpEq, True);
  { the left one refuses: the right custom one's LeftPromotion casts the left }
  Row(3, 'B(1) < A(2)', Make(NumB, 1), Make(NumA, 2), opCmpLt, True);
  { a simple left operand: the right custom one's LeftPromotion casts it }
  Row(4, '5 < A(7)', 5, Make(NumA, 7), opCmpLt, True);
  { a custom one that refuses meets a simple one: it is cast to the simple type }
  Row(5, 'B(3) < 5', Make(NumB, 3), 5, opCmpLt, True);
  Row(6, '5 < B(3)', 5, Make(NumB, 3), opCmpLt, False);
  { Empty is less than any custom value, as it is less than any simple one;
    cast to TNumA, it would read as 0 }
  Row(7, 'Unassigned < A(-7)', Unassigned, Make(NumA, -7), opCmpLt, True);
  Row(8, 'A(-7) > Unassigned', Make(NumA, -7), Unassigned, opCmpGt, True);
  Row(9, 'A(0) = Unassigned', Make(NumA, 0), Unassigned, opCmpEq, False);
  { FMTBcd on the left of another custom type }
  Row(10, 'FMTBcd(2) > A(1)', VarFMTBcdCreate(StrToBcd('2')), Make(NumA, 1), opCmpGt, True);
  Row(11, 'FMTBcd(2) = A(2)', VarFMTBcdCreate(StrToBcd('2')), Make(NumA, 2), opCmpEq, True);
  Row(12, 'A(1) < FMTBcd(2)', Make(NumA, 1), VarFMTBcdCreate(StrToBcd('2')), opCmpLt, True);
  { an unregistered type code in the custom range is not taken for a simple
    one: on the left it is compared with nothing but Null and Empty, and on the
    right it is cast only if the registered type on the left asks for that in
    its RightPromotion (row 18: TNumA's cast is asked for, and refuses); rows
    16 and 17 answer the same without the promotion protocol }
  RowRaises(13, 'unregistered = A(3)', Op(cUnregistered, 7), Op(NumA.VarType, 3), opCmpEq, EVariantInvalidOpError);
  RowRaises(14, 'unregistered < B(3)', Op(cUnregistered, 7), Op(NumB.VarType, 3), opCmpLt, EVariantInvalidOpError);
  RowRaises(15, 'B(3) < unregistered', Op(NumB.VarType, 3), Op(cUnregistered, 7), opCmpLt, EVariantInvalidOpError);
  RowRaises(16, 'unregistered = 3', Op(cUnregistered, 7), Op(varInteger, 3), opCmpEq, EVariantInvalidOpError);
  RowRaises(17, '3 < unregistered', Op(varInteger, 3), Op(cUnregistered, 7), opCmpLt, EVariantInvalidOpError);
  RowRaises(18, 'A(3) = unregistered', Op(NumA.VarType, 3), Op(cUnregistered, 7), opCmpEq, ECastAsked);
  { a reference to a variant is compared as the variant it refers to }
  RowRaises(19, 'ref(unregistered) = A(3)', Op(cUnregistered, 7, True), Op(NumA.VarType, 3), opCmpEq,
    EVariantInvalidOpError);
  RowRaises(20, 'B(3) < ref(unregistered)', Op(NumB.VarType, 3), Op(cUnregistered, 7, True), opCmpLt,
    EVariantInvalidOpError);
  RowAnswers(21, 'ref(Null) < A(3)', Op(varNull, 0, True), Op(NumA.VarType, 3), opCmpLt, True);
  RowAnswers(22, '5 = ref(A(3))', Op(varInteger, 5), Op(NumA.VarType, 3, True), opCmpEq, False);
  RowAnswers(23, '3 = ref(A(3))', Op(varInteger, 3), Op(NumA.VarType, 3, True), opCmpEq, True);
  { Empty against an array is not a comparison with a custom value }
  RowRaisesV(24, 'Unassigned < VarArrayOf([1])', Unassigned, VarArrayOf([1]), opCmpLt, EVariantInvalidOpError);
  RowRaisesV(25, 'VarArrayOf([1]) > Unassigned', VarArrayOf([1]), Unassigned, opCmpGt, EVariantInvalidOpError);
  RowRaisesV(26, 'Unassigned = VarArrayOf([1])', Unassigned, VarArrayOf([1]), opCmpEq, EVariantInvalidOpError);
  { two values of one type: a type that promotes compares them, one that
    refuses every promotion does not }
  Row(27, 'A(3) = A(3)', Make(NumA, 3), Make(NumA, 3), opCmpEq, True);
  RowRaisesV(28, 'B(1) = B(1)', Make(NumB, 1), Make(NumB, 1), opCmpEq, EVariantInvalidOpError);
  { a cast that yields another type than the one asked for is refused, by the
    promotion of either side and by the cast to a simple operand's type }
  RowRaisesV(29, 'C(1) = 5', Make(NumC, 1), 5, opCmpEq, EVariantTypeCastError);
  RowRaisesV(30, '5 = C(1)', 5, Make(NumC, 1), opCmpEq, EVariantTypeCastError);
  RowRaisesV(31, 'D(5) = 5', Make(NumD, 5), 5, opCmpEq, EVariantTypeCastError);
  RowRaisesV(32, '5 = D(5)', 5, Make(NumD, 5), opCmpEq, EVariantTypeCastError);
  { FMTBcd is compared with Empty as any custom value is }
  Row(33, 'FMTBcd(0) = Unassigned', VarFMTBcdCreate(StrToBcd('0')), Unassigned, opCmpEq, False);
  Row(34, 'Unassigned < FMTBcd(-1)', Unassigned, VarFMTBcdCreate(StrToBcd('-1')), opCmpLt, True);
  { TCustomVariantType's Cast refuses a value it would have to convert by
    asking itself again }
  RowRaisesV(35, 'E(3) = 3', Make(NumE, 3), 3, opCmpEq, EVariantTypeCastError);
  RowRaisesV(36, '3 < E(3)', 3, Make(NumE, 3), opCmpLt, EVariantTypeCastError);
  { as it is for the arithmetic operators, which have asked the promotions all
    along }
  try
    v := Make(NumE, 3) + 3;
    WriteLn('row 37 E(3) + 3: answered, want EVariantTypeCastError');
    if Failed = 0 then
      Failed := 37;
  except
    on E: Exception do
      if E.ClassType <> EVariantTypeCastError then
      begin
        WriteLn('row 37 E(3) + 3: ', E.ClassName, ': ', E.Message, ', want EVariantTypeCastError');
        if Failed = 0 then
          Failed := 37;
      end;
  end;
  { a custom value that refuses meets an array: an array is compared with
    nothing, and the custom value is not cast to an array type }
  RowRaisesV(38, 'B(3) < VarArrayOf([1])', Make(NumB, 3), VarArrayOf([1]), opCmpLt, EVariantInvalidOpError);
  RowRaisesV(39, 'VarArrayOf([1]) > B(3)', VarArrayOf([1]), Make(NumB, 3), opCmpGt, EVariantInvalidOpError);
  { Empty is less than an unregistered type code in the custom range too, as
    in Delphi }
  RowAnswers(40, 'Unassigned < unregistered', Op(varEmpty, 0), Op(cUnregistered, 7), opCmpLt, True);
  RowAnswers(41, 'unregistered > Unassigned', Op(cUnregistered, 7), Op(varEmpty, 0), opCmpGt, True);
  { Null is handled as before, also against a custom value, in both orders;
    rows 42 and 43 answer the same without the promotion protocol }
  Row(42, 'Null < A(3)', Null, Make(NumA, 3), opCmpLt, True);
  Row(43, 'A(3) > Null', Make(NumA, 3), Null, opCmpGt, True);
  RowRefNullArray(44);
  { what a comparison casts is released when CompareOp raises after the
    promotion (row 45) and when the cast's result is refused (row 46) }
  RowNoRef(45, 'G(1) = D(5)', Make(NumG, 1), Make(NumD, 5), ECompareReached);
  RowNoRef(46, 'D(5) = 5', Make(NumD, 5), 5, EVariantTypeCastError);
  { answers the same without the change }
  RowCastOwn(47);
  { TCustomVariantType's CastTo refuses to convert a value of its own type to
    another type, which would ask it again: where another custom type's
    promotion asks for that (rows 48 and 51), where a type that refuses every
    promotion meets a simple operand (rows 49 and 52), and outside
    comparisons (row 50); it still copies a value of its own type for its own
    type and converts a value of another type (row 53) }
  RowRaisesV(48, 'FMTBcd(2) = E(1)', VarFMTBcdCreate(StrToBcd('2')), Make(NumE, 1), opCmpEq, EVariantTypeCastError);
  RowRaisesV(49, 'F(1) < 3', Make(NumF, 1), 3, opCmpLt, EVariantTypeCastError);
  RowCastToOther(50);
  RowRaisesV(51, 'A(2) = E(1)', Make(NumA, 2), Make(NumE, 1), opCmpEq, EVariantTypeCastError);
  RowRaisesV(52, '3 < F(1)', 3, Make(NumF, 1), opCmpLt, EVariantTypeCastError);
  RowCastToOwn(53);
  if Failed <> 0 then
    Halt(Failed);
  WriteLn('ok');
end.
