unit uttypes;

{$mode Delphi}

interface


implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Math, System.SysUtils, System.Types, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  Math, SysUtils, Types, punit;
{$ENDIF FPC_DOTTEDUNITS}

type
  TMyRecord = record
    Number: Integer;
    SmallNumber: Word;
    UseIt: Boolean;
  end;

  TMyPackedRecord = packed record
    Number: Integer;
    SmallNumber: Word;
    UseIt: Boolean;
  end;

function TestFromInteger : tteststring;
var
  arr: TBytes;
begin
  Arr:=[];
  Result:='';
  SetLength(arr, SizeOf(Integer));
  TBitConverter.From<Integer>(NtoLE(Integer(1038)), arr);
  if Not AssertEquals('Byte 0',14,arr[0]) then exit;
  if Not AssertEquals('Byte 1',4,arr[1]) then exit;
  if Not AssertEquals('Byte 2',0,arr[2]) then exit;
  if Not AssertEquals('Byte 3',0,arr[3]) then exit;
end;

function TestFromDouble : tteststring;

var
  arr: TBytes;

begin
  Result:='';
  Arr:=[];
  SetLength(arr, SizeOf(Double));
  TBitConverter.From<Double>(Double(3.14), arr);
  if Not AssertEquals('Double',Double(3.14),PDouble(@arr[0])^) then Exit;
end;

function TestFromTMyRecord : tteststring;

var
  arr: TBytes;
  rec: TMyRecord;
begin
  Result:='';
  Arr:=[];
  SetLength(arr, SizeOf(TMyRecord));

  rec := Default(TMyRecord);
  rec.Number := NToLE(LongInt(42));
  rec.SmallNumber := NToLE(Word(5));
  rec.UseIt := True;
  TBitConverter.From<TMyRecord>(rec, arr);

  if not AssertEquals('Byte 0',42,Arr[0]) then exit;
  if not AssertEquals('Byte 1',0,Arr[1]) then exit;
  if not AssertEquals('Byte 2',0,Arr[2]) then exit;
  if not AssertEquals('Byte 3',0,Arr[3]) then exit;
  if not AssertEquals('Byte 4',5,Arr[4]) then exit;
  if not AssertEquals('Byte 5',0,Arr[5]) then exit;
  if not AssertEquals('Byte 6',1,Arr[6]) then exit;
  if not AssertEquals('Byte 7',0,Arr[7]) then exit;
end;

function TestFromTMyPackedRecord : tteststring;

var
  arr: TBytes;
  rec: TMyPackedRecord;

begin
  Result:='';
  Arr:=[];
  SetLength(arr, SizeOf(TMyPackedRecord));

  rec := Default(TMyPackedRecord);
  rec.Number := NToLe(Integer(42));
  rec.SmallNumber := NToLe(Word(289));
  rec.UseIt := True;
  TBitConverter.From<TMyPackedRecord>(rec, arr);

  if not AssertEquals('Byte 0',42,Arr[0]) then exit;
  if not AssertEquals('Byte 1',0,Arr[1]) then exit;
  if not AssertEquals('Byte 2',0,Arr[2]) then exit;
  if not AssertEquals('Byte 3',0,Arr[3]) then exit;
  if not AssertEquals('Byte 4',33,Arr[4]) then exit;
  if not AssertEquals('Byte 5',1,Arr[5]) then exit;
  if not AssertEquals('Byte 6',1,Arr[6]) then exit;
end;

function TestFromAnsiChar : tteststring;

var
  arr: TBytes;
  c: AnsiChar;
begin
  Result:='';
  c := 'A';
  Arr:=[];
  SetLength(arr, SizeOf(c));
  TBitConverter.From<AnsiChar>(c, arr);

  if not AssertEquals('A',65,arr[0]) then exit;
end;

function TestFromUnicodeChar : tteststring;
var
  arr: TBytes;
  c: UnicodeChar;

begin
  Arr:=[];
  Result:='';
  c := 'A';
  Arr:=[];
  SetLength(arr, SizeOf(c));
  TBitConverter.From<UnicodeChar>(UnicodeChar(NToLE(Ord(c))), arr);

  if not AssertEquals('A(0)',65,arr[0]) then exit;
  if not AssertEquals('A(1)',0,arr[1]) then exit;
end;

function TestInToInteger : tteststring;
var
  arr: TBytes;
  num: Integer;
begin
  Result:='';
  arr := TArray<Byte>.Create(1, 0, 1, 0);

  num := TBitConverter.InTo<Integer>(arr, 0);
  num := LEToN(num);
  if not AssertEquals('num',65537,num) then exit;
end;

function TestInToDouble : tteststring;
var
  arr: TBytes;
  num: Double;
  tmp: Int64;
begin
  Result:='';
  arr := TArray<Byte>.Create($1C, $C7, $71, $1C, $C7, $71, $BC, $3F);

  num := TBitConverter.InTo<Double>(arr, 0);
  tmp := LEToN(PInt64(@num)^);
  num := PDouble(@tmp)^;

  if not assertequals('num', Double(0.1111111111111111111), num) then exit;

end;

function TestInToTMyRecord : tteststring;
var
  arr: TBytes;
  rec: TMyRecord;
begin
  Result:='';
  arr := TArray<Byte>.Create(66, 0, 0, 0, 15, 0, 0, 0);

  rec := TBitConverter.InTo<TMyRecord>(arr, 0);
  rec.Number := LEToN(rec.Number);
  rec.SmallNumber := LEToN(rec.SmallNumber);

  If not AssertEquals('rec.Number',66,rec.Number) then exit;
  If not AssertEquals('rec.SmallNumber',15, rec.SmallNumber) then exit;
  If not AssertEquals('rec.UseIt',False,Rec.UseIt) then exit;
end;

function TestInToTMyPackedRecord : tteststring;
var
  arr: TBytes;
  rec: TMyPackedRecord;
begin
  Result:='';
  arr := TArray<Byte>.Create(255, 1, 0, 0, 15, 0, 1);

  rec := TBitConverter.InTo<TMyPackedRecord>(arr, 0);
  rec.Number := LEToN(rec.Number);
  rec.SmallNumber := LEToN(rec.SmallNumber);

  if not AssertEquals('rec.Number', 511, rec.Number) then exit;
  if not AssertEquals('rec.SmallNumber', 15, rec.SmallNumber) then exit;
  if not AssertEquals('rec.UseIt', True, rec.UseIt) then exit;
end;

function TestInToAnsiChar : tteststring;
var
  arr: TBytes;
  c: AnsiChar;
begin
  Result:='';
  arr := TArray<Byte>.Create(65);

  c := TBitConverter.InTo<AnsiChar>(arr, 0);

  if not AssertEquals('C','A',c) then exit;
end;

function TestInToUnicodeChar : tteststring;
var
  arr: TBytes;
  c: UnicodeChar;
begin
  Result:='';
  arr := TArray<Byte>.Create(66, 0);

  c := TBitConverter.InTo<UnicodeChar>(arr, 0);
  c := UnicodeChar(LEToN(Ord(c)));

  if not AssertEquals('c','B',C) then exit;
end;

Function TestFromIntegerOffset : TTestString;
var
  arr: TBytes;

begin
  Result:='';
  Arr:=[];
  SetLength(arr, SizeOf(Integer) + 2);
  TBitConverter.From<Integer>(NToLE(Integer(257)), arr, 2);

  if not AssertEquals('Byte 0',0,Arr[0]) then exit;
  if not AssertEquals('Byte 1',0,Arr[1]) then exit;
  if not AssertEquals('Byte 2',1,Arr[2]) then exit;
  if not AssertEquals('Byte 3',1,Arr[3]) then exit;
  if not AssertEquals('Byte 4',0,Arr[4]) then exit;
  if not AssertEquals('Byte 5',0,Arr[5]) then exit;
end;

Function TestInToIntegerOffset : ttestString;
var
  arr: TBytes;
  num: Integer;
begin
  Result:='';
  arr := TArray<Byte>.Create(2, 0, 2, 0, 1, 0, 2, 0);

  num := TBitConverter.InTo<Integer>(arr, 2);
  num := LEToN(num);

  if Not AssertEquals('num',65538,num) then exit;
end;


function ToString(const pt: TPointF): tteststring;
begin
  WriteStr(result, '(', pt.x, ', ', pt.y, ')');
end;

function SamePoint(const a, b: TPointF; eps: single = 0): boolean;
begin
  result := SameValue(a.x, b.x, eps) and SameValue(a.y, b.y, eps);
end;

function TestTPointF_Angle_AngleCosine : tteststring;
type
  TestRec = record
    a, b: TPointF;
    anBaOx, cosAnAB: single;
  end;

const
  Tests: array[0 .. 1] of TestRec =
  (
    (a: (x: 1; y: -2); b: (x: 3; y: 4); anBaOx: -1.892546892; cosAnAB: -1 / sqrt(5)),
    (a: (x: 1; y: 2); b: (x: 3; y: 4); anBaOx: -3 * pi / 4; cosAnAB: 11 / (5 * sqrt(5)))
  );

var
  t: TestRec;
  gotAnBaOx, gotCosAnAB: single;
  msg: string;

begin
  Result:='';
  for t in Tests do
    begin
    gotAnBaOx := t.a.Angle(t.b);
    if not SameValue(gotAnBaOx, t.anBaOx) then
      begin
      WriteStr(msg, 'TPointF', ToString(t.a), '.Angle', ', ', ToString(t.b), ' = ', gotAnBaOx, ', expected ', t.anBaOx, '.');
      Fail(msg);
      exit;
      end;

    gotCosAnAB := t.a.AngleCosine(t.b);
    if not SameValue(gotCosAnAB, t.cosAnAB) then
      begin
      WriteStr(msg, 'TPointF', ToString(t.a), '.AngleCosine', ToString(t.b), ' = ', gotCosAnAB, ', expected ', t.cosAnAB, '.');
      Fail(msg);
      exit;
      end;
    end;
end;

function TestTPointF_MidPoint : TTestString;
type
  TestRec = record
    a, b, mid: TPointF;
  end;

const
  Tests: array[0 .. 0] of TestRec =
  (
    (a: (x: 1; y: 2); b: (x: 3; y: 4); mid: (x: 2; y: 3))
  );

var
  t: TestRec;
  gotMid: TPointF;
  msg: string;

begin
  Result:='';
  for t in Tests do
    begin
    gotMid := t.a.MidPoint(t.b);
    if not SamePoint(gotMid, t.mid) then
      begin
      WriteStr(msg, 'TPointF', ToString(t.a), '.MidPoint', ToString(t.b), ' = ', ToString(gotMid), ', expected ', ToString(t.mid), '.');
      Fail(msg);
      exit;
      end;
    end;
end;

function TestTPointF_PointInCircle : TTestString;

type
  TestRec = record
    center: TPointF;
    radius: float;
    point: TPointF;
    PiC: boolean;
  end;

const
  Tests: array[0 .. 16] of TestRec =
  (
    (center: (x: 10; y: 20); radius: 0;    point: (x: 10; y: 20); PiC: false),
    (center: (x: 10; y: 20); radius: 2;    point: (x: 12; y: 20); PiC: false),
    (center: (x: 10; y: 20); radius: 2;    point: (x:  8; y: 20); PiC: false),
    (center: (x: 10; y: 20); radius: 2;    point: (x: 10; y: 22); PiC: false),
    (center: (x: 10; y: 20); radius: 2;    point: (x: 10; y: 18); PiC: false),
    (center: (x: 10; y: 20); radius: 2;    point: (x: 10 + sqrt(2.01); y: 20 + sqrt(2.01)); PiC: false),
    (center: (x: 10; y: 20); radius: 2;    point: (x: 10 - sqrt(2.01); y: 20 + sqrt(2.01)); PiC: false),
    (center: (x: 10; y: 20); radius: 2;    point: (x: 10 - sqrt(2.01); y: 20 - sqrt(2.01)); PiC: false),
    (center: (x: 10; y: 20); radius: 2;    point: (x: 10 + sqrt(2.01); y: 20 - sqrt(2.01)); PiC: false),
    (center: (x: 10; y: 20); radius: 2.02; point: (x: 12; y: 20); PiC: true),
    (center: (x: 10; y: 20); radius: 2.02; point: (x:  8; y: 20); PiC: true),
    (center: (x: 10; y: 20); radius: 2.02; point: (x: 10; y: 22); PiC: true),
    (center: (x: 10; y: 20); radius: 2.02; point: (x: 10; y: 18); PiC: true),
    (center: (x: 10; y: 20); radius: 2.02; point: (x: 10 + sqrt(2.01); y: 20 + sqrt(2.01)); PiC: true),
    (center: (x: 10; y: 20); radius: 2.02; point: (x: 10 - sqrt(2.01); y: 20 + sqrt(2.01)); PiC: true),
    (center: (x: 10; y: 20); radius: 2.02; point: (x: 10 - sqrt(2.01); y: 20 - sqrt(2.01)); PiC: true),
    (center: (x: 10; y: 20); radius: 2.02; point: (x: 10 + sqrt(2.01); y: 20 - sqrt(2.01)); PiC: true)
  );

var
  t: TestRec;
  gotPiC: boolean;
  msg: string;

begin
  Result:='';
  for t in Tests do
    begin
      gotPiC := TPointF.PointInCircle(t.point, t.center, t.radius);
      if gotPiC <> t.PiC then
        begin
        WriteStr(msg, 'TPointF.PointInCircle(', ToString(t.point), ', ', ToString(t.center), ', ', t.radius, ') = ', pChar('-+')[ord(gotPiC)], ', expected ', pChar('-+')[ord(t.PiC)], '.');
        Fail(msg);
        exit;
        end;
    end;
end;

function TestTPointF_Rotate: TTestString;
type
  TestRec = record
    point: TPointF;
    angle: float;
    rotated: TPointF;
  end;

const
  Tests: array[0 .. 1] of TestRec =
  (
    (point: (x: 1; y: 2); angle: 2 * pi + 1; rotated: (x: -1.142639637; y: 1.92207551)),
    (point: (x: 1; y: 2); angle: 2 * pi - 1; rotated: (x: 2.22324419; y: 0.2391340137))
  );

var
  t: TestRec;
  got: TPointF;
  msg: string;

begin
  Result:='';
  for t in Tests do
    begin
    got := t.point.Rotate(t.angle);
    if not SamePoint(got, t.rotated) then
      begin
      WriteStr(msg, 'TPointF', ToString(t.point), '.Rotate(', t.angle, ') = ', ToString(got), ', expected ', ToString(t.rotated), '.');
      Fail(msg);
      exit;
      end;
  end;
end;

function TestTPointF_Reflect : TTestString;
type
  TestRec = record
    point, normal, reflected: TPointF;
  end;

const
  Tests: array[0 .. 1] of TestRec =
  (
    (point: (x: 1; y: 2); normal: (x: sqrt(2) / 2; y: sqrt(2) / 2); reflected: (x: -2; y: -1)),
    (point: (x: 1; y: 2); normal: (x: -sqrt(2) / 2; y: sqrt(2) / 2); reflected: (x: 2; y: 1))
  );

var
  t: TestRec;
  got: TPointF;
  msg: string;

begin
  Result:='';
  for t in Tests do
    begin
    got := t.point.Reflect(t.normal);
    if not SamePoint(got, t.reflected) then
      begin
      WriteStr(msg, 'TPointF', ToString(t.point), '.Reflect', ToString(t.normal), ' = ', ToString(got), ', expected ', ToString(t.reflected), '.');
      Fail(msg);
      exit;
      end;
    end;
end;

function TestTRectF_CenterAt: TTestString;

var
  R,R1,R2 : TRectF;

begin
  Result:='';
  R1:=TRectF.Create(0,0,10,10);
  R2:=TRectF.Create(40,40,60,60);
  R:=R1.CenterAt(R2);
  if not AssertEquals('Top',45,R.Top) then exit;
  if not AssertEquals('Left',45,R.Left) then exit;
  if not AssertEquals('Bottom',55,R.Bottom) then exit;
  if not AssertEquals('Right',55,R.Right) then exit;
end;

function TestCenterPoint: TTestString;

var
  lPoint: TPoint;

begin
  Result:='';
  lPoint:=CenterPoint(Rect(1,3,3,1));
  if not AssertEquals('tw13872: small X',2,lPoint.X) then exit;
  if not AssertEquals('tw13872: small Y',2,lPoint.Y) then exit;
  lPoint:=CenterPoint(Rect(2000000000,-2000000000,2000000002,-2000000002));
  if not AssertEquals('tw13872: large X',2000000001,lPoint.X) then exit;
  if not AssertEquals('tw13872: large Y',-2000000001,lPoint.Y) then exit;
  lPoint:=CenterPoint(Rect(-2000000000,2000000000,2000000002,-2000000002));
  if not AssertEquals('tw13872: X with different signs',1,lPoint.X) then exit;
  if not AssertEquals('tw13872: Y with different signs',-1,lPoint.Y) then exit;
end;


function TestNullPtrAssign: TTestString;

var
  lObject: TObject;
  lPointer: Pointer;

begin
  Result:='';
  lObject:=TObject(1);
  lObject:=nullptr;
  if not AssertTrue('nullptr sets an object to nil',Pointer(lObject)=nil) then exit;
  lPointer:=Pointer(1);
  lPointer:=nullptr;
  if not AssertTrue('nullptr sets a pointer to nil',lPointer=nil) then exit;
end;


function TestNullPtrCompare: TTestString;

begin
  Result:='';
  if not AssertTrue('nullptr = nil',nullptr=nil) then exit;
  if not AssertTrue('nullptr = object',nullptr=TObject(nil)) then exit;
  if not AssertTrue('nil = nullptr',nil=nullptr) then exit;
  if not AssertTrue('object = nullptr',TObject(nil)=nullptr) then exit;
  if not AssertFalse('nullptr <> nil',nullptr<>nil) then exit;
  if not AssertFalse('nullptr <> object',nullptr<>TObject(nil)) then exit;
  if not AssertFalse('nil <> nullptr',nil<>nullptr) then exit;
  if not AssertFalse('object <> nullptr',TObject(nil)<>nullptr) then exit;
end;


type
  TChildObject = class
  public
    class var InstanceCount: Integer;
    // Counts the instance
    constructor Create;
    destructor Destroy; override;
  end;

  TParentObject = class
  private
    FChild: TScoped<TChildObject>;
  public
    class var InstanceCount: Integer;
    // Counts the instance and creates a scoped child
    constructor Create;
    destructor Destroy; override;
    // Returns the scoped child
    function Child: TChildObject;
  end;

constructor TChildObject.Create;

begin
  Inc(InstanceCount);
end;


destructor TChildObject.Destroy;

begin
  Dec(InstanceCount);
  inherited Destroy;
end;


constructor TParentObject.Create;

begin
  Inc(InstanceCount);
  FChild.Assign(TChildObject.Create);
end;


destructor TParentObject.Destroy;

begin
  Dec(InstanceCount);
  inherited Destroy;
end;


function TParentObject.Child: TChildObject;

begin
  Result:=FChild.Get;
end;


// Checks the number of parent and child instances
function CheckInstances(const aMsg: string; aCount: Integer): Boolean;

begin
  Result:=AssertEquals(aMsg+', parents',aCount,TParentObject.InstanceCount)
          and AssertEquals(aMsg+', children',aCount,TChildObject.InstanceCount);
end;


// Uses the Assign method of a local TScoped
procedure ScopedAssign;

var
  lScoped: TScoped<TParentObject>;

begin
  lScoped.Assign(TParentObject.Create);
  CheckInstances('Assign, in scope',1);
  AssertTrue('Assign, Get returns the object',Assigned(lScoped.Get.Child));
end;


// Assigns an object to a local TScoped
procedure ScopedFromObject;

var
  lScoped: TScoped<TParentObject>;

begin
  lScoped:=TParentObject.Create;
  CheckInstances('operator from object, in scope',1);
  AssertTrue('operator from object, Get returns the object',Assigned(lScoped.Get.Child));
end;


// Assigns a local TScoped to an object
procedure ScopedToObject;

var
  lScoped: TScoped<TParentObject>;
  lObject: TParentObject;

begin
  lScoped.Assign(TParentObject.Create);
  lObject:=lScoped;
  CheckInstances('operator to object, in scope',1);
  AssertTrue('operator to object returns the object',lObject=lScoped.Get);
  AssertTrue('operator to object, child',Assigned(lObject.Child));
end;


function TestScoped: TTestString;

begin
  Result:='';
  TParentObject.InstanceCount:=0;
  TChildObject.InstanceCount:=0;
  ScopedAssign;
  if not CheckInstances('Assign, after the scope',0) then exit;
  ScopedFromObject;
  if not CheckInstances('operator from object, after the scope',0) then exit;
  ScopedToObject;
  if not CheckInstances('operator to object, after the scope',0) then exit;
end;


Procedure RegisterTypesTests;

Var
  P,P2 : PSuite;

begin
  P2:=AddSuite('Types');
  P:=AddSuite('Bitconverter',p2);

  AddTest('TestFromInteger',TestFromInteger,P);

  AddTest('TestFromDouble',TestFromDouble,P);
  AddTest('TestFromTMyRecord',TestFromTMyRecord,P);
  AddTest('TestFromTMyPackedRecord',TestFromTMyPackedRecord,P);
  AddTest('TestFromAnsiChar',TestFromAnsiChar,P);
  AddTest('TestFromUnicodeChar',TestFromUnicodeChar,P);

  {* testing TBitConverter.InTo<T> *}
  AddTest('TestInToInteger',TestInToInteger,P);
  AddTest('TestInToDouble',TestInToDouble,P);
  AddTest('TestInToTMyRecord',TestInToTMyRecord,P);
  AddTest('TestInToTMyPackedRecord',TestInToTMyPackedRecord,P);
  AddTest('TestInToAnsiChar',TestInToAnsiChar,P);
  AddTest('TestInToUnicodeChar',TestInToUnicodeChar,P);

  {* testing offset *}
  AddTest('TestFromIntegerOffset',TestFromIntegerOffset,P);
  AddTest('TestInToIntegerOffset',TestInToIntegerOffset,P);

  P:=AddSuite('TPointF',p2);
  AddTest('Angle_AngleCosine',TestTPointF_Angle_AngleCosine,P);
  AddTest('MidPoint',TestTPointF_MidPoint,P);
  AddTest('PointInCircle',TestTPointF_PointInCircle,P);
  AddTest('Rotate',TestTPointF_Rotate,P);
  AddTest('Reflect',TestTPointF_Reflect,P);
  P:=AddSuite('TRectF',p2);
  AddTest('CenterAt',TestTRectF_CenterAt,P);
  AddTest('CenterPoint',TestCenterPoint,P2);
  AddTest('Scoped',TestScoped,P2);
  P:=AddSuite('NullPtr',p2);
  AddTest('Assign',TestNullPtrAssign,P);
  AddTest('Compare',TestNullPtrCompare,P);

end;

initialization
  RegisterTypesTests;

end.
