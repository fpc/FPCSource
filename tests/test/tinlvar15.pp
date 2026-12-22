{ inline variables: a procedural value of a function type that initializes an inferred
  variable, a "for var" bound or a "for var .. in" collection is called, as in Delphi; the
  result of a call is not called again, and a procedure is not called }
program tinlvar15;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch functionreferences}

type
  TGenFunc<T> = reference to function: T;
  TCheck = function: LongInt of object;
  TPlainFunc = function: LongInt;
  TRefFunc = reference to function: LongInt;
  TMaker = function: TCheck of object;
  PCheck = ^TCheck;
  TProcM = procedure of object;
  TRefProc = reference to procedure;
  TWithDefault = function(aValue: LongInt = 5): LongInt of object;
  TIntArr = array of LongInt;
  TGetArr = function: TIntArr of object;

  TCounter = class
    Calls: LongInt;
    MakerCalls: LongInt;
    FCheck: TCheck;
    function Check: LongInt;
    function MakeCheck: TCheck;
    procedure Touch;
    function Twice(aValue: LongInt): LongInt;
    function GetCheckProp: TCheck;
    function GetArr: TIntArr;
    function GetIndexed(aIndex: LongInt): TCheck;
    property CheckProp: TCheck read FCheck;
    property CheckGetter: TCheck read GetCheckProp;
    property Indexed[aIndex: LongInt]: TCheck read GetIndexed;
  end;

  TCheckArr = array of TCheck;
  PCheckCell = ^TCheck;

  TGen = class
    class function Run<T>(const aValue: T): LongInt;
  end;

  TRec = record
    Check: TCheck;
  end;

var
  gCounter: TCounter;
  gPlainCalls: LongInt;
  gGetCalls: LongInt;
  gFailed: LongInt;

function TCounter.Check: LongInt;
begin
  Inc(Calls);
  Result := 7;
end;

function TCounter.MakeCheck: TCheck;
begin
  Inc(MakerCalls);
  Result := Check;
end;

procedure TCounter.Touch;
begin
  Inc(Calls);
end;

function TCounter.Twice(aValue: LongInt): LongInt;
begin
  Inc(Calls);
  Result := 2 * aValue;
end;

function TCounter.GetCheckProp: TCheck;
begin
  Inc(MakerCalls);
  Result := FCheck;
end;

function TCounter.GetArr: TIntArr;
begin
  Inc(Calls);
  SetLength(Result, 3);
  Result[0] := 1;
  Result[1] := 2;
  Result[2] := 4;
end;

function TCounter.GetIndexed(aIndex: LongInt): TCheck;
begin
  Inc(MakerCalls);
  Result := FCheck;
end;

function PlainCount: LongInt;
begin
  Inc(gPlainCalls);
  Result := 9;
end;

function GetCheck: TCheck;
begin
  Inc(gGetCalls);
  Result := gCounter.Check;
end;

{ a value of the type parameter keeps that type, as the generic's template does }
class function TGen.Run<T>(const aValue: T): LongInt;
begin
  var lX := aValue;
  Result := SizeOf(lX);
end;

function MakeRec: TRec;
begin
  Inc(gGetCalls);
  Result.Check := gCounter.Check;
end;

function MakeArr: TCheckArr;
begin
  Inc(gGetCalls);
  SetLength(Result, 1);
  Result[0] := gCounter.Check;
end;

var
  gCell: PCheckCell;

function GetCell: PCheckCell;
begin
  Inc(gGetCalls);
  gCell^ := gCounter.Check;
  Result := gCell;
end;

function GetPlainPtr: Pointer;
begin
  Inc(gGetCalls);
  Result := @PlainCount;
end;

procedure Reset;
begin
  gCounter.Calls := 0;
  gCounter.MakerCalls := 0;
  gPlainCalls := 0;
  gGetCalls := 0;
end;

procedure Expect(const aName: string; aOk: Boolean);
begin
  if not aOk then
    begin
      WriteLn('FAIL ', aName, ': calls=', gCounter.Calls + gPlainCalls, ' maker=', gCounter.MakerCalls,
        ' get=', gGetCalls);
      Inc(gFailed);
    end;
end;

procedure Values;
var
  lCheck: TCheck;
  lFunc: TPlainFunc;
  lRef: TRefFunc;
  lGenRef: TGenFunc<LongInt>;
  lRec: TRec;
  lArr: array[0..1] of TCheck;
  lP: PCheck;
  lPtr: Pointer;
  lDefault: TWithDefault;
begin
  lCheck := gCounter.Check;
  Reset;
  var lA := lCheck;
  Expect('method pointer variable', (gCounter.Calls = 1) and (SizeOf(lA) = SizeOf(LongInt)) and (lA = 7));
  { two uses of the variable do not call again }
  if lA <> 0 then
    lA := lA + lA;
  Expect('method pointer variable, used', (gCounter.Calls = 1) and (lA = 14));

  lFunc := PlainCount;
  Reset;
  var lB := lFunc;
  Expect('plain procedural variable', (gPlainCalls = 1) and (lB = 9));

  lRef := PlainCount;
  Reset;
  var lC := lRef;
  Expect('function reference variable', (gPlainCalls = 1) and (lC = 9));

  lGenRef := PlainCount;
  Reset;
  var lD := lGenRef;
  Expect('generic function reference variable', (gPlainCalls = 1) and (lD = 9));

  lRec.Check := gCounter.Check;
  Reset;
  var lE := lRec.Check;
  Expect('record field', (gCounter.Calls = 1) and (lE = 7));

  gCounter.FCheck := gCounter.Check;
  Reset;
  var lF := gCounter.FCheck;
  Expect('class field', (gCounter.Calls = 1) and (lF = 7));

  Reset;
  var lG := gCounter.CheckProp;
  Expect('property read from a field', (gCounter.Calls = 1) and (lG = 7));

  Reset;
  var lH := gCounter.CheckGetter;
  Expect('property read through a getter', (gCounter.Calls = 1) and (gCounter.MakerCalls = 1) and (lH = 7));

  lArr[0] := gCounter.Check;
  lArr[1] := gCounter.Check;
  Reset;
  var lI := lArr[1];
  Expect('array element', (gCounter.Calls = 1) and (lI = 7));

  New(lP);
  lP^ := gCounter.Check;
  Reset;
  var lJ := lP^;
  Expect('dereferenced pointer', (gCounter.Calls = 1) and (lJ = 7));
  Dispose(lP);

  lPtr := @PlainCount;
  Reset;
  var lK := TPlainFunc(lPtr);
  Expect('typecast to a procedural type', (gPlainCalls = 1) and (lK = 9));

  lDefault := gCounter.Twice;
  Reset;
  var lL := lDefault;
  Expect('function variable with a defaulted parameter', (gCounter.Calls = 1) and (lL = 10));
end;

procedure Compound;
var
  lCheck: TCheck;
begin
  { a field, an element, a dereference or a typecast of a call's result is a value }
  Reset;
  var lA := MakeRec.Check;
  Expect('field of a call result', (gGetCalls = 1) and (gCounter.Calls = 1) and (lA = 7));
  Reset;
  var lB := MakeArr[0];
  Expect('element of a call result', (gGetCalls = 1) and (gCounter.Calls = 1) and (lB = 7));
  New(gCell);
  Reset;
  var lC := GetCell^;
  Expect('dereference of a call result', (gGetCalls = 1) and (gCounter.Calls = 1) and (lC = 7));
  Dispose(gCell);
  Reset;
  var lD := TPlainFunc(GetPlainPtr());
  Expect('typecast of a call result', (gGetCalls = 1) and (gPlainCalls = 1) and (lD = 9));
  gCounter.FCheck := gCounter.Check;
  Reset;
  var lE := gCounter.Indexed[3];
  Expect('indexed property', (gCounter.MakerCalls = 1) and (gCounter.Calls = 1) and (lE = 7));
  lCheck := gCounter.Check;
  Reset;
  var lF := if gCounter <> nil then lCheck else lCheck;
  Expect('conditional expression', (gCounter.Calls = 1) and (lF = 7));
  Reset;
  const lG = lCheck;
  Expect('inline constant', (gCounter.Calls = 1) and (lG = 7));
  Reset;
  Expect('value of a type parameter', (TGen.Run<TCheck>(lCheck) = SizeOf(TCheck)) and (gCounter.Calls = 0));
end;

procedure NotCalledAgain;
var
  lMaker: TMaker;
begin
  { a call's result is not called again: the variable has the procedural type }
  Reset;
  var lA := GetCheck;
  Expect('function returning a procedural type', (gGetCalls = 1) and (gCounter.Calls = 0) and (SizeOf(lA) = SizeOf(TCheck)));
  Reset;
  var lB := GetCheck();
  Expect('function returning a procedural type, with ()', (gGetCalls = 1) and (gCounter.Calls = 0) and (SizeOf(lB) = SizeOf(TCheck)));
  Reset;
  var lC := gCounter.MakeCheck;
  Expect('method returning a procedural type', (gCounter.MakerCalls = 1) and (gCounter.Calls = 0) and (SizeOf(lC) = SizeOf(TCheck)));
  { a procedural variable returning a procedural type is called once }
  lMaker := gCounter.MakeCheck;
  Reset;
  var lD := lMaker;
  Expect('procedural variable returning a procedural type', (gCounter.MakerCalls = 1) and (gCounter.Calls = 0) and (SizeOf(lD) = SizeOf(TCheck)));
  if lD() <> 7 then
    Expect('procedural variable returning a procedural type, its value', False);
end;

procedure Procedures;
var
  lProc: TProcM;
  lRefProc: TRefProc;
  lCheck: TCheck;
begin
  { a procedure is not called: the variable has the procedural type }
  lProc := gCounter.Touch;
  Reset;
  var lA := lProc;
  Expect('procedure variable', (gCounter.Calls = 0) and (SizeOf(lA) = SizeOf(TProcM)));
  lA();
  Expect('procedure variable, called', gCounter.Calls = 1);

  lRefProc := gCounter.Touch;
  Reset;
  var lB := lRefProc;
  Expect('reference to procedure variable', gCounter.Calls = 0);
  lB();
  Expect('reference to procedure variable, called', gCounter.Calls = 1);

  { a typed variable and the address are unchanged }
  lCheck := gCounter.Check;
  Reset;
  var lC: TCheck := lCheck;
  Expect('typed procedural variable', (gCounter.Calls = 0) and (SizeOf(lC) = SizeOf(TCheck)));
  Reset;
  var lD: LongInt := lCheck;
  Expect('typed integer variable', (gCounter.Calls = 1) and (lD = 7));
  Reset;
  var lE := @lCheck;
  Expect('address of a procedural variable', (gCounter.Calls = 0) and (SizeOf(lE) = SizeOf(Pointer)));
end;

procedure Loops;
var
  lFunc: TPlainFunc;
  lGet: TGetArr;
  lSum: LongInt;
begin
  lFunc := PlainCount;
  lSum := 0;
  Reset;
  for var lI := lFunc to 10 do
    Inc(lSum, lI);
  Expect('for var bound', (gPlainCalls = 1) and (lSum = 19));

  lSum := 0;
  Reset;
  for var lI := 11 downto lFunc do
    Inc(lSum);
  Expect('for var downto bound', (gPlainCalls = 1) and (lSum = 3));

  lGet := gCounter.GetArr;
  lSum := 0;
  Reset;
  for var lE in lGet do
    Inc(lSum, lE);
  Expect('for var in collection', (gCounter.Calls = 1) and (lSum = 7));
end;

begin
  gCounter := TCounter.Create;
  Values;
  Compound;
  NotCalledAgain;
  Procedures;
  Loops;
  gCounter.Free;
  if gFailed <> 0 then
    begin
      WriteLn(gFailed, ' failed');
      Halt(1);
    end;
  WriteLn('ok');
end.
