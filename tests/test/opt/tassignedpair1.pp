{ %OPT=-O2 }
{ two assigned() tests of function variables in one condition, which the
  compiler joins into one comparison: the functions are not called. A function
  variable in an array of const is still called }
program tassignedpair1;

{$mode delphi}

type
  TFunc = function: LongInt;
  TPtrFunc = function: Pointer; cdecl;
  TMeth = function: LongInt of object;
  { cannot be called in an expression }
  TProc = procedure; cdecl;
  TParaFunc = function(a, b: LongInt): LongInt;
  TRec = record
    f, g: TFunc;
  end;
  TObj = class
    function Meth: LongInt;
  end;

var
  Calls, Failed: LongInt;

{ the second test can raise an exception, so it is only done after the first }
function ThreeAndRest(k, a, n: Int64): Boolean;
begin
  Result := (k = 3) and (a mod n = 1);
end;

function ThreeAndTrunc(k: LongInt; d: Double): Boolean;
begin
  Result := (k = 3) and (Trunc(d) = 5);
end;

function ThreeAndCast(k: PtrInt; o: TObject): Boolean;
begin
  Result := (k = 3) and ((o as TObj) = nil);
end;

{$push}{$q+}{$r+}
function ThreeAndNext(k, n: LongInt): Boolean;
begin
  Result := (k = 3) and (Succ(n) = 5);
end;
{$pop}

function AFunc: LongInt;
begin
  Inc(Calls);
  Result := 0;
end;

function APtrFunc: Pointer; cdecl;
begin
  Inc(Calls);
  Result := nil;
end;

procedure AProc; cdecl;
begin
  Inc(Calls);
end;

function AParaFunc(a, b: LongInt): LongInt;
begin
  Inc(Calls);
  Result := a + b;
end;

function TObj.Meth: LongInt;
begin
  Inc(Calls);
  Result := 0;
end;

function NoFunc(f, g: TFunc): Boolean;
begin
  Result := not Assigned(f) and not Assigned(g);
end;

function NoPtrFunc(f, g: TPtrFunc): Boolean;
begin
  Result := not Assigned(f) and not Assigned(g);
end;

function NoField(const r: TRec): Boolean;
begin
  Result := not Assigned(r.f) and not Assigned(r.g);
end;

function NoMeth(f, g: TMeth): Boolean;
begin
  Result := not Assigned(f) and not Assigned(g);
end;

function NoProc(p, q: TProc): Boolean;
begin
  Result := not Assigned(p) and not Assigned(q);
end;

function NoParaFunc(f, g: TParaFunc): Boolean;
begin
  Result := not Assigned(f) and not Assigned(g);
end;

{ one of the two tests is of a pointer }
function NoFuncOrPtr(f: TFunc; p: Pointer): Boolean;
begin
  Result := not Assigned(f) and not Assigned(p);
end;

function NoPtrOrFunc(p: Pointer; f: TFunc): Boolean;
begin
  Result := not Assigned(p) and not Assigned(f);
end;

{ one of the two tests is of a number }
function NoFuncAndNumber(f: TFunc; n: PtrUInt): Boolean;
begin
  Result := not Assigned(f) and (n = 42);
end;

function NumberAndNoFunc(n: PtrUInt; f: TFunc): Boolean;
begin
  Result := (n = 42) and not Assigned(f);
end;

function FirstInt(const a: array of const): LongInt;
begin
  if a[0].VType = vtInteger then
    Result := a[0].VInteger
  else
    Result := -1;
end;

{ the element is called once each time }
function CallInArrayOfConst(f: TFunc): Boolean;
begin
  Result := (FirstInt([f]) = 0) and (Calls = 1) and
    (FirstInt([f, 'a']) = 0) and (Calls = 2);
  Calls := 0;
end;

function Rec(f, g: TFunc): TRec;
begin
  Result.f := f;
  Result.g := g;
end;

procedure Check(Got, Expected: Boolean; const Name: string);
begin
  if (Got = Expected) and (Calls = 0) then
    exit;
  WriteLn(Name, ': ', Got, ' instead of ', Expected, ', ', Calls, ' calls');
  Inc(Failed);
  Calls := 0;
end;

var
  o: TObj;
  Other: TObject;
begin
  o := TObj.Create;
  Other := TObject.Create;
  Check(NoFunc(@AFunc, @AFunc), False, 'functions, both set');
  Check(NoPtrFunc(@APtrFunc, @APtrFunc), False, 'pointer functions, both set');
  Check(NoField(Rec(@AFunc, @AFunc)), False, 'fields, both set');
  Check(NoMeth(o.Meth, o.Meth), False, 'methods, both set');
  Check(NoProc(@AProc, @AProc), False, 'procedures, both set');
  Check(NoParaFunc(@AParaFunc, @AParaFunc), False, 'functions with parameters, both set');
  Check(NoFuncOrPtr(@AFunc, nil), False, 'function set, pointer nil');
  Check(NoPtrOrFunc(nil, @AFunc), False, 'pointer nil, function set');
  Check(NoFuncAndNumber(@AFunc, 42), False, 'function set, number equal');
  Check(NumberAndNoFunc(42, @AFunc), False, 'number equal, function set');
  Check(CallInArrayOfConst(@AFunc), True, 'array of const');
  if Failed <> 0 then
    Halt(1);
  { a call of nil would end the program here }
  Check(NoFunc(@AFunc, nil), False, 'functions, first set');
  Check(NoFunc(nil, @AFunc), False, 'functions, second set');
  Check(NoFunc(nil, nil), True, 'functions, none set');
  Check(NoPtrFunc(nil, nil), True, 'pointer functions, none set');
  Check(NoField(Rec(nil, nil)), True, 'fields, none set');
  Check(NoMeth(nil, nil), True, 'methods, none set');
  Check(NoProc(@AProc, nil), False, 'procedures, first set');
  Check(NoProc(nil, @AProc), False, 'procedures, second set');
  Check(NoProc(nil, nil), True, 'procedures, none set');
  Check(NoParaFunc(@AParaFunc, nil), False, 'functions with parameters, first set');
  Check(NoParaFunc(nil, @AParaFunc), False, 'functions with parameters, second set');
  Check(NoParaFunc(nil, nil), True, 'functions with parameters, none set');
  Check(NoFuncOrPtr(nil, o), False, 'function nil, pointer set');
  Check(NoFuncOrPtr(nil, nil), True, 'function and pointer nil');
  Check(NoFuncAndNumber(nil, 42), True, 'function nil, number equal');
  Check(NumberAndNoFunc(41, nil), False, 'number different, function nil');
  Check(ThreeAndRest(2, 7, 0), False, 'number different, division by zero');
  Check(ThreeAndRest(3, 7, 6), True, 'number and remainder equal');
  Check(ThreeAndTrunc(2, 1e300), False, 'number different, float too large');
  Check(ThreeAndTrunc(3, 5.5), True, 'number and integer part equal');
  Check(ThreeAndCast(2, Other), False, 'number different, wrong class');
  Check(ThreeAndCast(3, nil), True, 'number equal, nil');
  Check(ThreeAndNext(2, High(LongInt)), False, 'number different, overflow');
  Check(ThreeAndNext(3, 4), True, 'number and next number equal');
  Other.Free;
  o.Free;
  if Failed <> 0 then
    Halt(2);
  WriteLn('ok');
end.
