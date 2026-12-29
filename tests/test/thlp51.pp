{ operators in helpers for classes, interfaces and simple types, in the
  parent of a helper and in more than one helper }
program thlp51;

{$mode objfpc}
{$modeswitch advancedrecords}
{$modeswitch typehelpers}
{$modeswitch multihelpers}

type
  TFoo = class
    v: LongInt;
  end;

  TBar = class(TFoo)
  end;

  TFooHelper = class helper for TFoo
    class operator + (a, b: TFoo): LongInt;
    class operator - (a, b: TFoo): LongInt;
    class operator := (a: TFoo): LongInt;
  end;

  TFooSecondHelper = class helper for TFoo
    class operator + (a, b: TFoo): LongInt;
    class operator := (a: LongInt): TFoo;
  end;

  ITest = interface
    function Get: LongInt;
  end;

  TTest = class(TInterfacedObject, ITest)
    function Get: LongInt;
  end;

  ITestHelper = type helper for ITest
    class operator * (const a: ITest; b: LongInt): LongInt;
  end;

  TRec = record
    v: LongInt;
    class operator + (const a, b: TRec): LongInt;
  end;

  TRecHelper = record helper for TRec
    class operator + (const a, b: TRec): LongInt;
  end;

  TRecSecondHelper = record helper for TRec
    class operator - (const a, b: TRec): LongInt;
  end;

  TColor = (cRed, cGreen);

  TColorHelperParent = type helper for TColor
    class operator := (const a: TRec): TColor;
    class operator - (a: TColor; const b: TRec): LongInt;
  end;

  TColorHelper = type helper(TColorHelperParent) for TColor
    class operator + (a: TColor; const b: TRec): LongInt;
  end;

class operator TFooHelper.+ (a, b: TFoo): LongInt;
begin
  Result := a.v + b.v;
end;

class operator TFooHelper.- (a, b: TFoo): LongInt;
begin
  Result := a.v - b.v;
end;

class operator TFooHelper.:= (a: TFoo): LongInt;
begin
  Result := a.v + 1;
end;

class operator TFooSecondHelper.+ (a, b: TFoo): LongInt;
begin
  Result := 10 * (a.v + b.v);
end;

class operator TFooSecondHelper.:= (a: LongInt): TFoo;
begin
  Result := TFoo.Create;
  Result.v := a;
end;

function TTest.Get: LongInt;
begin
  Result := 6;
end;

class operator TRec.+ (const a, b: TRec): LongInt;
begin
  Result := 1;
end;

class operator TRecHelper.+ (const a, b: TRec): LongInt;
begin
  Result := 2;
end;

class operator TRecSecondHelper.- (const a, b: TRec): LongInt;
begin
  Result := 3;
end;

class operator ITestHelper.* (const a: ITest; b: LongInt): LongInt;
begin
  Result := a.Get * b;
end;

class operator TColorHelper.+ (a: TColor; const b: TRec): LongInt;
begin
  Result := Ord(a) + b.v;
end;

class operator TColorHelperParent.:= (const a: TRec): TColor;
begin
  Result := TColor(a.v);
end;

class operator TColorHelperParent.- (a: TColor; const b: TRec): LongInt;
begin
  Result := Ord(a) - b.v;
end;

var
  f: TFoo;
  b: TBar;
  i: ITest;
  r: TRec;
  c: TColor;
  l: LongInt;
begin
  f := 2;
  b := TBar.Create;
  b.v := 3;
  { the last helper first }
  if f + b <> 50 then
    Halt(1);
  if f - b <> -1 then
    Halt(7);
  { helpers of the parent class }
  if b + b <> 60 then
    Halt(9);
  l := f;
  if l <> 3 then
    Halt(2);
  i := TTest.Create;
  if i * 7 <> 42 then
    Halt(3);
  r.v := 1;
  c := r;
  if c <> cGreen then
    Halt(4);
  if c + r <> 2 then
    Halt(5);
  if c - r <> 0 then
    Halt(6);
  { every helper before the record itself }
  if (r + r <> 2) or (r - r <> 3) then
    Halt(8);
  f.Free;
  b.Free;
end.
