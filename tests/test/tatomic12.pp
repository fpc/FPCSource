
program tatomic12;

{ An Atomic* intrinsic is performed also where a comparison of its result can be
  decided from the result's type alone, and an argument that is used again after the
  operation (the Value of AtomicIncrement and AtomicDecrement, the Comparand of
  AtomicCmpExchange with Succeeded) is evaluated once }

{$ifdef fpc}
  {$mode delphi}
{$endif}

type
  TDigits = 0..9;

var
  calls: LongInt;

function NextAmount: LongInt;
begin
  Inc(calls);
  NextAmount := 3;
end;

function NextComparand: LongInt;
begin
  Inc(calls);
  if calls = 1 then
    NextComparand := 7
  else
    NextComparand := 99;
end;

function AddOf<T>(var aTarget: T; aValue: T): T; inline;
begin
  Result := AtomicIncrement(aTarget, aValue);
end;

var
  i8: Int8;
  u8: UInt8;
  u32: UInt32;
  d: TDigits;
  i32, ri32: Int32;
  ok: Boolean;
begin
  {* comparisons that the result's type decides *}

  i8 := 0;
  if AtomicIncrement(i8) > 200 then
    halt({$I %LINENUM%});
  if i8 <> 1 then halt({$I %LINENUM%});

  u8 := 0;
  if AtomicIncrement(u8) > 300 then
    halt({$I %LINENUM%});
  if u8 <> 1 then halt({$I %LINENUM%});

  u8 := 0;
  if AtomicDecrement(u8) < 0 then
    halt({$I %LINENUM%});
  if u8 <> 255 then halt({$I %LINENUM%});

  u32 := 5;
  if AtomicExchange(u32, 6) < 0 then
    halt({$I %LINENUM%});
  if u32 <> 6 then halt({$I %LINENUM%});

  u8 := 5;
  if AtomicCmpExchange(u8, 6, 5) > 300 then
    halt({$I %LINENUM%});
  if u8 <> 6 then halt({$I %LINENUM%});

  d := 3;
  if AtomicIncrement(d) = 10 then
    halt({$I %LINENUM%});
  if d <> 4 then halt({$I %LINENUM%});

  {* an argument used again is evaluated once *}

  calls := 0;
  i32 := 10;
  ri32 := AtomicIncrement(i32, NextAmount);
  if (calls <> 1) or (ri32 <> 13) or (i32 <> 13) then halt({$I %LINENUM%});

  calls := 0;
  i32 := 10;
  ri32 := AtomicDecrement(i32, NextAmount);
  if (calls <> 1) or (ri32 <> 7) or (i32 <> 7) then halt({$I %LINENUM%});

  calls := 0;
  i32 := 7;
  ok := False;
  ri32 := AtomicCmpExchange(i32, 5, NextComparand, ok);
  if (calls <> 1) or (ri32 <> 7) or (i32 <> 5) or not ok then halt({$I %LINENUM%});

  { the Value is the target itself: the result uses the value the operation added }
  i32 := 5;
  ri32 := AtomicIncrement(i32, i32);
  if (ri32 <> 10) or (i32 <> 10) then halt({$I %LINENUM%});

  { the result is not used }
  calls := 0;
  i32 := 10;
  AtomicIncrement(i32, NextAmount);
  if (calls <> 1) or (i32 <> 13) then halt({$I %LINENUM%});

  { through an inlined specialization }
  calls := 0;
  i32 := 10;
  ri32 := AddOf<Int32>(i32, NextAmount);
  if (calls <> 1) or (ri32 <> 13) or (i32 <> 13) then halt({$I %LINENUM%});
end.
