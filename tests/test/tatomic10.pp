
program tatomic10;

{ The Atomic* intrinsics take and return an integer target's own type, so under range
  and overflow checking an unsigned target's whole range can be used, and every result
  wraps around as the operation itself does }

{$ifdef fpc}
  {$mode delphi}
{$endif}
{$R+}{$Q+}

type
  TKind = (kInt8, kUInt8, kInt16, kUInt16, kInt32, kUInt32, kInt64, kUInt64);
  TDigits = 0..9;
  TWide = 0..300;
  TCount = type Cardinal;

function DecrementOf<T>(var aTarget: T): T; inline;
begin
  Result := AtomicDecrement(aTarget);
end;

function KindOf(a: Int8): TKind; overload; begin KindOf := kInt8; end;
function KindOf(a: UInt8): TKind; overload; begin KindOf := kUInt8; end;
function KindOf(a: Int16): TKind; overload; begin KindOf := kInt16; end;
function KindOf(a: UInt16): TKind; overload; begin KindOf := kUInt16; end;
function KindOf(a: Int32): TKind; overload; begin KindOf := kInt32; end;
function KindOf(a: UInt32): TKind; overload; begin KindOf := kUInt32; end;
function KindOf(a: Int64): TKind; overload; begin KindOf := kInt64; end;
function KindOf(a: UInt64): TKind; overload; begin KindOf := kUInt64; end;

var
  u8, ru8, hu8: UInt8;
  u16, ru16, hu16: UInt16;
  u32, ru32, hu32: UInt32;
  u64, ru64, hu64: UInt64;
  i8, ri8: Int8;
  i16, ri16: Int16;
  i32, ri32: Int32;
  i64, ri64: Int64;
  d, rd: TDigits;
  w, rw: TWide;
  cnt, rcnt: TCount;
  ok: Boolean;
begin
  hu8 := $FE;
  hu16 := $FEDC;
  hu32 := $FEDCBA98;
  hu64 := UInt64($FEDCBA9876543210);

  {* the whole range of an unsigned target *}

  u8 := 0;
  ru8 := AtomicDecrement(u8);
  if (ru8 <> High(UInt8)) or (u8 <> High(UInt8)) then halt({$I %LINENUM%});
  u16 := 0;
  ru16 := AtomicDecrement(u16);
  if (ru16 <> High(UInt16)) or (u16 <> High(UInt16)) then halt({$I %LINENUM%});
  u32 := 0;
  ru32 := AtomicDecrement(u32);
  if (ru32 <> High(UInt32)) or (u32 <> High(UInt32)) then halt({$I %LINENUM%});
  u64 := 0;
  ru64 := AtomicDecrement(u64);
  if (ru64 <> High(UInt64)) or (u64 <> High(UInt64)) then halt({$I %LINENUM%});

  u8 := 1;
  ru8 := AtomicExchange(u8, hu8);
  if (ru8 <> 1) or (u8 <> hu8) then halt({$I %LINENUM%});
  ru8 := AtomicExchange(u8, 1);
  if (ru8 <> hu8) or (u8 <> 1) then halt({$I %LINENUM%});
  u16 := 1;
  ru16 := AtomicExchange(u16, hu16);
  if (ru16 <> 1) or (u16 <> hu16) then halt({$I %LINENUM%});
  ru16 := AtomicExchange(u16, 1);
  if (ru16 <> hu16) or (u16 <> 1) then halt({$I %LINENUM%});
  u32 := 1;
  ru32 := AtomicExchange(u32, hu32);
  if (ru32 <> 1) or (u32 <> hu32) then halt({$I %LINENUM%});
  ru32 := AtomicExchange(u32, 1);
  if (ru32 <> hu32) or (u32 <> 1) then halt({$I %LINENUM%});
  u64 := 1;
  ru64 := AtomicExchange(u64, hu64);
  if (ru64 <> 1) or (u64 <> hu64) then halt({$I %LINENUM%});
  ru64 := AtomicExchange(u64, 1);
  if (ru64 <> hu64) or (u64 <> 1) then halt({$I %LINENUM%});

  u32 := hu32;
  ru32 := AtomicCmpExchange(u32, 1, hu32);
  if (ru32 <> hu32) or (u32 <> 1) then halt({$I %LINENUM%});
  ru32 := AtomicCmpExchange(u32, hu32, 1);
  if (ru32 <> 1) or (u32 <> hu32) then halt({$I %LINENUM%});
  u64 := hu64;
  ru64 := AtomicCmpExchange(u64, 1, hu64);
  if (ru64 <> hu64) or (u64 <> 1) then halt({$I %LINENUM%});
  ru64 := AtomicCmpExchange(u64, hu64, 1);
  if (ru64 <> 1) or (u64 <> hu64) then halt({$I %LINENUM%});
  ok := False;
  ru64 := AtomicCmpExchange(u64, 1, hu64, ok);
  if (ru64 <> hu64) or (u64 <> 1) or not ok then halt({$I %LINENUM%});
  ok := True;
  ru64 := AtomicCmpExchange(u64, 2, hu64, ok);
  if (ru64 <> 1) or (u64 <> 1) or ok then halt({$I %LINENUM%});

  u64 := 3;
  ru64 := AtomicIncrement(u64, hu64);
  if (ru64 <> hu64 + 3) or (u64 <> hu64 + 3) then halt({$I %LINENUM%});

  {* the forms with a value wrap around as the operation does *}

  u8 := High(UInt8) - 2;
  ru8 := AtomicIncrement(u8, 5);
  if (ru8 <> 2) or (u8 <> 2) then halt({$I %LINENUM%});
  u8 := 3;
  ru8 := AtomicDecrement(u8, 5);
  if (ru8 <> High(UInt8) - 1) or (u8 <> High(UInt8) - 1) then halt({$I %LINENUM%});
  u16 := High(UInt16) - 2;
  ru16 := AtomicIncrement(u16, 5);
  if (ru16 <> 2) or (u16 <> 2) then halt({$I %LINENUM%});
  u32 := High(UInt32) - 2;
  ru32 := AtomicIncrement(u32, 5);
  if (ru32 <> 2) or (u32 <> 2) then halt({$I %LINENUM%});
  u64 := 3;
  ru64 := AtomicDecrement(u64, 5);
  if (ru64 <> High(UInt64) - 1) or (u64 <> High(UInt64) - 1) then halt({$I %LINENUM%});

  i8 := High(Int8) - 2;
  ri8 := AtomicIncrement(i8, 5);
  if (ri8 <> Low(Int8) + 2) or (i8 <> Low(Int8) + 2) then halt({$I %LINENUM%});
  i16 := Low(Int16) + 3;
  ri16 := AtomicDecrement(i16, 5);
  if (ri16 <> High(Int16) - 1) or (i16 <> High(Int16) - 1) then halt({$I %LINENUM%});
  i32 := Low(Int32) + 3;
  ri32 := AtomicDecrement(i32, 5);
  if (ri32 <> High(Int32) - 1) or (i32 <> High(Int32) - 1) then halt({$I %LINENUM%});
  i64 := High(Int64) - 2;
  ri64 := AtomicIncrement(i64, 5);
  if (ri64 <> Low(Int64) + 2) or (i64 <> Low(Int64) + 2) then halt({$I %LINENUM%});

  {* a subrange target keeps its type, so a result past its bounds is not checked *}

  d := 7;
  rd := AtomicIncrement(d, 5);
  if (LongInt(rd) <> 12) or (LongInt(d) <> 12) then halt({$I %LINENUM%});
  d := 9;
  rd := AtomicIncrement(d);
  if (LongInt(rd) <> 10) or (LongInt(d) <> 10) then halt({$I %LINENUM%});
  w := 298;
  rw := AtomicIncrement(w, 5);
  if (LongInt(rw) <> 303) or (LongInt(w) <> 303) then halt({$I %LINENUM%});

  {* a distinct type, through an inlined specialization *}

  cnt := 0;
  rcnt := DecrementOf<TCount>(cnt);
  if (rcnt <> High(TCount)) or (cnt <> High(TCount)) then halt({$I %LINENUM%});

  {* the result has the target's type *}

  if KindOf(AtomicIncrement(u8)) <> kUInt8 then halt({$I %LINENUM%});
  if KindOf(AtomicDecrement(u16)) <> kUInt16 then halt({$I %LINENUM%});
  if KindOf(AtomicExchange(u32, 1)) <> kUInt32 then halt({$I %LINENUM%});
  if KindOf(AtomicCmpExchange(u64, 1, 2)) <> kUInt64 then halt({$I %LINENUM%});
  if KindOf(AtomicIncrement(u64, 2)) <> kUInt64 then halt({$I %LINENUM%});
  if KindOf(AtomicDecrement(i8)) <> kInt8 then halt({$I %LINENUM%});
  if KindOf(AtomicExchange(i64, 1)) <> kInt64 then halt({$I %LINENUM%});
end.
