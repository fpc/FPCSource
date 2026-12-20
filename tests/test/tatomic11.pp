{ %NORUN }

program tatomic11;

{ A constant within an unsigned target's range but beyond the signed type of the
  same size is accepted by the Atomic* intrinsics }

{$ifdef fpc}
  {$mode delphi}
{$endif}
{$R+}

const
  CHigh64 = UInt64($FEDCBA9876543210);
  CHigh32 = UInt32($FEDCBA98);

var
  u64: UInt64;
  u32: UInt32;
  u8: UInt8;
begin
  u64 := 1;
  AtomicExchange(u64, CHigh64);
  AtomicCmpExchange(u64, CHigh64, CHigh64);
  AtomicIncrement(u64, CHigh64);
  AtomicDecrement(u64, CHigh64);
  u32 := 1;
  AtomicExchange(u32, CHigh32);
  AtomicCmpExchange(u32, 1, CHigh32);
  u8 := 1;
  AtomicExchange(u8, 255);
end.
