{ %RESULT=201 }

program tatomic13;

{ Under range checking a value given to an Atomic* intrinsic is checked against the
  target's type, as Delphi checks it: 300 does not fit a Byte }

{$ifdef fpc}
  {$mode delphi}
{$endif}
{$R+}

var
  u8: UInt8;
  big: Int64;
begin
  u8 := 5;
  big := 300;
  AtomicExchange(u8, big);
end.
