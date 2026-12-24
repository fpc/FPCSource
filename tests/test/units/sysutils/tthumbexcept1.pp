{ %cpu=arm }
{ %target=linux,android }

{ An access violation in Thumb code is raised as an exception, as one in ARM code is,
  also if it happens inside an IT block. }

program tthumbexcept1;

{$mode objfpc}

{ the halfwords of Thumb code are given in pairs }
{$if defined(CPUARM_HAS_THUMB) and defined(ENDIAN_LITTLE)}
uses
  SysUtils;

type
  TRead = function(P: Pointer): LongInt;

procedure ReadARM; assembler; nostackframe;
asm
  .long 0xE5900000    // ldr r0,[r0]
  .long 0xE12FFF1E    // bx lr
end;

procedure ReadPlain; assembler; nostackframe;
asm
  .long 0x47706800    // ldr r0,[r0]; bx lr
end;

{$ifdef CPUARM_HAS_THUMB2}
{ this condition and these four instructions use all bits of the IT state }
procedure ReadInITBlock; assembler; nostackframe;
asm
  .long 0xBFAF2800    // cmp r0,#0; iteee ge
  .long 0xBF006800    // ldrge r0,[r0]; noplt
  .long 0xBF00BF00    // noplt; noplt
  .long 0xBF004770    // bx lr; nop
end;
{$endif CPUARM_HAS_THUMB2}

var
  Failed: Boolean;

{ State: 1 for Thumb code, 0 for ARM code }
procedure Test(const Name: string; Code: Pointer; State: PtrUInt);
var
  I: LongInt;
  Value: LongInt;
begin
  { bit 0 of the address selects the state; twice, since the handler has to work again }
  for I := 1 to 2 do
    try
      Value := TRead(Pointer(PtrUInt(Code) and not PtrUInt(1) or State))(nil);
      WriteLn(Name, ': no exception, ', Value);
      Failed := True;
    except
      on EAccessViolation do
        ;
    end;
end;

begin
  Test('ARM', @ReadARM, 0);
  Test('Thumb', @ReadPlain, 1);
{$ifdef CPUARM_HAS_THUMB2}
  Test('in an IT block', @ReadInITBlock, 1);
{$endif CPUARM_HAS_THUMB2}
  if Failed then
    Halt(1);
  WriteLn('ok');
end.
{$else}
begin
end.
{$endif}
