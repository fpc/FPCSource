{ %CPU=aarch64 }
{ %TARGET=win64 }
{ Verify IMAGE_REL_ARM64_BRANCH19 (RELOC_RELATIVE_19) reader mapping, imm19
  bitfield [23:5] encoding, condition/Rt preservation in [4:0], signed addend
  extraction, and backward/forward range check in the internal COFF linker. }
program tcoffarm64br19;

{$mode objfpc}

function target_early_a: longint; [public, alias: 'tcoffarm64br19_early_a']; assembler; nostackframe;
asm
  mov w0, #11
end;

function target_early_b: longint; [public, alias: 'tcoffarm64br19_early_b']; assembler; nostackframe;
asm
  mov w0, #22
end;

procedure target_early_b_minus8; external name 'tcoffarm64br19_early_b - 8';

function target_late: longint; forward;
procedure target_late_plus8; external name 'tcoffarm64br19_late + 8';

function dispatch_br19(mode: longint): longint; assembler; nostackframe;
asm
  cmp  w0, #1
  b.eq target_early_a
  cmp  w0, #2
  b.ne .Lcheck3
  (* condition gt (0xC) is false when w0 = 2, verifying low cond bits [3:0] are preserved *)
  b.gt target_early_b
  b.eq target_early_b_minus8
.Lcheck3:
  cmp  w0, #3
  b.eq target_late
  cmp  w0, #4
  b.ge target_late_plus8
  mov  w0, #55
end;

function target_late: longint; [public, alias: 'tcoffarm64br19_late']; assembler; nostackframe;
asm
  mov  w0, #77
  ret
  mov  w0, #99
end;

begin
  if dispatch_br19(0) <> 55 then
    halt(1);

  { backward IMAGE_REL_ARM64_BRANCH19 }
  if dispatch_br19(1) <> 11 then
    halt(2);

  { condition bits [3:0] preserved + negative addend (-8 from early_b lands on early_a) }
  if pbyte(@target_early_b) - 8 = pbyte(@target_early_a) then
    if dispatch_br19(2) <> 11 then
      halt(3);

  { forward IMAGE_REL_ARM64_BRANCH19 }
  if dispatch_br19(3) <> 77 then
    halt(4);

  { positive addend (+8 skips "mov w0, #77; ret" and lands on "mov w0, #99") }
  if dispatch_br19(4) <> 99 then
    halt(5);
end.
