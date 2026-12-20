{ %CPU=aarch64 }
{ %TARGET=win64 }
{ Verify 21-bit signed addend sign extension and encoding for
  IMAGE_REL_ARM64_REL21 (ADR) and IMAGE_REL_ARM64_PAGEBASE_REL21 (ADRP)
  in the internal COFF linker with negative and positive byte addends. }
program tcoffarm64rel21;

{$mode objfpc}

var
  pad_before: array[0..8191] of byte;
  gdata: array[0..3] of int64 = (10, 20, 30, 40); public name 'tcoffarm64rel21_gdata';
  pad_after: array[0..8191] of byte;

  gdata_neg1: int64; external name 'tcoffarm64rel21_gdata - 1';
  gdata_neg16: int64; external name 'tcoffarm64rel21_gdata - 16';
  gdata_neg4096: int64; external name 'tcoffarm64rel21_gdata - 4096';
  gdata_neg8192: int64; external name 'tcoffarm64rel21_gdata - 8192';
  gdata_pos17: int64; external name 'tcoffarm64rel21_gdata + 17';
  gdata_pos4096: int64; external name 'tcoffarm64rel21_gdata + 4096';

procedure TouchPadding;
begin
  pad_before[0] := 1;
  pad_after[0] := 2;
end;

function adrp_neg16: ptruint; assembler; nostackframe;
asm
  adrp x0, gdata_neg16@PAGE
end;

function adrp_neg4096: ptruint; assembler; nostackframe;
asm
  adrp x0, gdata_neg4096@PAGE
end;

function adrp_neg8192: ptruint; assembler; nostackframe;
asm
  adrp x0, gdata_neg8192@PAGE
end;

function adrp_pos4096: ptruint; assembler; nostackframe;
asm
  adrp x0, gdata_pos4096@PAGE
end;

function adr_neg1: ptruint; assembler; nostackframe;
asm
  adr x1, gdata_neg1
  mov x0, x1
end;

function adr_neg16: ptruint; assembler; nostackframe;
asm
  adr x0, gdata_neg16
end;

function adr_neg4096: ptruint; assembler; nostackframe;
asm
  adr x0, gdata_neg4096
end;

function adr_pos17: ptruint; assembler; nostackframe;
asm
  adr x1, gdata_pos17
  mov x0, x1
end;

function adr_pos4096: ptruint; assembler; nostackframe;
asm
  adr x0, gdata_pos4096
end;

begin
  TouchPadding;
  if adrp_neg16 <> ((ptruint(@gdata[0]) - 16) and not ptruint($fff)) then
    halt(1);
  if adrp_neg4096 <> ((ptruint(@gdata[0]) - 4096) and not ptruint($fff)) then
    halt(2);
  if adrp_neg8192 <> ((ptruint(@gdata[0]) - 8192) and not ptruint($fff)) then
    halt(3);
  if adrp_pos4096 <> ((ptruint(@gdata[0]) + 4096) and not ptruint($fff)) then
    halt(4);
  if adr_neg1 <> (ptruint(@gdata[0]) - 1) then
    halt(5);
  if adr_neg16 <> (ptruint(@gdata[0]) - 16) then
    halt(6);
  if adr_neg4096 <> (ptruint(@gdata[0]) - 4096) then
    halt(7);
  if adr_pos17 <> (ptruint(@gdata[0]) + 17) then
    halt(8);
  if adr_pos4096 <> (ptruint(@gdata[0]) + 4096) then
    halt(9);
end.
