{ %cpu=arm }
{ %target=linux }
{ %opt=-CpARMV7A -CIthumb -Aas }
{ mov and mvn without an S postfix must not change the flags in the unified
  syntax }
program tarmthumbmvn1;

{$asmmode unified}

function KeepsFlagsMvn: LongInt; assembler; nostackframe;
asm
  movs r0, #0
  mvn r1, r0
  ite eq
  moveq r0, #1
  movne r0, #2
end;

function KeepsFlagsMvnConst: LongInt; assembler; nostackframe;
asm
  movs r0, #0
  mvn r1, #0
  ite eq
  moveq r0, #1
  movne r0, #2
end;

function KeepsFlagsMov: LongInt; assembler; nostackframe;
asm
  movs r0, #0
  mov r1, #5
  ite eq
  moveq r0, #1
  movne r0, #2
end;

function ChangesFlags: LongInt; assembler; nostackframe;
asm
  movs r0, #0
  mvns r1, r0
  ite eq
  moveq r0, #1
  movne r0, #2
end;

begin
  if KeepsFlagsMvn<>1 then
    Halt(1);
  if KeepsFlagsMvnConst<>1 then
    Halt(2);
  if KeepsFlagsMov<>1 then
    Halt(3);
  if ChangesFlags<>2 then
    Halt(4);
  WriteLn('ok');
end.
