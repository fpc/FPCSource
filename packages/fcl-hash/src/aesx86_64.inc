{
  AES-NI block encryption and counter mode for x86_64, four blocks at a time.
}
{$push}
{$asmmode intel}

type
  TAESNIJob = record
    Keys: PByte;
    Rounds: SizeInt;
    Counter: PByte;
    Src: PByte;
    Dst: PByte;
    Blocks: SizeInt;
  end;


// Encrypt aJob.Blocks blocks from aJob.Src into aJob.Dst with the aJob.Rounds+1 round keys at aJob.Keys
procedure AESNIEncryptBlocks(var aJob: TAESNIJob); assembler;

asm
  mov rax,aJob
  mov r10,[rax+TAESNIJob.Keys]
  mov r11,[rax+TAESNIJob.Rounds]
  mov rcx,[rax+TAESNIJob.Src]
  mov rdx,[rax+TAESNIJob.Dst]
  mov r8,[rax+TAESNIJob.Blocks]
@Next4:
  cmp r8,4
  jb @Next1
  movdqu xmm0,[r10]
  movdqu xmm1,[rcx]
  movdqu xmm2,[rcx+16]
  movdqu xmm3,[rcx+32]
  movdqu xmm4,[rcx+48]
  pxor xmm1,xmm0
  pxor xmm2,xmm0
  pxor xmm3,xmm0
  pxor xmm4,xmm0
  lea r9,[r10+16]
  mov rax,r11
  dec rax
@Round4:
  movdqu xmm0,[r9]
  aesenc xmm1,xmm0
  aesenc xmm2,xmm0
  aesenc xmm3,xmm0
  aesenc xmm4,xmm0
  add r9,16
  dec rax
  jnz @Round4
  movdqu xmm0,[r9]
  aesenclast xmm1,xmm0
  aesenclast xmm2,xmm0
  aesenclast xmm3,xmm0
  aesenclast xmm4,xmm0
  movdqu [rdx],xmm1
  movdqu [rdx+16],xmm2
  movdqu [rdx+32],xmm3
  movdqu [rdx+48],xmm4
  add rcx,64
  add rdx,64
  sub r8,4
  jmp @Next4
@Next1:
  test r8,r8
  jz @Done
  movdqu xmm0,[r10]
  movdqu xmm1,[rcx]
  pxor xmm1,xmm0
  lea r9,[r10+16]
  mov rax,r11
  dec rax
@Round1:
  movdqu xmm0,[r9]
  aesenc xmm1,xmm0
  add r9,16
  dec rax
  jnz @Round1
  movdqu xmm0,[r9]
  aesenclast xmm1,xmm0
  movdqu [rdx],xmm1
  add rcx,16
  add rdx,16
  dec r8
  jmp @Next1
@Done:
  pxor xmm0,xmm0
  pxor xmm1,xmm1
  pxor xmm2,xmm2
  pxor xmm3,xmm3
  pxor xmm4,xmm4
end;


// XOR aJob.Blocks blocks from aJob.Src with the encrypted counter blocks starting at aJob.Counter^ into aJob.Dst;
// the last 32 bits of the counter are a big-endian block number, and aJob.Counter^ receives the next counter block
procedure AESNICounterBlocks(var aJob: TAESNIJob); assembler;

{$ifdef windows}
var
  lSave6, lSave7: record a, b: QWord end;
{$endif}

asm
{$ifdef windows}
  movdqu lSave6,xmm6
  movdqu lSave7,xmm7
{$endif}
  mov rax,aJob
  push rax
  mov r10,[rax+TAESNIJob.Keys]
  mov r11,[rax+TAESNIJob.Rounds]
  mov rcx,[rax+TAESNIJob.Src]
  mov rdx,[rax+TAESNIJob.Dst]
  mov r8,[rax+TAESNIJob.Blocks]
  mov r9,[rax+TAESNIJob.Counter]
  mov rax,$08090A0B0C0D0E0F
  movq xmm7,rax
  mov rax,$0001020304050607
  movq xmm0,rax
  punpcklqdq xmm7,xmm0
  mov eax,1
  movd xmm6,eax
  movdqu xmm5,[r9]
  pshufb xmm5,xmm7
@Next4:
  cmp r8,4
  jb @Next1
  movdqa xmm1,xmm5
  paddd xmm5,xmm6
  movdqa xmm2,xmm5
  paddd xmm5,xmm6
  movdqa xmm3,xmm5
  paddd xmm5,xmm6
  movdqa xmm4,xmm5
  paddd xmm5,xmm6
  pshufb xmm1,xmm7
  pshufb xmm2,xmm7
  pshufb xmm3,xmm7
  pshufb xmm4,xmm7
  movdqu xmm0,[r10]
  pxor xmm1,xmm0
  pxor xmm2,xmm0
  pxor xmm3,xmm0
  pxor xmm4,xmm0
  lea r9,[r10+16]
  mov rax,r11
  dec rax
@Round4:
  movdqu xmm0,[r9]
  aesenc xmm1,xmm0
  aesenc xmm2,xmm0
  aesenc xmm3,xmm0
  aesenc xmm4,xmm0
  add r9,16
  dec rax
  jnz @Round4
  movdqu xmm0,[r9]
  aesenclast xmm1,xmm0
  aesenclast xmm2,xmm0
  aesenclast xmm3,xmm0
  aesenclast xmm4,xmm0
  movdqu xmm0,[rcx]
  pxor xmm1,xmm0
  movdqu xmm0,[rcx+16]
  pxor xmm2,xmm0
  movdqu xmm0,[rcx+32]
  pxor xmm3,xmm0
  movdqu xmm0,[rcx+48]
  pxor xmm4,xmm0
  movdqu [rdx],xmm1
  movdqu [rdx+16],xmm2
  movdqu [rdx+32],xmm3
  movdqu [rdx+48],xmm4
  add rcx,64
  add rdx,64
  sub r8,4
  jmp @Next4
@Next1:
  test r8,r8
  jz @Done
  movdqa xmm1,xmm5
  paddd xmm5,xmm6
  pshufb xmm1,xmm7
  movdqu xmm0,[r10]
  pxor xmm1,xmm0
  lea r9,[r10+16]
  mov rax,r11
  dec rax
@Round1:
  movdqu xmm0,[r9]
  aesenc xmm1,xmm0
  add r9,16
  dec rax
  jnz @Round1
  movdqu xmm0,[r9]
  aesenclast xmm1,xmm0
  movdqu xmm0,[rcx]
  pxor xmm1,xmm0
  movdqu [rdx],xmm1
  add rcx,16
  add rdx,16
  dec r8
  jmp @Next1
@Done:
  pop rax
  mov r9,[rax+TAESNIJob.Counter]
  pshufb xmm5,xmm7
  movdqu [r9],xmm5
  pxor xmm0,xmm0
  pxor xmm1,xmm1
  pxor xmm2,xmm2
  pxor xmm3,xmm3
  pxor xmm4,xmm4
  pxor xmm5,xmm5
{$ifdef windows}
  movdqu xmm6,lSave6
  movdqu xmm7,lSave7
{$endif}
end;

{$pop}
