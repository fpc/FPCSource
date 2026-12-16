{
  GHASH with PCLMULQDQ for x86_64, four blocks per reduction.
}
{$push}
{$asmmode intel}

type
  TGHashJob = record
    // H, H^2, H^3 and H^4, each as a TGHashValue
    Powers: PByte;
    // A TGHashValue, updated in place
    State: PByte;
    Data: PByte;
    Blocks: SizeInt;
  end;


// Fold aJob.Blocks 16-byte blocks at aJob.Data into aJob.State^
procedure CLMulGHashBlocks(var aJob: TGHashJob); assembler;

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
  mov r10,[rax+TGHashJob.Powers]
  mov rdx,[rax+TGHashJob.State]
  mov rcx,[rax+TGHashJob.Data]
  mov r8,[rax+TGHashJob.Blocks]
  mov rax,$08090A0B0C0D0E0F
  movq xmm1,rax
  mov rax,$0001020304050607
  movq xmm0,rax
  punpcklqdq xmm1,xmm0
  movdqu xmm0,[rdx]
@Next:
  cmp r8,4
  jb @Tail
  pxor xmm2,xmm2
  pxor xmm3,xmm3
  pxor xmm4,xmm4
  // Block 0 times H^4
  movdqu xmm5,[rcx]
  pshufb xmm5,xmm1
  pxor xmm5,xmm0
  movdqu xmm6,[r10+48]
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$00
  pxor xmm2,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$11
  pxor xmm3,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$01
  pxor xmm4,xmm7
  pclmulqdq xmm5,xmm6,$10
  pxor xmm4,xmm5
  // Block 1 times H^3
  movdqu xmm5,[rcx+16]
  pshufb xmm5,xmm1
  movdqu xmm6,[r10+32]
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$00
  pxor xmm2,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$11
  pxor xmm3,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$01
  pxor xmm4,xmm7
  pclmulqdq xmm5,xmm6,$10
  pxor xmm4,xmm5
  // Block 2 times H^2
  movdqu xmm5,[rcx+32]
  pshufb xmm5,xmm1
  movdqu xmm6,[r10+16]
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$00
  pxor xmm2,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$11
  pxor xmm3,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$01
  pxor xmm4,xmm7
  pclmulqdq xmm5,xmm6,$10
  pxor xmm4,xmm5
  // Block 3 times H
  movdqu xmm5,[rcx+48]
  pshufb xmm5,xmm1
  movdqu xmm6,[r10]
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$00
  pxor xmm2,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$11
  pxor xmm3,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$01
  pxor xmm4,xmm7
  pclmulqdq xmm5,xmm6,$10
  pxor xmm4,xmm5
  add rcx,64
  sub r8,4
  jmp @Reduce
@Tail:
  test r8,r8
  jz @Done
  pxor xmm2,xmm2
  pxor xmm3,xmm3
  pxor xmm4,xmm4
  movdqu xmm5,[rcx]
  pshufb xmm5,xmm1
  pxor xmm5,xmm0
  movdqu xmm6,[r10]
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$00
  pxor xmm2,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$11
  pxor xmm3,xmm7
  movdqa xmm7,xmm5
  pclmulqdq xmm7,xmm6,$01
  pxor xmm4,xmm7
  pclmulqdq xmm5,xmm6,$10
  pxor xmm4,xmm5
  add rcx,16
  dec r8
@Reduce:
  // 256-bit product in xmm3:xmm2, middle terms in xmm4
  movdqa xmm5,xmm4
  pslldq xmm5,8
  psrldq xmm4,8
  pxor xmm2,xmm5
  pxor xmm3,xmm4
  // Shift the product left by one bit
  movdqa xmm4,xmm2
  psrld xmm4,31
  movdqa xmm5,xmm3
  psrld xmm5,31
  pslld xmm2,1
  pslld xmm3,1
  movdqa xmm6,xmm4
  psrldq xmm6,12
  pslldq xmm4,4
  pslldq xmm5,4
  por xmm2,xmm4
  por xmm3,xmm5
  por xmm3,xmm6
  // Reduction modulo x^128 + x^7 + x^2 + x + 1
  movdqa xmm4,xmm2
  movdqa xmm5,xmm2
  movdqa xmm6,xmm2
  pslld xmm4,31
  pslld xmm5,30
  pslld xmm6,25
  pxor xmm4,xmm5
  pxor xmm4,xmm6
  movdqa xmm5,xmm4
  psrldq xmm5,4
  pslldq xmm4,12
  pxor xmm2,xmm4
  movdqa xmm6,xmm2
  movdqa xmm4,xmm2
  movdqa xmm7,xmm2
  psrld xmm6,1
  psrld xmm4,2
  psrld xmm7,7
  pxor xmm6,xmm4
  pxor xmm6,xmm7
  pxor xmm6,xmm5
  pxor xmm2,xmm6
  pxor xmm3,xmm2
  movdqa xmm0,xmm3
  jmp @Next
@Done:
  movdqu [rdx],xmm0
  pxor xmm0,xmm0
  pxor xmm2,xmm2
  pxor xmm3,xmm3
  pxor xmm5,xmm5
{$ifdef windows}
  movdqu xmm6,lSave6
  movdqu xmm7,lSave7
{$endif}
end;

{$pop}
