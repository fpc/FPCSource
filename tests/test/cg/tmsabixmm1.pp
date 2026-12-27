{ %cpu=x86_64 }
{ %skiptarget=win64 }
{ %opt=-O2 }

{ A routine using the MS ABI (ms_abi_default) must preserve XMM6-XMM15 on
  every target, also when -O2 leaves out its stack frame. The caller, in
  assembler, puts known values in XMM6-XMM15, calls a routine that uses
  them, and counts the registers that changed. (On win64 the MS ABI is the
  default and is tested everywhere else.) }

program tmsabixmm1;

{$asmmode att}

var
  Markers: array[6..15] of QWord;
  Data: array[0..15] of Double;

{ sixteen doubles live at once: in a routine without a stack frame (-O2),
  the register allocator reaches XMM6-XMM15 }
function Clobber(p: PDouble): Double; ms_abi_default;
var
  a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, q: Double;
begin
  a := p[0];  b := p[1];  c := p[2];  d := p[3];
  e := p[4];  f := p[5];  g := p[6];  h := p[7];
  i := p[8];  j := p[9];  k := p[10]; l := p[11];
  m := p[12]; n := p[13]; o := p[14]; q := p[15];
  p[0] := q; p[1] := o; p[2] := n; p[3] := m;
  p[4] := l; p[5] := k; p[6] := j; p[7] := i;
  Clobber := (a * b) + (c * d) + (e * f) + (g * h) + (i * j) + (k * l) +
             (m * n) + (o * q);
end;

{ loads Markers into XMM6-XMM15, calls Clobber(@Data) with the MS ABI's 32
  bytes of shadow space, and returns how many of the ten registers differ afterwards }
function CallClobber: LongInt; assembler; nostackframe;
asm
  pushq %rbx
  leaq Markers(%rip), %rbx
  movq (%rbx), %xmm6
  movq 8(%rbx), %xmm7
  movq 16(%rbx), %xmm8
  movq 24(%rbx), %xmm9
  movq 32(%rbx), %xmm10
  movq 40(%rbx), %xmm11
  movq 48(%rbx), %xmm12
  movq 56(%rbx), %xmm13
  movq 64(%rbx), %xmm14
  movq 72(%rbx), %xmm15
  leaq Data(%rip), %rcx
  subq $32, %rsp
  call Clobber
  addq $32, %rsp
  xorl %eax, %eax
  movq %xmm6, %rcx
  cmpq (%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  movq %xmm7, %rcx
  cmpq 8(%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  movq %xmm8, %rcx
  cmpq 16(%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  movq %xmm9, %rcx
  cmpq 24(%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  movq %xmm10, %rcx
  cmpq 32(%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  movq %xmm11, %rcx
  cmpq 40(%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  movq %xmm12, %rcx
  cmpq 48(%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  movq %xmm13, %rcx
  cmpq 56(%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  movq %xmm14, %rcx
  cmpq 64(%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  movq %xmm15, %rcx
  cmpq 72(%rbx), %rcx
  setne %cl
  movzbl %cl, %ecx
  addl %ecx, %eax
  popq %rbx
end;

var
  I: LongInt;
  Changed: LongInt;
begin
  for I := Low(Markers) to High(Markers) do
    Markers[I] := QWord($0123456789ABCD00) + QWord(I);
  for I := Low(Data) to High(Data) do
    Data[I] := I + 0.5;
  Changed := CallClobber;
  if Changed <> 0 then
    begin
      Writeln(Changed, ' of XMM6-XMM15 not preserved by an ms_abi_default routine');
      Halt(1);
    end;
  Writeln('ok');
end.
