{ $ASMCPU: an assembler block may use the instructions of another processor type.
  The assembler has to accept them, nothing is run. }
program tasmcputype1;

{$ifdef cpux86_64}
{ a name that holds hyphens }
{$ASMCPU X86-64-V3}
{$asmmode intel}
procedure P; assembler; nostackframe;
asm
  andn eax, ecx, edx
end;
{$endif}

{$if defined(cpuarm) and not defined(darwin)}
{$ASMCPU ANY}
procedure Any; assembler; nostackframe;
asm
  vfma.f64 d0, d1, d2
  sdiv r0, r1, r2
end;
{$endif}

{$ifdef cpuaarch64}
{$ASMCPU ANY}
procedure Any; assembler; nostackframe;
asm
  cas w0, w1, [x2]
  sdot v0.4s, v1.16b, v2.4b[3]
  aese v0.16b, v1.16b
  sha256h q0, q1, v2.4s
  sha512h q0, q1, v2.2d
  pmull v0.1q, v1.1d, v2.1d
  fadd h0, h1, h2
end;

{$ASMCPU ARMV8.1-A}
procedure V81; assembler; nostackframe;
asm
  casl x0, x1, [x2]
end;

{ each block has its own }
procedure Two;
begin
{$ASMCPU ANY}
  asm
    cas w0, w1, [x2]
  end;
{$ASMCPU CURRENT}
  asm
    nop
  end;
end;
{$endif}

begin
end.
