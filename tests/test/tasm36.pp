{ %CPU=i386,x86_64 }

{ Checks that the size of a memory operand without size is derived from the
  register operands if all forms of the instruction which accept them have the
  same memory operand size: with a ymm destination, the memory source of e.g.
  vcvtpd2ps can only be 512 bit, before 128 bit was assumed which gave an
  "invalid combination of opcode and operands" error. The expected bytes were
  generated with GNU as. The instructions are only assembled, never executed. }

program tasm36;

{$mode objfpc}

{$asmmode intel}
procedure code_intel; assembler; nostackframe;
  asm
{$ifdef CPUX86_64}
    vcvtpd2ps ymm1, [rax]
    vcvtpd2dq ymm2, [rax+64]
    vcvttpd2dq ymm3, [rax]
    vcvtpd2udq ymm4, [rax]
    vcvttpd2udq ymm5, [rax]
    vcvtqq2ps ymm6, [rax]
    vcvtuqq2ps ymm7, [rax]
    vcvtpd2ps ymm1 {k1} {z}, [rax+128]
{$else CPUX86_64}
    vcvtpd2ps ymm1, [eax]
    vcvtpd2dq ymm2, [eax+64]
    vcvttpd2dq ymm3, [eax]
    vcvtpd2udq ymm4, [eax]
    vcvttpd2udq ymm5, [eax]
    vcvtqq2ps ymm6, [eax]
    vcvtuqq2ps ymm7, [eax]
    vcvtpd2ps ymm1 {k1} {z}, [eax+128]
{$endif CPUX86_64}
  end;

{$asmmode att}
procedure code_att; assembler; nostackframe;
  asm
{$ifdef CPUX86_64}
    vcvtpd2ps (%rax),%ymm1
    vcvtpd2dq 64(%rax),%ymm2
    vcvttpd2dq (%rax),%ymm3
    vcvtpd2udq (%rax),%ymm4
    vcvttpd2udq (%rax),%ymm5
    vcvtqq2ps (%rax),%ymm6
    vcvtuqq2ps (%rax),%ymm7
    vcvtpd2ps 128(%rax),%ymm1{%k1}{z}
{$else CPUX86_64}
    vcvtpd2ps (%eax),%ymm1
    vcvtpd2dq 64(%eax),%ymm2
    vcvttpd2dq (%eax),%ymm3
    vcvtpd2udq (%eax),%ymm4
    vcvttpd2udq (%eax),%ymm5
    vcvtqq2ps (%eax),%ymm6
    vcvtuqq2ps (%eax),%ymm7
    vcvtpd2ps 128(%eax),%ymm1{%k1}{z}
{$endif CPUX86_64}
  end;

const
  code_expected : array[0..49] of byte = (
    $62,$F1,$FD,$48,$5A,$08,            // vcvtpd2ps ymm1, zmmword ptr [rax]
    $62,$F1,$FF,$48,$E6,$50,$01,        // vcvtpd2dq ymm2, zmmword ptr [rax+64]
    $62,$F1,$FD,$48,$E6,$18,            // vcvttpd2dq ymm3, zmmword ptr [rax]
    $62,$F1,$FC,$48,$79,$20,            // vcvtpd2udq ymm4, zmmword ptr [rax]
    $62,$F1,$FC,$48,$78,$28,            // vcvttpd2udq ymm5, zmmword ptr [rax]
    $62,$F1,$FC,$48,$5B,$30,            // vcvtqq2ps ymm6, zmmword ptr [rax]
    $62,$F1,$FF,$48,$7A,$38,            // vcvtuqq2ps ymm7, zmmword ptr [rax]
    $62,$F1,$FD,$C9,$5A,$48,$02         // vcvtpd2ps ymm1 {k1} {z}, zmmword ptr [rax+128]
  );

var
  failed : boolean = false;

procedure check(const name : string; codeptr : CodePointer; const expected : array of byte);
  var
    i : longint;
  begin
    for i:=0 to high(expected) do
      if PByte(codeptr)[i]<>expected[i] then
        begin
          writeln(name,': mismatch at offset ',i,', expected $',hexstr(expected[i],2),', got $',hexstr(PByte(codeptr)[i],2));
          failed:=true;
          exit;
        end;
  end;

begin
  check('code_intel',CodePointer(@code_intel),code_expected);
  check('code_att',CodePointer(@code_att),code_expected);
  if failed then
    halt(1);
  writeln('ok');
end.
