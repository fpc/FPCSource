{ %CPU=i386,x86_64 }

{ Checks that the size of a memory operand without size is taken from the
  instruction if all its forms have the same memory operand size (e.g. vldmxcsr,
  sete, lldt); this caused the error "No size specified and unable to determine
  the size of the operands". The expected bytes were generated with GNU as.
  The instructions are only assembled, never executed. }

program tasm35;

{$mode objfpc}

{$asmmode intel}
procedure code_intel; assembler; nostackframe;
  asm
{$ifdef CPUX86_64}
    vldmxcsr [rax]
    vstmxcsr [rax+4]
    sete [rax]
    setnz [rax+1]
    lldt [rax]
    ltr [rax]
    lmsw [rax]
{$else CPUX86_64}
    vldmxcsr [eax]
    vstmxcsr [eax+4]
    sete [eax]
    setnz [eax+1]
    lldt [eax]
    ltr [eax]
    lmsw [eax]
{$endif CPUX86_64}
  end;

{$asmmode att}
procedure code_att; assembler; nostackframe;
  asm
{$ifdef CPUX86_64}
    vldmxcsr (%rax)
    vstmxcsr 4(%rax)
    sete (%rax)
    setnz 1(%rax)
    lldt (%rax)
    ltr (%rax)
    lmsw (%rax)
{$else CPUX86_64}
    vldmxcsr (%eax)
    vstmxcsr 4(%eax)
    sete (%eax)
    setnz 1(%eax)
    lldt (%eax)
    ltr (%eax)
    lmsw (%eax)
{$endif CPUX86_64}
  end;

const
  code_expected : array[0..24] of byte = (
    $C5,$F8,$AE,$10,                    // vldmxcsr [rax]
    $C5,$F8,$AE,$58,$04,                // vstmxcsr [rax+4]
    $0F,$94,$00,                        // sete [rax]
    $0F,$95,$40,$01,                    // setnz [rax+1]
    $0F,$00,$10,                        // lldt [rax]
    $0F,$00,$18,                        // ltr [rax]
    $0F,$01,$30                         // lmsw [rax]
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
