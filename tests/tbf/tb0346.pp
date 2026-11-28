{ %FAIL }
{ %CPU=x86_64 }

{ instructions with a sibmem operand require a SIB byte, so RIP-relative
  addressing cannot be encoded; this must be rejected instead of producing
  an invalid encoding (the error is reported by the compiler's internal
  assembler, or by the external assembler when -Aas is used) }
program tb0346;

{$asmmode intel}

var
  buf : array[0..1023] of byte;

procedure p; assembler; nostackframe;
  asm
    tileloadd tmm1, [rip+buf]
  end;

begin
end.
