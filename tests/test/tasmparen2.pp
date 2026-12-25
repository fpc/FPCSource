{ %fail }
{ %cpu=i386,x86_64 }
{ %scanmessages=7026 }
{ not has no left operand, with or without parentheses around it }
program tasmparen2;

{$asmmode intel}

procedure P; assembler;
asm
  mov eax, 1 not 2                   // { @msg=7026 }
  mov eax, (1) not 2                 // { @msg=7026 }
  mov eax, (1 not 2)                 // { @msg=7026 }
  dd [1] not 2                       // { @msg=7026 }
  mov eax, (1 or not 2)
  mov eax, not (1 or 2)
  dd [1 or 2], [6 xor 2]
end;

begin
end.
