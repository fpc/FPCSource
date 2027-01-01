{ %fail }
{ %cpu=i386,x86_64 }

{ an asm block cannot access an inline variable after the end of its block }
program tinlvarf97;

{$mode objfpc}
{$modeswitch inlinevars}
{$asmmode intel}

procedure Test;
begin
  begin
    var z: longint := 1;
  end;
  asm
    mov eax, z
  end ['eax'];
end;

begin
  Test;
end.
