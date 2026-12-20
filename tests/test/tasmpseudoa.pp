{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %SCANMESSAGES=2003,7012,7013,7112,7113,7151,7152,7153 }
{ errors of Delphi's Win64 assembler pseudo-ops .PUSHNV, .SAVENV, .PARAMS and
  .NOFRAME found while parsing, the errors of the frame size are found by the
  code generator and tested by tasmpseudon and tasmpseudoo }
program tasmpseudoa;

{$mode delphi}
{$asmmode intel}

var
  n: longint;

{ a frame pseudo-op belongs to a pure assembler routine: an assembler block in
  a Pascal routine has no prologue of its own for it to describe }
procedure pa;
begin
  asm
    .PUSHNV RBX  { @msg=7151 }
  end;
end;

{ .PARAMS in an assembler block of a Pascal routine }
procedure pk;
begin
  asm
    .PARAMS 4  { @msg=7151 }
  end;
end;

{ a nostackframe routine has no prologue for .PUSHNV to describe }
procedure pb; assembler; nostackframe;
asm
  .PUSHNV RBX  { @msg=7152 }
end;

{ .SAVENV in a nostackframe routine: no prologue saves it }
procedure pj; assembler; nostackframe;
asm
  .SAVENV XMM6  { @msg=7152 }
end;

{ .PARAMS in a nostackframe routine: no prologue allocates the area }
procedure pp; assembler; nostackframe;
asm
  .PARAMS 4  { @msg=7152 }
end;

{ the compiler writes the unwind data of a routine using the frame pseudo-ops
  itself, so SEH directives cannot follow them }
procedure pc;
asm
  .PUSHNV RBX
  .seh_pushreg rsi  { @msg=7153 }
end;

{ nor can the frame pseudo-ops follow SEH directives }
procedure pd;
asm
  .seh_endprologue
  .PARAMS 4  { @msg=7153 }
end;

{ pushing RSP is no way to save it (Delphi accepts it and writes a meaningless
  unwind code) }
procedure pe;
asm
  .PUSHNV RSP  { @msg=7113 }
end;

{ .SAVENV saves an XMM register, not a YMM one (Delphi refuses it too) }
procedure pf;
asm
  .SAVENV YMM6  { @msg=7113 }
end;

{ .PUSHNV takes a 64-bit register }
procedure ph;
asm
  .PUSHNV EBX  { @msg=7113 }
end;

{ .PARAMS takes a constant expression }
procedure pi;
asm
  .PARAMS n  { @msg=7013 }
end;

{ .PARAMS needs its count: an empty one is not 0 }
procedure pm;
asm
  .PARAMS  { @msg=7012 }
end;

{ a .PARAMS count past the reader's guard against overflowing the area's size }
procedure ps;
asm
  .PARAMS 33554432  { @msg=7112 }
end;

{ one register to a line, this is a fatal error so it must be the last test }
procedure pg;
asm
  .PUSHNV RBX, RSI  { @msg=2003 }
end;

begin
end.
