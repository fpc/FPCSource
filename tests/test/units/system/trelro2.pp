{ %target=linux }
{ %cpu=x86_64 }
{ %opt=-Aelf -Cg -k-z -knorelro }

{ The compiler asks the linker for PT_GNU_RELRO ahead of the user's own linker
  options, so a -z norelro of the user's still wins: this static program,
  linked with one, has no PT_GNU_RELRO header (and so its .data.rel.ro stays
  writable, the cost of opting out). }
program trelro2;

{$mode objfpc}

const
  PT_DYNAMIC = 2;
  PT_INTERP = 3;
  PT_GNU_RELRO = $6474e552;
  AT_NULL = 0;
  AT_PHDR = 3;
  AT_PHENT = 4;
  AT_PHNUM = 5;

type
  TAuxv = record
    a_type, a_val: ptruint;
  end;
  PAuxv = ^TAuxv;

  TElf64Phdr = packed record
    p_type: longword;
    p_flags: longword;
    p_offset: qword;
    p_vaddr: qword;
    p_paddr: qword;
    p_filesz: qword;
    p_memsz: qword;
    p_align: qword;
  end;
  PElf64Phdr = ^TElf64Phdr;

procedure fail(code: longint; const msg: string);
begin
  writeln(msg);
  halt(code);
end;

var
  p: ppointer;
  auxv: PAuxv;
  phdr: PElf64Phdr;
  phent, phnum, i: ptruint;
begin
  p:=ppointer(envp);
  while assigned(p^) do
    inc(p);
  inc(p);
  auxv:=PAuxv(p);
  phdr:=nil;
  phent:=0;
  phnum:=0;
  while auxv^.a_type<>AT_NULL do
    begin
      case auxv^.a_type of
        AT_PHDR: phdr:=PElf64Phdr(auxv^.a_val);
        AT_PHENT: phent:=auxv^.a_val;
        AT_PHNUM: phnum:=auxv^.a_val;
      end;
      inc(auxv);
    end;
  if not assigned(phdr) or (phent<>sizeof(TElf64Phdr)) or (phnum=0) then
    fail(4,'the auxiliary vector names no program headers');
  for i:=0 to phnum-1 do
    begin
      if (phdr^.p_type=PT_DYNAMIC) or (phdr^.p_type=PT_INTERP) then
        fail(4,'the program is linked dynamically');
      if phdr^.p_type=PT_GNU_RELRO then
        fail(1,'the program has PT_GNU_RELRO although it was linked with -z norelro');
      inc(phdr);
    end;
  writeln('ok');
end.
