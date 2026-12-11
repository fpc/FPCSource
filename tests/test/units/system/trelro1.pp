{ %target=linux }
{ %cpu=x86_64 }
{ %opt=-Aelf -Cg }

{ TObject's virtual method table is in the run time library, which is
  position independent on x86_64-linux, so it is in .data.rel.ro: written by
  relocation, read-only after that. A static program has no dynamic loader to
  make it read-only; FPC's own start does, within the PT_GNU_RELRO range the
  compiler asks the linker for. The program checks that it is static, that the
  pages holding that table and its own class's are not writable, and that its
  ordinary data still is. }
program trelro1;

{$mode objfpc}

const
  PT_DYNAMIC = 2;
  PT_INTERP = 3;
  AT_NULL = 0;
  AT_PHDR = 3;
  AT_PHENT = 4;
  AT_PHNUM = 5;

type
  TShape = class
    function Area: double; virtual;
  end;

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

var
  sentinel: longint = 1;

function TShape.Area: double;
begin
  Result:=1;
end;

procedure fail(code: longint; const msg: string);
begin
  writeln(msg);
  halt(code);
end;

{ reads the program's own headers from the auxiliary vector: fails if the
  program is linked dynamically }
procedure CheckStatic;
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
      inc(phdr);
    end;
end;

{ true if the mapping holding p is writable; the program fails if no mapping
  holds it }
function MappingWritable(p: pointer): boolean;
var
  t: text;
  s: shortstring;
  dash, space, code: longint;
  first, last, a: qword;
begin
  a:=qword(ptruint(p));
  assign(t,'/proc/self/maps');
  reset(t);
  while not eof(t) do
    begin
      readln(t,s);
      dash:=pos('-',s);
      space:=pos(' ',s);
      if (dash=0) or (space<dash) then
        continue;
      val('$'+copy(s,1,dash-1),first,code);
      if code<>0 then
        continue;
      val('$'+copy(s,dash+1,space-dash-1),last,code);
      if code<>0 then
        continue;
      if (a>=first) and (a<last) then
        begin
          close(t);
          MappingWritable:=s[space+2]='w';
          exit;
        end;
    end;
  close(t);
  writeln('no mapping holds $',hexstr(p));
  halt(3);
end;

begin
  CheckStatic;
  if MappingWritable(pointer(TObject)) then
    fail(1,'TObject''s virtual method table at $'+hexstr(pointer(TObject))+' is writable');
  if MappingWritable(pointer(TShape)) then
    fail(2,'TShape''s virtual method table at $'+hexstr(pointer(TShape))+' is writable');
  if not MappingWritable(@sentinel) then
    fail(6,'the initialized variable at $'+hexstr(@sentinel)+' is not writable');
  sentinel:=2;
  writeln('ok');
end.
