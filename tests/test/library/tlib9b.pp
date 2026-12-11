{ %target=linux }
{ %cpu=x86_64 }
{ %needlibrary }

{ The read-only data of the position independent library of tlib9a.pp holds
  addresses, which the dynamic loader writes when it loads the library. In
  .rodata, which the internal object writer used, they made the library need
  text relocations (DT_TEXTREL): the loader had to make the pages holding its
  code writable to relocate them. The program reads the library's one dynamic
  section and fails if the library asks for text relocations, or if that
  section is not a whole number of entries ended by DT_NULL. }
program tlib9b;

{$mode objfpc}

const
  LibName = 'libtlib9a.so';
  ELFCLASS64 = 2;
  ELFDATA2LSB = 1;
  PT_DYNAMIC = 2;
  DT_NULL = 0;
  DT_TEXTREL = 22;
  DT_FLAGS = 30;
  DF_TEXTREL = 4;

type
  TElf64Ehdr = packed record
    e_ident: array[0..15] of byte;
    e_type: word;
    e_machine: word;
    e_version: longword;
    e_entry: qword;
    e_phoff: qword;
    e_shoff: qword;
    e_flags: longword;
    e_ehsize: word;
    e_phentsize: word;
    e_phnum: word;
    e_shentsize: word;
    e_shnum: word;
    e_shstrndx: word;
  end;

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

  TElf64Dyn = packed record
    d_tag: int64;
    d_val: qword;
  end;

var
  f: file;
  ehdr: TElf64Ehdr;
  phdr, dynphdr: TElf64Phdr;
  dyn: TElf64Dyn;
  i, dynamics: longint;
  j, count, size: qword;
  terminated: boolean;

procedure fail(code: longint; const msg: string);
begin
  writeln(msg);
  halt(code);
end;

begin
  assign(f,LibName);
  {$i-}
  reset(f,1);
  {$i+}
  if ioresult<>0 then
    fail(3,'cannot open '+LibName);
  size:=filesize(f);
  if size<sizeof(ehdr) then
    fail(4,LibName+' is shorter than an ELF header');
  blockread(f,ehdr,sizeof(ehdr));
  if (ehdr.e_ident[0]<>$7f) or (ehdr.e_ident[1]<>ord('E')) or
     (ehdr.e_ident[2]<>ord('L')) or (ehdr.e_ident[3]<>ord('F')) or
     (ehdr.e_ident[4]<>ELFCLASS64) or (ehdr.e_ident[5]<>ELFDATA2LSB) then
    fail(4,LibName+' is not a 64-bit little endian ELF file');
  if ehdr.e_phentsize<>sizeof(phdr) then
    fail(4,LibName+': its program header entries are not 64-bit ELF ones');
  if (ehdr.e_phoff>size) or (qword(ehdr.e_phnum)*sizeof(phdr)>size-ehdr.e_phoff) then
    fail(4,LibName+': its program headers run past the end of the file');
  dynamics:=0;
  for i:=0 to ehdr.e_phnum-1 do
    begin
      seek(f,int64(ehdr.e_phoff)+int64(i)*sizeof(phdr));
      blockread(f,phdr,sizeof(phdr));
      if phdr.p_type=PT_DYNAMIC then
        begin
          inc(dynamics);
          dynphdr:=phdr;
        end;
    end;
  if dynamics=0 then
    fail(2,LibName+' has no dynamic section');
  if dynamics>1 then
    fail(6,LibName+' has more than one dynamic section');
  if (dynphdr.p_offset>size) or (dynphdr.p_filesz>size-dynphdr.p_offset) then
    fail(5,LibName+': the dynamic section runs past the end of the file');
  if (dynphdr.p_filesz mod sizeof(dyn))<>0 then
    fail(5,LibName+': the dynamic section is not a whole number of entries');
  seek(f,int64(dynphdr.p_offset));
  count:=dynphdr.p_filesz div sizeof(dyn);
  terminated:=false;
  j:=0;
  while (j<count) and not terminated do
    begin
      blockread(f,dyn,sizeof(dyn));
      if dyn.d_tag=DT_NULL then
        terminated:=true
      else if dyn.d_tag=DT_TEXTREL then
        fail(1,LibName+' needs text relocations (DT_TEXTREL)')
      else if (dyn.d_tag=DT_FLAGS) and ((dyn.d_val and DF_TEXTREL)<>0) then
        fail(1,LibName+' needs text relocations (DF_TEXTREL)');
      inc(j);
    end;
  close(f);
  if not terminated then
    fail(5,LibName+': its dynamic section has no DT_NULL entry');
  writeln('ok');
end.
