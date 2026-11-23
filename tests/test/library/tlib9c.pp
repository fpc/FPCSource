{ %target=linux }
{ %cpu=x86_64 }
{ %needlibrary }

{ The virtual method table of a class in the position independent library of
  tlib9a.pp holds addresses, which the dynamic loader writes when it loads the
  library; after that the pages holding it must be read-only. The program
  loads the library and checks, from the library's file, that the table is in
  its .data.rel.ro section, writable when linked, and inside its PT_GNU_RELRO
  range, and from /proc/self/maps that its page is not writable now. }
program tlib9c;

{$mode objfpc}{$h+}

uses
  dynlibs;

const
  LibName = 'libtlib9a.so';
  PT_LOAD = 1;
  PT_GNU_RELRO = $6474e552;
  SHF_WRITE = 1;
  SHF_ALLOC = 2;

type
  TSquareVmt = function: pointer;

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

  TElf64Shdr = packed record
    sh_name: longword;
    sh_type: longword;
    sh_flags: qword;
    sh_addr: qword;
    sh_offset: qword;
    sh_size: qword;
    sh_link: longword;
    sh_info: longword;
    sh_addralign: qword;
    sh_entsize: qword;
  end;

procedure fail(code: longint; const msg: string);
begin
  writeln(msg);
  halt(code);
end;

{ the maps lines of the process, split at their first space and at the
  fields after it: the range's start and end, the permissions, the offset
  and the path; LibBase answers the start of the library's mapping at offset
  0, MappingWritable whether the mapping holding p is writable }
function ParseRange(const s: string; out first, last: qword): boolean;
var
  dash, space, code: longint;
begin
  Result:=false;
  dash:=pos('-',s);
  space:=pos(' ',s);
  if (dash=0) or (space<dash) then
    exit;
  val('$'+copy(s,1,dash-1),first,code);
  if code<>0 then
    exit;
  val('$'+copy(s,dash+1,space-dash-1),last,code);
  Result:=code=0;
end;

function LibBase: qword;
var
  t: text;
  s, rest: string;
  first, last: qword;
  space: longint;
begin
  assign(t,'/proc/self/maps');
  reset(t);
  while not eof(t) do
    begin
      readln(t,s);
      if not ParseRange(s,first,last) then
        continue;
      if copy(s,length(s)-length(LibName),length(LibName)+1)<>'/'+LibName then
        continue;
      { the permissions, then the offset }
      space:=pos(' ',s);
      rest:=copy(s,space+6,8);
      if rest='00000000' then
        begin
          close(t);
          Result:=first;
          exit;
        end;
    end;
  close(t);
  fail(8,'no mapping of '+LibName+' at offset 0');
  Result:=0;
end;

function MappingWritable(p: pointer): boolean;
var
  t: text;
  s: string;
  first, last, a: qword;
begin
  a:=qword(ptruint(p));
  assign(t,'/proc/self/maps');
  reset(t);
  while not eof(t) do
    begin
      readln(t,s);
      if not ParseRange(s,first,last) then
        continue;
      if (a>=first) and (a<last) then
        begin
          close(t);
          MappingWritable:=s[pos(' ',s)+2]='w';
          exit;
        end;
    end;
  close(t);
  writeln('no mapping holds $',hexstr(p));
  halt(3);
end;

{ reads the library's file: fails unless rel, an address of the library as
  linked, is in its .data.rel.ro section with that section writable, and
  inside its PT_GNU_RELRO range }
procedure CheckPlacement(rel: qword);
var
  f: file;
  ehdr: TElf64Ehdr;
  phdr: TElf64Phdr;
  shdr, strhdr: TElf64Shdr;
  name: string[32];
  i, len: longint;
  found, inrelro: boolean;
begin
  assign(f,LibName);
  {$i-}
  reset(f,1);
  {$i+}
  if ioresult<>0 then
    fail(8,'cannot open '+LibName);
  blockread(f,ehdr,sizeof(ehdr));
  if (ehdr.e_shentsize<>sizeof(shdr)) or (ehdr.e_phentsize<>sizeof(phdr)) or
     (ehdr.e_shstrndx>=ehdr.e_shnum) then
    fail(8,LibName+': its headers are not 64-bit ELF ones');
  { the library's mapping at offset 0 starts at its load bias only if its
    first PT_LOAD is linked at address 0 from offset 0, as ld links it }
  for i:=0 to ehdr.e_phnum-1 do
    begin
      seek(f,int64(ehdr.e_phoff)+int64(i)*sizeof(phdr));
      blockread(f,phdr,sizeof(phdr));
      if phdr.p_type=PT_LOAD then
        begin
          if (phdr.p_vaddr<>0) or (phdr.p_offset<>0) then
            fail(8,LibName+': its first PT_LOAD is not linked at address 0 from offset 0');
          break;
        end;
    end;
  seek(f,int64(ehdr.e_shoff)+int64(ehdr.e_shstrndx)*sizeof(shdr));
  blockread(f,strhdr,sizeof(strhdr));
  found:=false;
  for i:=0 to ehdr.e_shnum-1 do
    begin
      seek(f,int64(ehdr.e_shoff)+int64(i)*sizeof(shdr));
      blockread(f,shdr,sizeof(shdr));
      if ((shdr.sh_flags and SHF_ALLOC)=0) or
         (rel<shdr.sh_addr) or (rel>=shdr.sh_addr+shdr.sh_size) then
        continue;
      found:=true;
      if shdr.sh_name>=strhdr.sh_size then
        fail(8,LibName+': a section name lies outside its string table');
      seek(f,int64(strhdr.sh_offset)+shdr.sh_name);
      len:=0;
      name:='';
      repeat
        inc(len);
        blockread(f,name[len],1);
      until (name[len]=#0) or (len=high(name)) or (shdr.sh_name+len>=strhdr.sh_size);
      if name[len]<>#0 then
        fail(8,LibName+': a section name is not terminated within its string table');
      setlength(name,len-1);
      if name<>'.data.rel.ro' then
        fail(6,'the virtual method table is in '+name+', not in .data.rel.ro');
      if (shdr.sh_flags and SHF_WRITE)=0 then
        fail(6,'the .data.rel.ro section holding the virtual method table is not writable when linked');
      break;
    end;
  if not found then
    fail(6,'no section of '+LibName+' holds the virtual method table');
  inrelro:=false;
  for i:=0 to ehdr.e_phnum-1 do
    begin
      seek(f,int64(ehdr.e_phoff)+int64(i)*sizeof(phdr));
      blockread(f,phdr,sizeof(phdr));
      if (phdr.p_type=PT_GNU_RELRO) and (rel>=phdr.p_vaddr) and
         (rel<phdr.p_vaddr+phdr.p_memsz) then
        inrelro:=true;
    end;
  close(f);
  if not inrelro then
    fail(7,'the virtual method table is outside the PT_GNU_RELRO range of '+LibName);
end;

var
  lib: TLibHandle;
  squarevmt: TSquareVmt;
  vmt: pointer;
  base: qword;
begin
  lib:=LoadLibrary('./'+LibName);
  if lib=NilHandle then
    fail(4,'cannot load '+LibName);
  squarevmt:=TSquareVmt(GetProcAddress(lib,'SquareVmt'));
  if not assigned(squarevmt) then
    fail(5,LibName+' exports no SquareVmt');
  vmt:=squarevmt();
  base:=LibBase;
  if (pbyte(ptruint(base))[0]<>$7f) or (pbyte(ptruint(base))[1]<>ord('E')) then
    fail(8,'no ELF header at the start of '+LibName+'''s mapping');
  CheckPlacement(qword(ptruint(vmt))-base);
  if MappingWritable(vmt) then
    fail(1,'the virtual method table at $'+hexstr(vmt)+' is writable');
  writeln('ok');
end.
