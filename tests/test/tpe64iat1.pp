{ %target=win64 }
{ %opt=-Xi }

{ The import lookup and import address tables of a 64-bit image start
  8-aligned, so every 8-byte entry of them is naturally aligned (a program
  that patches its import address table, for example, needs that for an
  atomic update of a slot).  The tables follow the 20-byte import
  descriptors: without the alignment they start at 4 mod 8 whenever the
  image imports from an even number of DLLs, so the test requires an even
  number (kernel32.dll and user32.dll) and fails if that changes. }

program tpe64iat1;

{$mode objfpc}

type
  TImportDescriptor = packed record
    OriginalFirstThunk,
    TimeDateStamp,
    ForwarderChain,
    Name,
    FirstThunk: dword;
  end;
  PImportDescriptor = ^TImportDescriptor;

function GetTickCount: dword; stdcall; external 'kernel32.dll';
function GetDesktopWindow: ptruint; stdcall; external 'user32.dll';

const
  PEOptionalHeaderMagic64 = $20b;
  DataDirectoryImport = 1;
  DataDirectoryIAT = 12;

var
  base: pbyte;
  pe, opt, dirs: ptruint;
  importrva: dword;
  desc: PImportDescriptor;
  count, bad: longint;

procedure check(rva: dword; const what: string);
begin
  if rva=0 then
    begin
      writeln(what,' is missing');
      inc(bad);
    end
  else if rva mod 8<>0 then
    begin
      writeln(what,' at RVA $',hexstr(rva,8),' is not 8-aligned');
      inc(bad);
    end;
end;

begin
  if (GetTickCount=0) and (GetDesktopWindow=0) then
    writeln('neither import answered');
  base:=pbyte(HInstance);
  pe:=plongword(base+$3c)^;
  if plongword(base+pe)^<>$4550 then
    halt(2);
  opt:=pe+24;
  if pword(base+opt)^<>PEOptionalHeaderMagic64 then
    halt(3);
  { NumberOfRvaAndSizes }
  if plongword(base+opt+108)^<=DataDirectoryIAT then
    halt(5);
  dirs:=opt+112;
  bad:=0;
  check(plongword(base+dirs+8*DataDirectoryIAT)^,'the import address table directory');
  importrva:=plongword(base+dirs+8*DataDirectoryImport)^;
  if importrva=0 then
    halt(6);
  desc:=PImportDescriptor(base+importrva);
  count:=0;
  while desc^.Name<>0 do
    begin
      check(desc^.OriginalFirstThunk,'an import lookup table');
      check(desc^.FirstThunk,'an import address table');
      inc(desc);
      inc(count);
    end;
  writeln(count,' DLLs imported, ',bad,' tables missing or not 8-aligned');
  { an odd number of DLLs would leave the old layout aligned by chance }
  if (count<2) or odd(count) then
    halt(4);
  if bad<>0 then
    halt(1);
end.
