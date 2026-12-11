{ %target=win64 }

{ the IMAGEBASE directive gives a 64-bit Windows program a base above 4 GB, as
  the -WB option does: the base in the file's header is the one the source
  gave }
program timagebase1;

{$IMAGEBASE $140000000}

function GetModuleFileNameA(hModule: PtrUInt; lpFilename: PAnsiChar; nSize: LongWord): LongWord; stdcall; external 'kernel32' name 'GetModuleFileNameA';

var
  name: array[0..1023] of AnsiChar;
  f: file;
  header: array[0..1023] of byte;
  got: LongInt;
  opt: PtrUInt;
begin
  if GetModuleFileNameA(0,@name[0],sizeof(name))=0 then
    halt(1);
  FileMode:=0;
  assign(f,PAnsiChar(@name[0]));
  {$i-}
  reset(f,1);
  {$i+}
  if IOResult<>0 then
    halt(2);
  blockread(f,header,sizeof(header),got);
  close(f);
  if got<sizeof(header) then
    halt(3);
  opt:=PLongWord(@header[$3c])^+4+20;
  if PWord(@header[opt])^<>$20b then
    halt(4);
  if PQWord(@header[opt+24])^<>$140000000 then
    halt(5);
  writeln('ok');
end.
