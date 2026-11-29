{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ VariantChangeTypeEx to a UnicodeString converts its source, as it does for
  its other targets: it took the source's value as a string reference.  On
  win32 and win64 it is the system's function, which knows no such target
  and refuses it }
program tvarchangeustr;

{$mode objfpc}

uses
  varutils;

procedure Convert(var src: TVarData; const expected: UnicodeString; code: longint);
var
  dest: TVarData;
  res: HRESULT;
begin
  VariantInit(dest);
  res:=VariantChangeTypeEx(dest,src,0,0,varUString);
{$if defined(win32) or defined(win64)}
  if res<>VAR_BADVARTYPE then
{$else}
  if (res<>VAR_OK) or (dest.vtype<>varUString) or (UnicodeString(dest.vustring)<>expected) then
{$endif}
    begin
      writeln('error ',code);
      halt(code);
    end;
  VariantClear(dest);
end;

var
  src: TVarData;
begin
  VariantInit(src);
  { 0 read as a string reference was an empty string }
  src.vtype:=varInteger;
  src.vinteger:=0;
  Convert(src,'0',1);
  src.vinteger:=7;
  Convert(src,'7',3);
  src.vtype:=varInt64;
  src.vint64:=81985529216486895;
  Convert(src,'81985529216486895',2);
  writeln('ok');
end.
