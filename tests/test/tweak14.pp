{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ A thread variable can hold an interface field of a record with the Weak
  attribute: it is not counted, and reads nil once its object is destroyed. }
program tweak14;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  TRec = record
    [Weak] Faint: IInterface;
  end;

threadvar
  tHeld: TRec;

var
  gStrong: IInterface;
begin
  gStrong := TInterfacedObject.Create;
  tHeld.Faint := gStrong;
  if (gStrong as TInterfacedObject).RefCount <> 1 then
    Halt(1);
  if tHeld.Faint <> gStrong then
    Halt(2);
  gStrong := nil;
  if tHeld.Faint <> nil then
    Halt(3);
  Writeln('ok');
end.
