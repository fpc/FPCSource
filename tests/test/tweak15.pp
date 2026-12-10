{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ A class threadvar can hold an interface field of a record with the Weak
  attribute too (see tweak14). }
program tweak15;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  TRec = record
    [Weak] Faint: IInterface;
  end;

  THolder = class
  public
    class threadvar Held: TRec;
  end;

var
  gStrong: IInterface;
begin
  gStrong := TInterfacedObject.Create;
  THolder.Held.Faint := gStrong;
  if (gStrong as TInterfacedObject).RefCount <> 1 then
    Halt(1);
  if THolder.Held.Faint <> gStrong then
    Halt(2);
  gStrong := nil;
  if THolder.Held.Faint <> nil then
    Halt(3);
  Writeln('ok');
end.
