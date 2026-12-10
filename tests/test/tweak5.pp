{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ %NORUN }
{ %OPT=-vw }
{ %EXPECTMSGS=5055 }
{ System.WeakAttribute where it is not honoured is warned about: on a
  dynamic array of interfaces (as on a static array), whose
  references stay counted. }
program tweak5;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  THolder = class
  public
    [Weak] Many: array of IInterface;
  end;

begin
end.
