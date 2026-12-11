{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ %FAIL }
{ %EXPECTMSGS=3069 }
{ A [Weak] interface field is not passed to an out parameter of the
  interface type. Delphi 13 accepts it; this is stricter. }
program tweak4;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  THolder = class
  public
    Other: IInterface;
    [Weak] Faint: IInterface;
  end;

procedure Give(aNumber: LongInt; out aRef: IInterface);
begin
  aRef := nil;
end;

var
  gHolder: THolder;
begin
  gHolder := THolder.Create;
  Give(1, gHolder.Faint);
end.
