{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ %FAIL }
{ %EXPECTMSGS=3069 }
{ A [Weak] local interface variable is not passed to a var parameter of the
  interface type: the routine would count it, and what it stores there would
  not be known as a weak reference. Delphi 13 accepts it; this is
  stricter. }
program tweak8;

{$mode delphi}
{$modeswitch prefixedattributes}

procedure Take(var aRef: IInterface);
begin
  aRef := nil;
end;

procedure Run;
var
  [Weak] lFaint: IInterface;
begin
  Take(lFaint);
end;

begin
  Run;
end.
