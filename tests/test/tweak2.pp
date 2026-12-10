{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ %RECOMPILE }
{ A [Weak] interface field declared in another unit is not reference
  counted in the unit using it and reads nil once its object is destroyed:
  the attribute is known from the unit's compiled interface, also when that
  is loaded from its file. }
program tweak2;

{$mode delphi}

uses
  uweak2;

type
  TObj = class(TInterfacedObject, IPing)
    function Ping: LongInt;
  end;

var
  gErrors: LongInt = 0;

function TObj.Ping: LongInt;
begin
  Result := 42;
end;

procedure Check(aRow: LongInt; aGot, aWant: LongInt);
begin
  if aGot <> aWant then
    begin
      Writeln('row ', aRow, ': got ', aGot, ', expected ', aWant);
      Inc(gErrors);
    end;
end;

procedure Run;
var
  lObj: TObj;
  lHolder, lOther: THolder;
begin
  lObj := TObj.Create;
  lObj._AddRef;
  lHolder := THolder.Create;
  lOther := THolder.Create;
  lHolder.Faint := lObj;
  lHolder.Both := lObj;
  lOther.Faint := lHolder.Both;
  Check(1, lObj.RefCount, 1);
  lHolder.Strong := lObj;
  Check(2, lObj.RefCount, 2);
  lHolder.Noted := lObj;
  Check(3, lObj.RefCount, 3);
  Check(4, lHolder.Both.Ping, 42);
  lOther.Free;
  lHolder.Strong := nil;
  lHolder.Noted := nil;
  Check(5, lObj._Release, 0);
  Check(6, Ord(Assigned(lHolder.Faint)), 0);
  Check(7, Ord(Assigned(lHolder.Both)), 0);
  lHolder.Free;
end;

begin
  Run;
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
