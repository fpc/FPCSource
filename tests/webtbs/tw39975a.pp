{ %target=win32,win64,linux }
{ %cpu=i386,x86_64,aarch64 }
{ the elements of a dynamic array constant are in read-only memory, unless one
  of them is written at run time. Only for targets where writing to read-only
  data is known to raise an access violation }
program tw39975a;

{$mode objfpc}{$H+}

uses
  SysUtils;

resourcestring
  rs1 = 'one';

{$WRITEABLECONST OFF}
const
  CA: array of ansistring = ('ab', 'cd');
  CI: array of longint = (7, 8);
  CR: array of ansistring = (rs1);
  CW: array of widestring = ('ef');
  CE: array of widestring = ('', '');
  { each array has its own elements }
  CN: array of array of ansistring = (('gh'), (rs1), ('ij'));
  CF: array of array of ansistring = ((rs1), ('kl'));
{$WRITEABLECONST ON}

function CanWrite(aPlace: PByte): boolean;
var
  lOld: byte;
begin
  Result:=true;
  try
    lOld:=aPlace^;
    aPlace^:=lOld xor $ff;
    aPlace^:=lOld;
  except
    on EAccessViolation do
      Result:=false;
  end;
end;

begin
  if CanWrite(PByte(@CA[0])) then
    halt(1);
  if CanWrite(PByte(@CI[0])) then
    halt(2);
  if not CanWrite(PByte(@CR[0])) then
    halt(3);
  if CanWrite(PByte(@CW[0]))<>{$ifdef FPC_WINLIKEWIDESTRING}true{$else}false{$endif} then
    halt(4);
  if CanWrite(PByte(@CN[0])) then
    halt(5);
  if CanWrite(PByte(@CN[0][0])) then
    halt(6);
  if not CanWrite(PByte(@CN[1][0])) then
    halt(7);
  if CanWrite(PByte(@CN[2][0])) then
    halt(8);
  if (CA[0]<>'ab') or (CR[0]<>'one') or (CW[0]<>'ef') or (CN[1][0]<>'one') then
    halt(9);
  if CanWrite(PByte(@CE[0])) then
    halt(10);
  if not CanWrite(PByte(@CF[0][0])) then
    halt(11);
  if CanWrite(PByte(@CF[1][0])) then
    halt(12);
  { the pointer to the elements is not written }
  if CanWrite(PByte(@CR)) then
    halt(13);
  if CanWrite(PByte(@CW)) then
    halt(14);
  writeln('ok');
end.
