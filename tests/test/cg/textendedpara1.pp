{ %CPU=i386 }
{ %TARGET=linux }

{ an extended is passed without a read behind its 10 bytes }

{$mode objfpc}

uses
  BaseUnix;

const
  PageSize = 4096;

function ByValue(e: extended; i: longint): extended;
begin
  ByValue := e + i;
end;

function ByConst(const e: extended; i: longint): extended;
begin
  ByConst := e - i;
end;

function CDecl1(e: extended; i: longint): extended; cdecl;
begin
  CDecl1 := e * i;
end;

var
  p: pbyte;
  e: pextended;
begin
  p := Fpmmap(nil, 2 * PageSize, PROT_READ or PROT_WRITE, MAP_PRIVATE or MAP_ANONYMOUS, -1, 0);
  if p = pbyte(MAP_FAILED) then
    Halt(1);
  { the second page is gone, the value ends at the end of the first one }
  if Fpmunmap(p + PageSize, PageSize) <> 0 then
    Halt(2);
  e := pextended(p + PageSize - 10);
  e^ := 1.5;
  if ByValue(e^, 2) <> 3.5 then
    Halt(3);
  if ByConst(e^, 1) <> 0.5 then
    Halt(4);
  if CDecl1(e^, 2) <> 3 then
    Halt(5);
  WriteLn('ok');
end.
