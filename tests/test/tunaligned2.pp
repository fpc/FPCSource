{ %opt=-O2 }
{ an array of packed records can start at any address }
{$mode objfpc}
type
  TItem = packed record
    ref: int64;
    size: longword;
  end;
  PItem = ^TItem;
  TItems = array[0..3] of TItem;
  PItems = ^TItems;
  TItems2 = array[0..1] of TItems;
  PItems2 = ^TItems2;
  TFar = packed record
    gap: array[0..32760] of byte;
    ref: int64;
  end;
  PFar = ^TFar;
const
  cref = int64($8102030405060708);
var
  buf: array[0..32799] of byte;
  p: pbyte;
  one: longint = 1;

procedure check(nr: longint; at: sizeint; v: int64);
var
  got: int64;
begin
  move(p[at],got,sizeof(got));
  if (got<>cref) or (v<>cref) then
    begin
      writeln('error ',nr);
      halt(nr);
    end;
  fillchar(buf,sizeof(buf),0);
end;

{ the store must not change the value }
function storevar(var a: TItems; v: int64): int64;
begin
  a[0].ref:=v;
  result:=v;
end;

function storeopen(var a: array of TItem; v: int64): int64;
begin
  a[0].ref:=v;
  result:=v;
end;

function loadconst(const a: TItems): int64;
begin
  result:=a[0].ref;
end;

begin
  p:=pbyte(align(@buf[0],16))+1;
  PItems(p)^[0].ref:=cref;
  check(1,0,PItems(p)^[0].ref);
  PItems(p)^[one].ref:=cref;
  check(2,sizeof(TItem),PItems(p)^[one].ref);
  PItem(p)[0].ref:=cref;
  check(3,0,PItem(p)[0].ref);
  PItem(p)[one].ref:=cref;
  check(4,sizeof(TItem),PItem(p)[one].ref);
  PItems2(p)^[0][0].ref:=cref;
  check(5,0,PItems2(p)^[0][0].ref);
  check(6,0,storevar(PItems(p)^,cref));
  check(7,0,storeopen(PItems(p)^,cref));
  PItems(p)^[0].ref:=cref;
  check(8,0,loadconst(PItems(p)^));
  PFar(p)^.ref:=cref;
  check(9,sizeof(TFar)-sizeof(int64),PFar(p)^.ref);
  writeln('ok');
end.
