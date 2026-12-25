{ %OPT=-O3 -Oodeadstore }
{ an assignment to a part of a variable does not make a preceding assignment
  to the whole variable dead, the other parts keep their values; the same
  applies to an assignment to a variable typecasted to a managed type, it
  releases the old value; aligned, unaligned and volatile keep the location
  of their argument }
program tdeadstr5;

{$mode objfpc}

type
  trec64 = record
    lo, hi : longint;
  end;

  trec32 = record
    lo, hi : word;
  end;

function f64(v : longint) : int64;
  var
    x : int64;
  begin
    x:=$1122334455667788;
    trec64(x).lo:=v;
    f64:=x;
  end;

procedure p(out v : longint);
  begin
    v:=paramcount+5;
  end;

function fout : int64;
  var
    x : int64;
  begin
    x:=$1122334455667788;
    p(trec64(x).lo);
    fout:=x;
  end;

function f32(v : word) : longint;
  var
    x : longint;
  begin
    x:=$11223344;
    trec32(x).lo:=v;
    f32:=x;
  end;

function managed(p : pointer;const s : ansistring) : boolean;
  begin
    p:=nil;
    ansistring(p):=s;
    result:=ansistring(p)=s;
    ansistring(p):='';
  end;

function managedintf(p : pointer;const i : IInterface) : boolean;
  begin
    p:=nil;
    IInterface(p):=i;
    result:=IInterface(p)=i;
    IInterface(p):=nil;
  end;

function managedunaligned(p : pointer;const s : ansistring) : boolean;
  begin
    p:=nil;
    unaligned(ansistring(p)):=s;
    result:=ansistring(p)=s;
    ansistring(p):='';
  end;

function fvolatile(v : longint) : int64;
  var
    x : int64;
  begin
    x:=$1122334455667788;
    trec64(volatile(x)).lo:=v;
    fvolatile:=x;
  end;

function fvolatileconst : longint;
  var
    x : longint;
  begin
    x:=1;
    volatile(x):=2;
    fvolatileconst:=x;
  end;

begin
  if f64(5)<>$1122334400000005 then
    halt(1);
  if f32(5)<>$11220005 then
    halt(2);
  if fout<>$1122334400000005 then
    halt(3);
  if not(managed(pointer(1),paramstr(0))) then
    halt(4);
  if not(managedintf(pointer(1),TInterfacedObject.Create)) then
    halt(5);
  if not(managedunaligned(pointer(1),paramstr(0))) then
    halt(6);
  if fvolatile(5)<>$1122334400000005 then
    halt(7);
  if fvolatileconst<>2 then
    halt(8);
  writeln('ok');
end.
