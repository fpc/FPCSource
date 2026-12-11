{ %OPT=-O3 -Oodeadstore }
{ an assignment to a part of a variable does not make a preceding assignment
  to the whole variable dead, the other parts keep their values }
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

begin
  if f64(5)<>$1122334400000005 then
    halt(1);
  if f32(5)<>$11220005 then
    halt(2);
  if fout<>$1122334400000005 then
    halt(3);
  writeln('ok');
end.
