{ %opt=-O2 }

{ A range or overflow check must not be lost because the same value was
  calculated before without the check. }

{$mode objfpc}

uses
  sysutils;

type
  tfunc = function(q: int64): longint;

var
  a: array[0..3] of longint;

{$r-}{$q-}
function Sum(x,y: int64): int64; inline;
begin
  result:=x+y;
end;

{$r+}{$q+}
function Triple(v: longint): longint; inline;
begin
  result:=v*3;
end;

function Convert(q: int64): longint;
begin
  a[longint(q) and 3]:=q;
  result:=a[3];
end;

function InExpression(q: int64): longint;
begin
  result:=longint(q)*3-Triple(q)+7;
end;

function Add(q: int64): longint;
begin
  result:=longint(Sum(q,high(int64)-100) xor (q+(high(int64)-100)))+7;
end;

procedure Check(f: tfunc; e: exceptclass; n: longint);
var
  raised: boolean;
begin
  if f(7)<>7 then
    halt(n);
  raised:=false;
  try
    f(int64(1) shl 40);
  except
    on x: exception do
      raised:=x is e;
  end;
  if not raised then
    begin
      writeln('no error in row ',n);
      halt(n+1);
    end;
end;

begin
  Check(@Convert,erangeerror,1);
  Check(@InExpression,erangeerror,3);
  Check(@Add,eintoverflow,5);
  writeln('ok');
end.
