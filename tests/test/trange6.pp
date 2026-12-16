{ a range check takes every value of a subrange whose bounds are more than
  high(longint) apart (or high(int64) apart for a 64 bit subrange) }
{$mode objfpc}
{$r+}
{$q-}

uses
  sysutils;

type
  twideu32 = 1..high(cardinal);
  twides32 = -10..high(longint);
  twides64 = -10..high(int64);
  twideu64 = 1..high(qword);
  ttopu64 = high(qword)-5..high(qword);

const
  { what each helper reports }
  kept = 0;
  refused = 1;
  changed = 2;

function fromcardinal(c: cardinal): longint;
var
  w: twideu32;
begin
  try
    w:=c;
    result:=ord(w<>c)*changed;
  except
    on erangeerror do
      result:=refused;
  end;
end;

function fromint64(i: int64): longint;
var
  w: twideu32;
begin
  try
    w:=i;
    result:=ord(w<>i)*changed;
  except
    on erangeerror do
      result:=refused;
  end;
end;

function fromqword(q: qword): longint;
var
  w: twideu32;
begin
  try
    w:=q;
    result:=ord(w<>q)*changed;
  except
    on erangeerror do
      result:=refused;
  end;
end;

function fromlongint(l: longint): longint;
var
  w: twides32;
begin
  try
    w:=l;
    result:=ord(w<>l)*changed;
  except
    on erangeerror do
      result:=refused;
  end;
end;

function fromint64wide(i: int64): longint;
var
  w: twides64;
begin
  try
    w:=i;
    result:=ord(w<>i)*changed;
  except
    on erangeerror do
      result:=refused;
  end;
end;

function fromqwordwide(q: qword): longint;
var
  w: twideu64;
begin
  try
    w:=q;
    result:=ord(w<>q)*changed;
  except
    on erangeerror do
      result:=refused;
  end;
end;

function fromqwordtop(q: qword): longint;
var
  w: ttopu64;
begin
  try
    w:=q;
    result:=ord(w<>q)*changed;
  except
    on erangeerror do
      result:=refused;
  end;
end;

begin
  if fromcardinal(3000000000)<>kept then
    halt(1);
  if fromcardinal(high(cardinal))<>kept then
    halt(2);
  if fromcardinal(0)<>refused then
    halt(3);
  if fromint64(3000000000)<>kept then
    halt(4);
  if fromint64(4294967296)<>refused then
    halt(5);
  if fromqword(3000000000)<>kept then
    halt(6);
  if fromqword(0)<>refused then
    halt(7);
  if fromqword(4294967296)<>refused then
    halt(8);
  if fromlongint(high(longint))<>kept then
    halt(9);
  if fromlongint(-11)<>refused then
    halt(10);
  if fromlongint(-10)<>kept then
    halt(11);
  if fromlongint(low(longint))<>refused then
    halt(12);
  if fromint64wide(high(int64))<>kept then
    halt(13);
  if fromint64wide(-10)<>kept then
    halt(14);
  if fromqwordwide(high(qword))<>kept then
    halt(15);
  if fromqwordtop(high(qword)-5)<>kept then
    halt(16);
  if fromqwordtop(high(qword)-1)<>kept then
    halt(17);
  if fromqwordtop(high(qword))<>kept then
    halt(18);
  { values outside a 64 bit subrange only on 64 bit CPUs and high-level
    targets: the 64 bit range check that 32 bit CPUs use (cg64f32) does not
    compare a 64 bit value with the bounds of a 64 bit subrange }
{$if defined(cpu64) or defined(cpuwasm32) or defined(cpujvm) or defined(cpullvm)}
  if fromint64wide(-11)<>refused then
    halt(19);
  if fromint64wide(low(int64))<>refused then
    halt(20);
  if fromqwordwide(0)<>refused then
    halt(21);
  if fromqwordtop(high(qword)-6)<>refused then
    halt(22);
  if fromqwordtop(0)<>refused then
    halt(23);
{$endif}
  writeln('ok');
end.
