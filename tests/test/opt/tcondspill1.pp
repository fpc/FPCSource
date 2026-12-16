{ %opt=-O2 }
{ Shifts of a 128-bit value, held in two QWords, by every count from 0 to
  127, compared with shifts done one bit at a time.  The left and right
  variable-count shifts are noinline routines, so that the register
  allocator handles each separately. }
program tcondspill1;

{$mode objfpc}

var
  failed: longint = 0;

procedure shr128(hi, lo: qword; count: longint; out rhi, rlo: qword); noinline;
var
  back: longint;
  h, l: qword;
begin
  if count=0 then
    begin
      h:=hi;
      l:=lo;
    end
  else if count<64 then
    begin
      back:=64-count;
      l:=(hi shl back) or (lo shr count);
      h:=hi shr count;
    end
  else
    begin
      l:=hi shr (count-64);
      h:=0;
    end;
  rhi:=h;
  rlo:=l;
end;

procedure shl128(hi, lo: qword; count: longint; out rhi, rlo: qword); noinline;
var
  back: longint;
  h, l: qword;
begin
  if count=0 then
    begin
      h:=hi;
      l:=lo;
    end
  else if count<64 then
    begin
      back:=64-count;
      h:=(lo shr back) or (hi shl count);
      l:=lo shl count;
    end
  else
    begin
      h:=lo shl (count-64);
      l:=0;
    end;
  rhi:=h;
  rlo:=l;
end;

{ the references shift by one bit at a time, by constants }
procedure refshr128(hi, lo: qword; count: longint; out rhi, rlo: qword); noinline;
var
  i: longint;
begin
  for i:=1 to count do
    begin
      lo:=(lo shr 1) or ((hi and 1) shl 63);
      hi:=hi shr 1;
    end;
  rhi:=hi;
  rlo:=lo;
end;

procedure refshl128(hi, lo: qword; count: longint; out rhi, rlo: qword); noinline;
var
  i: longint;
begin
  for i:=1 to count do
    begin
      hi:=(hi shl 1) or (lo shr 63);
      lo:=lo shl 1;
    end;
  rhi:=hi;
  rlo:=lo;
end;

procedure check(const what: shortstring; count: longint; gothi, gotlo, hi, lo: qword);
begin
  if (gothi<>hi) or (gotlo<>lo) then
    begin
      writeln(what, ' ', count, ': got $', hexstr(gothi, 16), hexstr(gotlo, 16),
        ', expected $', hexstr(hi, 16), hexstr(lo, 16));
      inc(failed);
    end;
end;

const
  vhi = qword($F123456789ABCDEF);
  vlo = qword($FEDCBA9876543211);

var
  count: longint;
  gothi, gotlo, hi, lo: qword;
begin
  for count:=0 to 127 do
    begin
      shr128(vhi, vlo, count, gothi, gotlo);
      refshr128(vhi, vlo, count, hi, lo);
      check('shr', count, gothi, gotlo, hi, lo);
      shl128(vhi, vlo, count, gothi, gotlo);
      refshl128(vhi, vlo, count, hi, lo);
      check('shl', count, gothi, gotlo, hi, lo);
    end;
  if failed<>0 then
    begin
      writeln(failed, ' failed');
      halt(1);
    end;
  writeln('ok');
end.
