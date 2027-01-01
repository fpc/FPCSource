{ %opt=-O3 }

{ The fields of a local record are kept in temps while a loop runs, and are
  written back behind it. They are needed, too, if the loop is left by an
  exception, by goto, by exit or by break, or if goto jumps into it. }

{$mode objfpc}{$goto on}{$modeswitch nonlocalgoto}{$modeswitch advancedrecords}

type
  tpair = record
    a,b: longint;
  end;

  tmanaged = record
    a,b: longint;
    class operator initialize(var r: tmanaged);
    class operator finalize(var r: tmanaged);
  end;

var
  seen: longint;

class operator tmanaged.initialize(var r: tmanaged);
begin
  r.a:=0;
  r.b:=100;
end;

class operator tmanaged.finalize(var r: tmanaged);
begin
  seen:=r.a*1000+r.b;
end;

function byexception(n: longint): longint;
var
  r: tpair;
begin
  r.a:=0;
  r.b:=100;
  try
    while r.b>0 do
      begin
        inc(r.a);
        dec(r.b);
        if r.a=n then
          raise tobject.create;
      end;
  except
  end;
  result:=r.a*1000+r.b;
end;

procedure byexit(n: longint);
var
  r: tpair;
begin
  r.a:=0;
  r.b:=100;
  try
    while r.b>0 do
      begin
        inc(r.a);
        dec(r.b);
        if r.a=n then
          exit;
      end;
  finally
    seen:=r.a*1000+r.b;
  end;
end;

procedure raiseif(b: boolean);
begin
  if b then
    raise tobject.create;
end;

procedure managedbyexit(n: longint);
var
  r: tmanaged;
begin
  while r.b>0 do
    begin
      inc(r.a);
      dec(r.b);
      if r.a=n then
        exit;
    end;
end;

procedure managedbyexception(n: longint);
var
  r: tmanaged;
begin
  while r.b>0 do
    begin
      inc(r.a);
      dec(r.b);
      raiseif(r.a=n);
    end;
end;

function bygoto(n: longint): longint;
label
  done;
var
  r: tpair;
begin
  r.a:=0;
  r.b:=100;
  while r.b>0 do
    begin
      inc(r.a);
      dec(r.b);
      if r.a=n then
        goto done;
    end;
done:
  result:=r.a*1000+r.b;
end;

function bynonlocalgoto(n: longint): longint;
label
  done;
var
  r: tpair;

  procedure leave(a: longint);
  begin
    if a=n then
      goto done;
  end;

begin
  r.a:=0;
  r.b:=100;
  repeat
    inc(r.a);
    dec(r.b);
    leave(r.a);
  until r.b=0;
done:
  result:=r.a*1000+r.b;
end;

function bybreak(n: longint): longint;
var
  r,s: tpair;
begin
  r.a:=0;
  r.b:=100;
  s.a:=0;
  s.b:=0;
  while r.b>0 do
    begin
      inc(r.a);
      dec(r.b);
      repeat
        inc(s.a);
        if s.a=r.a*2 then
          break;
        inc(s.b);
      until s.b=1000;
      if r.a=n then
        break;
    end;
  result:=(r.a*1000+r.b)*10000+s.a*100+s.b;
end;

function intoloop(n: longint): longint;
label
  inside;
var
  r: tpair;
begin
  r.a:=5;
  r.b:=7;
  if n>0 then
    goto inside;
  r.a:=1;
  while r.b>0 do
    begin
      inc(r.a);
inside:
      dec(r.b);
    end;
  result:=r.a*1000+r.b;
end;

begin
  if byexception(10)<>10090 then
    halt(1);
  byexit(10);
  if seen<>10090 then
    halt(2);
  if bygoto(10)<>10090 then
    halt(3);
  if bynonlocalgoto(10)<>10090 then
    halt(4);
  if intoloop(1)<>11000 then
    halt(5);
  if bybreak(10)<>100902010 then
    halt(6);
  seen:=0;
  managedbyexit(10);
  if seen<>10090 then
    halt(7);
  seen:=0;
  try
    managedbyexception(10);
  except
  end;
  if seen<>10090 then
    halt(8);
end.
