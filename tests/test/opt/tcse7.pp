{ %OPT=-O2 }
{ the CONSTS optimization (do_consttovar) may put a real constant into a
  register, but not where the address of the constant or of a part of it is
  taken, as it happens when inlining a routine with a constref parameter, see
  also tests/webtbs/tw41011.pp }
{$mode objfpc}
type
  trec = packed record
    lo,hi: longword;
  end;
  tarr = array[0..7] of byte;
  plongword = ^longword;

const
  c: double = 1.1;

var
  err: longint = 0;

procedure checkv(d: double; code: longint); noinline;
  begin
    if d<>c then
      err:=code;
  end;

procedure checkd(p: pointer; code: longint); noinline;
  begin
    if pdouble(p)^<>c then
      err:=code;
  end;

procedure checkl(p: pointer; code: longint); noinline;
  begin
    if plongword(p)^<>trec(c).hi then
      err:=code;
  end;

procedure checkb(p: pointer; code: longint); noinline;
  begin
    if pbyte(p)^<>tarr(c)[7] then
      err:=code;
  end;

procedure addrwhole(constref d: double; code: longint); inline;
  begin
    checkd(@d,code);
  end;

procedure addrunaligned(constref d: double; code: longint); inline;
  begin
    checkd(@unaligned(d),code);
  end;

procedure addrfield(constref d: double; code: longint); inline;
  begin
    checkl(@trec(d).hi,code);
  end;

procedure addrelement(constref d: double; code: longint); inline;
  begin
    checkb(@tarr(d)[7],code);
  end;

procedure withfield(constref d: double; code: longint); inline;
  begin
    with trec(d) do
      checkl(@hi,code);
  end;

{ the System V ABI has no callee-saved xmm registers, so the constant would
  never be put into a register in a routine containing calls }
procedure p;{$ifdef cpux86_64} ms_abi_default;{$endif}
  begin
    checkv(1.1,1);
    checkv(1.1,2);
    checkv(1.1,3);
    checkv(1.1,4);
    checkv(1.1,5);
    addrwhole(1.1,6);
    addrwhole(1.1,7);
    addrunaligned(1.1,8);
    addrunaligned(1.1,9);
    addrfield(1.1,10);
    addrfield(1.1,11);
    addrelement(1.1,12);
    addrelement(1.1,13);
    withfield(1.1,14);
    withfield(1.1,15);
  end;

begin
  p;
  if err<>0 then
    begin
      writeln('error ',err);
      halt(err);
    end;
  writeln('ok');
end.
