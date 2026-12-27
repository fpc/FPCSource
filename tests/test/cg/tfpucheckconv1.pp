{ %opt=-CE -O2 }
{ the x87 reports an exception at its next operation, WebAssembly raises none }
{ %skipcpu=i386,i8086,wasm32 }

{ With -CE, the exception of a conversion between real types, or of Trunc, is
  raised at the conversion and not at a later operation. And a routine whose
  only call is the one that such a check makes returns to its caller. }

{$mode objfpc}

uses
  sysutils;

{ only the checks in the code raise the exceptions, also if the CPU could trap }
procedure notraps; {$ifdef cpuaarch64}assembler; nostackframe;
  asm
    mrs x0,fpcr
    mov x1,#0x9f00
    bic x0,x0,x1
    msr fpcr,x0
  end;
{$else}
  begin
  end;
{$endif}

var
  big: double;
  s: single;
  i: int64;
  reached: longint;

procedure overflow;
  begin
    try
      s:=big;
      inc(reached);
    except
      on EOverflow do
        ;
    end;
  end;

procedure invalid;
  begin
    try
      i:=trunc(-big);
      inc(reached);
    except
      on EInvalidOp do
        ;
    end;
  end;

{ the result is inexact, so the check calls its helper, which returns because that
  exception is masked }
procedure narrow(const x: double; var r: single);
  begin
    r:=x;
  end;

{$ifdef cpuaarch64}
procedure multiplyadd(const x: double; var r: double);
  begin
    r:=fmadouble(x,x,x);
  end;

var
  d: double;
{$endif}

begin
  notraps;
  big:=1e300;
  overflow;
  invalid;
  if reached<>0 then
    halt(1);
  narrow(0.1,s);
  if abs(s-0.1)>1e-6 then
    halt(2);
{$ifdef cpuaarch64}
  multiplyadd(0.1,d);
  if abs(d-0.11)>1e-12 then
    halt(3);
{$endif}
  writeln('ok');
end.
