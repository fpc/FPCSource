{$mode objfpc}

uses
  {$ifdef unix}cthreads,{$endif} math, classes, ufloat128;

type
  tmythread = class(tthread)
    constructor create; reintroduce;
    procedure execute; override;
  end;

  tmychildthread = class(tmythread)
    procedure execute; override;
  end;

var
  e: TFPUException;
  expectedfpumask: tfpuexceptionmask;
  error: longint;

{ the softfloat code (float128) of a thread must use the thread's exception
  mask: an underflow must not raise a runtime error if it is masked }
procedure checksoftfloat;
  var
    f: float128;
    i: longint;
  begin
    if exUnderflow in GetExceptionMask then
      begin
        f:=1e-300;
        for i:=1 to 20 do
          f:=f*f;
      end;
  end;

constructor tmythread.create;
  begin
    inherited create(true);
  end;

procedure tmythread.execute;
  var
    e: TFPUException;
  begin
    write('thread: ');
    for e in GetExceptionMask do
      write(e,', ');
    writeln;
    if GetExceptionMask<>expectedfpumask then
      begin
        writeln(hexstr(cardinal(GetExceptionMask),8));
        writeln(hexstr(cardinal(expectedfpumask),8));
	error:=1;
      end;
    checksoftfloat;
    with tmychildthread.create do
      begin
        start;
        waitfor;
        free;
        SetExceptionMask([ExDenormalized]);
        // in case custom masks are not supported, get the actual new mask
        expectedfpumask:=GetExceptionMask;
        write('after setting ExDenormalized mask: ');
        for e in expectedfpumask do
          write(e,', ');
        writeln;
      end;
  end;

procedure tmychildthread.execute;
  var
    e: TFPUException;
  begin
    write('child thread: ');
    for e in GetExceptionMask do
      write(e,', ');
    writeln;
    if GetExceptionMask<>expectedfpumask then
      error:=2;
    checksoftfloat;
  end;


begin
  error:=0;
  write('main: ');
  for e in GetExceptionMask do
    write(e,', ');
  writeln;
  expectedfpumask:=GetExceptionMask;
  checksoftfloat;
  with tmythread.create do
    begin
      start;
      waitfor;
      free;
    end;
  with tmythread.create do
    begin
      start;
      waitfor;
      free;
    end;
  if error<>0 then
    writeln('Test fails, error=',error);
  halt(error);
end.
