{ An exception that no handler catches, raised inside an except block: the
  finally block inside the except block runs while the exception the block
  handles is alive, and the exception reported is the unhandled one. }
program texchandlerlife2;

{$mode objfpc}{$H+}

uses
  SysUtils;

type
  TTracked = class(Exception)
    Id: longint;
    constructor Create(aId: longint);
    destructor Destroy; override;
  end;

var
  Destroyed: array[1..2] of longint;
  Failures: longint = 0;
  FinallyRan: boolean = false;

constructor TTracked.Create(aId: longint);
begin
  inherited Create('tracked ' + IntToStr(aId));
  Id := aId;
end;

destructor TTracked.Destroy;
begin
  inc(Destroyed[Id]);
  inherited Destroy;
end;

procedure Check(aCond: boolean; const aWhat: string);
begin
  if not aCond then
  begin
    writeln('FAIL: ', aWhat);
    inc(Failures);
  end;
end;

procedure Report(aObj: TObject; aAddr: CodePointer; aFrameCount: longint; aFrames: PCodePointer);
begin
  Check(FinallyRan, 'the finally block did not run');
  Check(Destroyed[2] = 0, 'the unhandled exception is destroyed before it is reported');
  Check(Destroyed[1] = 1, 'the handled exception is not destroyed when the unhandled one leaves its block');
  Check((Destroyed[2] = 0) and (aObj is TTracked) and (TTracked(aObj).Id = 2),
    'the exception reported is not the unhandled one');
  if Failures = 0 then
    writeln('ok');
  halt(Failures);
end;

begin
  ExceptProc := @Report;
  try
    raise TTracked.Create(1);
  except
    on E: TTracked do
      try
        raise TTracked.Create(2);
      finally
        FinallyRan := true;
        Check(Destroyed[1] = 0, 'the handled exception is destroyed before the finally block');
      end;
  end;
  writeln('FAIL: the unhandled exception was caught');
  halt(100);
end.
