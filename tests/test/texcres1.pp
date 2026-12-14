{ %TARGET=linux,win32,win64,darwin }
{ ReserveExceptionEntries: its result, and the frames of a raise before and after a reserve exists. }
program texcres1;

{$mode objfpc}

uses
  SysUtils;

type
  EResTest = class(Exception);


// Raises EResTest aDepth calls deeper and returns the number of frames its handler sees.
function FramesAt(aDepth: Integer): Longint;

  procedure Dive(aLeft: Integer);

  begin
    if aLeft>0 then
      Dive(aLeft-1)
    else
      raise EResTest.Create('deep');
  end;

begin
  Result:=-1;
  try
    Dive(aDepth);
  except
    on EResTest do
      Result:=ExceptFrameCount;
  end;
end;


var
  lBefore16, lBefore40, lAfter16, lAfter40: Longint;

begin
  RaiseMaxFrameCount:=16;
  lBefore16:=FramesAt(30);
  RaiseMaxFrameCount:=40;
  lBefore40:=FramesAt(30);
  Writeln('frames without a reserve: ',lBefore16,' and ',lBefore40);
  if (lBefore16=16) and (lBefore40<=16) then
    begin
      Writeln('a raise 30 calls deep records no more than 16 frames with RaiseMaxFrameCount 40');
      Halt(1);
    end;
  if ReserveExceptionEntries(0)<>0 then
    begin
      Writeln('ReserveExceptionEntries(0) does not return 0');
      Halt(2);
    end;
  if ReserveExceptionEntries(3)<>3 then
    begin
      Writeln('ReserveExceptionEntries(3) does not return 3');
      Halt(3);
    end;
  if ReserveExceptionEntries(5)<>3 then
    begin
      Writeln('a second ReserveExceptionEntries does not return the earlier count');
      Halt(4);
    end;
  RaiseMaxFrameCount:=16;
  lAfter16:=FramesAt(30);
  RaiseMaxFrameCount:=40;
  lAfter40:=FramesAt(30);
  Writeln('frames with a reserve: ',lAfter16,' and ',lAfter40);
  if (lAfter16<>lBefore16) or (lAfter40<>lBefore40) then
    begin
      Writeln('a reserve changes the number of frames a raise records');
      Halt(5);
    end;
  Writeln('ok');
end.
