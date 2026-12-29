{ %TARGET=linux }
{ %OPT=-gw -Xg }
{ %NORUN }
library tw33065a;

{$mode objfpc}

var
  gValue: Integer;


procedure LibProc;

begin
  Inc(gValue);
end;


function LibProcAddress: CodePointer;

begin
  Result:=@LibProc;
end;

exports
  LibProcAddress;

begin
end.
