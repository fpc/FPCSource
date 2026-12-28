{ %TARGET=win32,win64,wince,linux,android }
{ %OPT=-CE -OoNOCONSTPROP }
program tsafecall4;

{$mode objfpc}{$H+}
{ the caller removes the frame pointer parameter of nested routines }
{$modeswitch nestedprocvars}

uses
  Classes, SysUtils;

procedure SafecallProcedure(AParam1,AParam2: integer); safecall;
var i,j: double;
begin
  if (AParam1<>$123456) or (AParam2<>$654321) then
    halt(1);
  i := 1;
  j := 0;
  // division by zero, but no exception should be raised. Instead the function
  // result has to be <> 0
  i := i/j;
end;

function SafecallFunction(AParam1,AParam2: integer): string; safecall;
begin
  if (AParam1<>$123456) or (AParam2<>$654321) then
    halt(2);
  raise exception.create('Ignore and return non-zero');
end;

{ the frame pointer parameter is removed after the call: the result has to be kept }
procedure CallNested;
var
  b: integer;

  procedure Nested(AParam: integer); safecall;
  begin
    if AParam=b then
      raise exception.create('Ignore and return non-zero');
  end;

begin
  b := 5;
  Nested(5);
end;

var
  s : string;
  pass : boolean;

begin
  pass := false;
  try
    CallNested;
  except
    on E: ESafecallException do
      pass := true;
  end;
  if not pass then
    halt(13);

  pass := false;
  try
    SafecallProcedure($123456,$654321);
  except
    on E: ESafecallException do
      pass := true;
  end;
  if not pass then
    halt(11);

  pass := false;
  try
    s := SafecallFunction($123456,$654321);
  except
    on E: ESafecallException do
      pass := true;
  end;
  if not pass then
    halt(12);
end.

