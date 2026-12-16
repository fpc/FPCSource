{ %target=linux }
{ %cpu=i386,x86_64 }
{ %opt=-OoNOFASTMATH }
{ A floating point fault is reported by the exception it raises, whatever masked flags earlier operations left set:
  an inexact or underflowing Extended operation leaves the precision or underflow flag set in the x87 status word,
  and a later division by zero, overflow or invalid operation, in a Double (SSE) or an Extended (x87), must still
  raise its own exception. }
program tfpeclass1;

{$mode objfpc}{$H+}
{$ifdef cpui386}
{$fputype sse2}
{$endif}

uses
  SysUtils, Math;

var
  gFailed: Integer = 0;
  gZero, gOne, gHuge: Double;
  gZeroX, gOneX, gHugeX: Extended;
  gTwo, gThree, gTiny: Extended;
  gX: Extended;

type
  TOp = (opDivZero, opOverflow, opInvalid, opDivZeroX, opOverflowX, opInvalidX);

function Run(aOp: TOp): string;
var
  lQ: Double;
  lQX: Extended;
begin
  try
    case aOp of
      opDivZero: lQ := gOne / gZero;
      opOverflow: lQ := gHuge * gHuge;
      opInvalid: lQ := gZero / gZero;
      opDivZeroX: lQX := gOneX / gZeroX;
      opOverflowX: lQX := gHugeX * gHugeX;
      opInvalidX: lQX := gZeroX / gZeroX;
    end;
    if aOp < opDivZeroX then
      Result := 'no exception, ' + FloatToStr(lQ)
    else
      Result := 'no exception, ' + FloatToStr(lQX);
  except
    on E: Exception do
      Result := E.ClassName;
  end;
end;

const
  cWant: array[TOp] of string = ('EZeroDivide', 'EOverflow', 'EInvalidOp', 'EZeroDivide', 'EOverflow', 'EInvalidOp');
  cName: array[TOp] of string = ('Double division by zero', 'Double overflow', 'Double invalid operation',
    'Extended division by zero', 'Extended overflow', 'Extended invalid operation');

procedure Check(const aTag: string; aOp: TOp);
var
  lGot: string;
begin
  lGot := Run(aOp);
  if lGot <> cWant[aOp] then
    begin
      WriteLn('FAILED: ', cName[aOp], ' ', aTag, ': ', cWant[aOp], ' expected, got ', lGot);
      Inc(gFailed);
    end;
end;

var
  lOp: TOp;
begin
  gZero := 0; gOne := 1; gHuge := 1e300;
  gZeroX := 0; gOneX := 1; gHugeX := 1e4000;
  gTwo := 2; gThree := 3; gTiny := 1e-4000;
  for lOp := Low(TOp) to High(TOp) do
    begin
      ClearExceptions(False);
      Check('fresh', lOp);
      gX := gTwo / gThree;            { inexact: the precision flag }
      Check('after an inexact Extended operation', lOp);
      ClearExceptions(False);
      gX := gTiny * gTiny;            { underflow: the underflow and precision flags }
      Check('after an underflowing Extended operation', lOp);
    end;
  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
