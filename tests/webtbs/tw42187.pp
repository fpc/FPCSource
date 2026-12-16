program tw42187;

{$mode objfpc}

uses
  softfpu;

const
  Base = 4503599627370496.0; { 2^52 }
  Expected = 4503599627370498.0; { 2^52 + 2 }

function AddValues(aX, aY: Double): Double; noinline;

begin
  Result := aX + aY;
end;


function SoftAdd(aX, aY: Double): Double;

var
  lX, lY, lR: float64;

begin
  Move(aX, lX, SizeOf(lX));
  Move(aY, lY, SizeOf(lY));
  lR := float64_add(lX, lY);
  Move(lR, Result, SizeOf(Result));
end;


var
  lSum: Double;

begin
  lSum := SoftAdd(Base, 2.5);
  if lSum <> Expected then
    begin
    Writeln('FAIL: float64_add(2^52, 2.5) expected 4503599627370498, got ', lSum:0:0);
    Halt(1);
    end;

  lSum := AddValues(Base, 2.5);
  if lSum <> Expected then
    begin
    Writeln('FAIL: 2^52 + 2.5 expected 4503599627370498, got ', lSum:0:0);
    Halt(2);
    end;

  Writeln('PASS: 2^52 + 2.5 rounds to 2^52 + 2');
end.
