{ Round(Currency) rounds half-way values to even, issue #42191 }
program tw42191;

{$mode objfpc}{$h+}

uses
  Math;


// Halts with aCode when Round(aValue) is not aExpected
procedure Check(aCode: Integer; aValue: Currency; aExpected: Int64);

var
  lRes: Int64;

begin
  lRes:=Round(aValue);
  if lRes<>aExpected then
    begin
    writeln('Failed: Round(',aValue:0:4,') = ',lRes,', expected ',aExpected);
    halt(aCode);
    end;
end;


var
  lOldMode: TFPURoundingMode;

begin
  lOldMode:=SetRoundMode(rmNearest);
  Check(1,0.5,0);
  Check(2,1.5,2);
  Check(3,2.5,2);
  Check(4,3.5,4);
  Check(5,-0.5,0);
  Check(6,-1.5,-2);
  Check(7,-2.5,-2);
  Check(8,-3.5,-4);
  Check(9,2.4999,2);
  Check(10,2.5001,3);
  Check(11,-2.4999,-2);
  Check(12,-2.5001,-3);
  Check(13,-0.4999,0);
  Check(14,-0.5001,-1);
  Check(15,1000000000.5,1000000000);
  Check(16,-1000000001.5,-1000000002);
  SetRoundMode(lOldMode);
  writeln('ok');
end.
