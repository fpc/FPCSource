unit utscanf;

{$mode objfpc}
{$h+}
interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  utrtl, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  utrtl, punit;
{$ENDIF FPC_DOTTEDUNITS}

Function utsscanf : TTestString;

var
  e : extended;
  s : string;
  l : longint;
begin
  Result:='';
  AssertEquals('Number of values',3,sscanf('asdf 1'+DecimalSeparator+'2345 1234','%s %f %d',[@s,@e,@l]));
  if AssertEquals('Detected float',1.2345,e) then
    If AssertEquals('Detected integer',1234,l) then
      AssertEquals('Detected string','asdf',s)
end;


procedure TestScanUnsigned;

var
  lValue : LongWord;

begin
  lValue:=0;
  AssertTrue('tw32496: %u converts one value',SScanf('4000000000','%u',[@lValue])=1);
  AssertTrue('tw32496: %u reads a value above High(LongInt)',lValue=4000000000);
  lValue:=7;
  AssertTrue('tw32496: %u does not accept a negative number',SScanf('-5','%u',[@lValue])=0);
  AssertTrue('tw32496: %u leaves the target untouched on failure',lValue=7);
end;


procedure TestScanPercent;

var
  lFirst,lSecond : LongInt;

begin
  lFirst:=0;
  lSecond:=0;
  AssertTrue('tw32496: %% is accepted after a specifier',SScanf('50%','%d%%',[@lFirst])=1);
  AssertEquals('tw32496: Value before %%',50,lFirst);
  AssertTrue('tw32496: %% matches a literal percent sign',SScanf('50% 7','%d%% %d',[@lFirst,@lSecond])=2);
  AssertEquals('tw32496: Value after %%',7,lSecond);
  AssertTrue('tw32496: %% does not match another character',SScanf('50x 7','%d%% %d',[@lFirst,@lSecond])=1);
end;


procedure ScanTrailingPercent;

var
  lFirst,lSecond : LongInt;

begin
  SScanf('5','%d%',[@lFirst,@lSecond]);
end;


procedure TestScanLiterals;

var
  lFirst,lSecond : LongInt;

begin
  lFirst:=0;
  lSecond:=0;
  AssertTrue('tw32496: %d stops at a decimal separator',SScanf('123.456 789','%d %d',[@lFirst,@lSecond])=1);
  AssertEquals('tw32496: %d reads the integer part',123,lFirst);
  AssertEquals('tw32496: Second %d is not assigned',0,lSecond);
  AssertTrue('tw32496: Literals around specifiers match',SScanf('(123, 456)','(%d, %d)',[@lFirst,@lSecond])=2);
  AssertEquals('tw32496: First value between literals',123,lFirst);
  AssertEquals('tw32496: Second value between literals',456,lSecond);
  AssertTrue('tw32496: Result counts converted fields only',SScanf('(123, 456','(%d, %d)',[@lFirst,@lSecond])=2);
  AssertTrue('tw32496: Literal mismatch stops the scan',SScanf('x=5','y=%d',[@lFirst])=0);
  AssertTrue('tw32496: Literal is matched at the current position',SScanf('abc x=5','x=%d',[@lFirst])=0);
  AssertTrue('tw32496: Literal mismatch between specifiers stops the scan',SScanf('1;2','%d,%d',[@lFirst,@lSecond])=1);
  AssertTrue('tw32496: Format space matches several spaces',SScanf('1   2','%d %d',[@lFirst,@lSecond])=2);
  AssertTrue('tw32496: Format space matches no space',SScanf('1,2',' %d , %d',[@lFirst,@lSecond])=2);
  AssertEquals('tw32496: First value with optional spaces',1,lFirst);
  AssertEquals('tw32496: Second value with optional spaces',2,lSecond);
  AssertTrue('tw32496: A sign without digits is not a number',SScanf('-','%d',[@lFirst])=0);
  AssertException('tw32496: Trailing % in the format',EFormatError,@ScanTrailingPercent);
  AssertEquals('tw41110: Size of the result',SizeOf(SizeInt),SizeOf(SScanf('','',[])));
end;


procedure TestScanChar;

var
  lValue : LongInt;
  lChar : Char;

begin
  lChar:=#0;
  AssertTrue('tw32496: %c reads the last character',SScanf('1x','%d%c',[@lValue,@lChar])=2);
  AssertTrue('tw32496: Value of %c',lChar='x');
end;


begin
  SysutilsTest('utsscanf',@utsscanf);
  SysutilsTest('SScanfUnsigned',@TestScanUnsigned);
  SysutilsTest('SScanfPercent',@TestScanPercent);
  SysutilsTest('SScanfLiterals',@TestScanLiterals);
  SysutilsTest('SScanfChar',@TestScanChar);
end.
