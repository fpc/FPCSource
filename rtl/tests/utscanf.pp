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
  sscanf('asdf 1'+DecimalSeparator+'2345 1234','%s %f %d',[@s,@e,@l]);
  if AssertEquals('Detected float',1.2345,e) then
    If AssertEquals('Detected integer',1234,l) then
      AssertEquals('Detected string','asdf',s)
end;

begin
  SysutilsTest('utsscanf',@utsscanf);
end.
