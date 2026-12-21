{ TryStrToBCD refuses a text that is no number, also where blanks follow it, and
  raises nothing }
program tbcdtext;

{$mode objfpc}{$h+}

uses
  SysUtils, FmtBCD;

var
  Failures: LongInt = 0;
  Fmt: TFormatSettings;

procedure Fail(const aText, aGot, aWanted: string);
begin
  writeln('FAIL "',aText,'": ',aGot,', expected ',aWanted);
  Inc(Failures);
end;

procedure Check(const aText, aWanted: string);
var
  lBCD: tBCD;
  lOk: Boolean;
begin
  try
    lOk:=TryStrToBCD(aText,lBCD,Fmt);
  except
    on E: Exception do
      begin
        Fail(aText,E.ClassName,aWanted);
        exit;
      end;
  end;
  if not lOk then
    begin
      if aWanted<>'refused' then
        Fail(aText,'refused',aWanted);
    end
  else if BCDToStr(lBCD,Fmt)<>aWanted then
    Fail(aText,BCDToStr(lBCD,Fmt),aWanted);
end;

const
  cRefused='refused';
var
  lRaised: Boolean;
begin
  Fmt:=DefaultFormatSettings;
  Fmt.DecimalSeparator:='.';
  Fmt.ThousandSeparator:=',';
  Check('7','7');
  Check('-7.5','-7.5');
  Check(' 7 ','7');
  Check('1,234.5','1234.5');
  Check('1.5e3','1500');
  Check('1.5E-3','0.0015');
  Check('1e0','1');
  { what precedes a blank is part of the text }
  Check('q7 ',cRefused);
  Check('7 q ',cRefused);
  Check('7 7 ',cRefused);
  Check('7- ',cRefused);
  Check('1.2.3 ',cRefused);
  { an exponent has digits, and one sign in front of them }
  Check('1e',cRefused);
  Check('1e+',cRefused);
  Check('1e ',cRefused);
  Check('e',cRefused);
  Check('1e--5',cRefused);
  Check('1e+-5',cRefused);
  Check('1e0-5',cRefused);
  { more digits than a BCD holds: in front no value, behind them left out }
  Check('1e63','1'+StringOfChar('0',63));
  Check('1e64',cRefused);
  Check('1e99',cRefused);
  Check('1e999',cRefused);
  Check('0.1e99',cRefused);
  Check('0e70','0');
  Check('0.0e70','0');
  Check('1e-63','0.'+StringOfChar('0',62)+'1');
  Check('5e-64','0.'+StringOfChar('0',62)+'1');
  Check('4e-64','0');
  Check('1e-99','0');
  Check('0.'+StringOfChar('1',80),'0.'+StringOfChar('1',63));
  { a sign at the end of the longest text }
  Check(StringOfChar(' ',254)+'+','0');
  { separators are what the format settings say }
  Fmt.ThousandSeparator:=#0;
  Check('1,5',cRefused);
  Check('1,5 ',cRefused);
  Check('1 234',cRefused);
  Check('7'#0,cRefused);
  Fmt.ThousandSeparator:=' ';
  Check('1 234 ','1234');
  Check('1 234.5','1234.5');
  Check('7 q ',cRefused);
  Check('1e1 ','10');
  Check('1e1 2',cRefused);
  Fmt.ThousandSeparator:='.';
  Fmt.DecimalSeparator:=',';
  Check('1.234,5','1234,5');
  Check('1e1.0',cRefused);
  Fmt.DecimalSeparator:=#0;
  Check('7'#0'5',cRefused);
  Fmt.DecimalSeparator:=',';
  { StrToBCD raises what it raises for every text it refuses }
  lRaised:=false;
  try
    StrToBCD('7 q ',Fmt);
  except
    on eBCDOverflowException do
      lRaised:=true;
  end;
  if not lRaised then
    Fail('7 q ','accepted by StrToBCD',cRefused);
  if Failures<>0 then
    halt(1);
  writeln('ok');
end.
