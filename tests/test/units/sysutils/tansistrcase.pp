{ %skipcpu=jvm }
{ %skiptarget=wince }
{ AnsiStrLower and AnsiStrUpper with the widestring manager of the platform }
program tansistrcase;

{$mode objfpc}{$h+}

uses
{$ifdef unix}
  cwstring,
{$endif}
  SysUtils;

var
  Failures: Integer = 0;


procedure Check(const aName: string; aOk: boolean);

begin
  if aOk then
    exit;
  writeln('wrong: ',aName);
  Inc(Failures);
end;


procedure TestCase;

var
  lText: array[0..31] of AnsiChar;
  lResult: PAnsiChar;

begin
  lText:='Hello World';
  lResult:=AnsiStrLower(lText);
  Check('AnsiStrLower, result',lResult=PAnsiChar(@lText));
  Check('AnsiStrLower, text',StrComp(lText,'hello world')=0);
  lResult:=AnsiStrUpper(lText);
  Check('AnsiStrUpper, result',lResult=PAnsiChar(@lText));
  Check('AnsiStrUpper, text',StrComp(lText,'HELLO WORLD')=0);
  lText:='';
  AnsiStrLower(lText);
  Check('AnsiStrLower, empty text',lText[0]=#0);
{$ifdef android}
  Check('AnsiStrLower, nil',AnsiStrLower(nil)=nil);
  Check('AnsiStrUpper, nil',AnsiStrUpper(nil)=nil);
{$endif android}
end;


begin
  TestCase;
  if Failures<>0 then
    halt(1);
  writeln('ok');
end.
