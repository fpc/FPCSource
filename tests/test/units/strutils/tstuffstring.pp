{ Tests StuffString with a start position of 0 and other positions }
program tstuffstring;

{$mode objfpc}{$H+}

uses
  SysUtils, StrUtils;

var
  gFailed: Boolean = False;


// The same from two Copy calls; position 0 holds no character
function Expected(const aText: string; aStart, aLength: Cardinal; const aSubText: string): string;

begin
  Result:=Copy(aText,1,Int64(aStart)-1)+aSubText+Copy(aText,Int64(aStart)+aLength,MaxInt);
end;


// Reports a failure when StuffString gives another string than Expected
procedure Check(const aText: string; aStart, aLength: Cardinal; const aSubText: string);

var
  lResult, lExpected: string;

begin
  lExpected:=Expected(aText,aStart,aLength,aSubText);
  lResult:=StuffString(aText,aStart,aLength,aSubText);
  if (Length(lResult)<>Length(lExpected)) or (lResult<>lExpected) then
    begin
    Writeln('failed: StuffString(''',aText,''',',aStart,',',aLength,',''',aSubText,'''): expected ''',
      lExpected,''', length of the result ',Length(lResult));
    gFailed:=True;
    end;
end;


const
  cTexts: array[0..3] of string = ('', 'a', 'abc', 'abcdef');
  cSubTexts: array[0..2] of string = ('', '#', '##');

var
  lText, lSub: string;
  lStart, lLength: Cardinal;

begin
  // start in the string and behind it
  for lText in cTexts do
    for lSub in cSubTexts do
      for lStart:=1 to 8 do
        for lLength:=0 to 8 do
          Check(lText,lStart,lLength,lSub);
  // start 0
  for lText in cTexts do
    for lSub in cSubTexts do
      for lLength:=0 to 8 do
        Check(lText,0,lLength,lSub);
  if gFailed then
    Halt(1);
  Writeln('ok');
end.
