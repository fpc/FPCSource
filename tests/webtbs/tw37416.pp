{ Readln into a UnicodeString or WideString converts from the code page of the file, not through the system code page }

program tw37416;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cwstring,{$endif}
  SysUtils;

const
  cFileName = 'tw37416.txt';
  cExpected: UnicodeString = #$03A3#$00E9;

var
  gFailures: Integer;


// Reports a failed check
procedure Check(aOK: Boolean; const aMessage: string);

begin
  if not aOK then
    begin
    Writeln('FAIL ', aMessage);
    Inc(gFailures);
    end;
end;


// Hexadecimal code units of aText, for messages
function Units(const aText: UnicodeString): string;

var
  lIndex: Integer;
begin
  Result:='';
  for lIndex:=1 to Length(aText) do
    Result:=Result+HexStr(Ord(aText[lIndex]), 4)+' ';
end;


// Writes the UTF-8 form of cExpected and a line ending to cFileName
procedure WriteUTF8File;

const
  cBytes: array[0..5] of Byte = ($CE, $A3, $C3, $A9, 13, 10);
var
  lFile: File;
begin
  Assign(lFile, cFileName);
  Rewrite(lFile, 1);
  BlockWrite(lFile, cBytes[0], Length(cBytes));
  Close(lFile);
end;


procedure TestUnicodeString;

var
  lFile: Text;
  lLine: UnicodeString;
begin
  Assign(lFile, cFileName);
  SetTextCodePage(lFile, CP_UTF8);
  Reset(lFile);
  Readln(lFile, lLine);
  Close(lFile);
  Check(lLine=cExpected, 'Readln into a UnicodeString gives '+Units(lLine)+', expected '+Units(cExpected));
end;


procedure TestWideString;

var
  lFile: Text;
  lLine: WideString;
begin
  Assign(lFile, cFileName);
  SetTextCodePage(lFile, CP_UTF8);
  Reset(lFile);
  Readln(lFile, lLine);
  Close(lFile);
  Check(UnicodeString(lLine)=cExpected, 'Readln into a WideString gives '+Units(UnicodeString(lLine))+', expected '+Units(cExpected));
end;


var
  lFile: File;
begin
  WriteUTF8File;
  DefaultSystemCodePage:=1252;
  TestUnicodeString;
  TestWideString;
  Assign(lFile, cFileName);
  Erase(lFile);
  if gFailures>0 then
    begin
    Writeln(gFailures, ' check(s) failed');
    Halt(1);
    end;
  Writeln('ok');
end.
