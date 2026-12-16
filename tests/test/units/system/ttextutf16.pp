{ Text files with code page CP_UTF16 and CP_UTF16BE are read and written as UTF-16 }

program ttextutf16;

{$mode objfpc}{$H+}

type
  TByteArray = array of Byte;

const
  cLine: UnicodeString = 'A'#$03A3#$00E9#$D83D#$DE00'z';
  cFileName = 'ttextutf16.txt';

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


// UTF-16 bytes of aText in the requested byte order
function Bytes(const aText: UnicodeString; aBigEndian: Boolean): TByteArray;

var
  lIndex: Integer;
  lUnit: Word;
begin
  Result:=nil;
  SetLength(Result, Length(aText)*2);
  for lIndex:=1 to Length(aText) do
    begin
    lUnit:=Ord(aText[lIndex]);
    if aBigEndian then
      begin
      Result[lIndex*2-2]:=lUnit shr 8;
      Result[lIndex*2-1]:=lUnit and $FF;
      end
    else
      begin
      Result[lIndex*2-2]:=lUnit and $FF;
      Result[lIndex*2-1]:=lUnit shr 8;
      end;
    end;
end;


// Writes aBytes to file aName
procedure WriteRaw(const aName: string; const aBytes: TByteArray);

var
  lFile: File;
begin
  Assign(lFile, aName);
  Rewrite(lFile, 1);
  if Length(aBytes)>0 then
    BlockWrite(lFile, aBytes[0], Length(aBytes));
  Close(lFile);
end;


// Contents of file aName
function ReadRaw(const aName: string): TByteArray;

var
  lFile: File;
begin
  Result:=nil;
  Assign(lFile, aName);
  Reset(lFile, 1);
  SetLength(Result, FileSize(lFile));
  if Length(Result)>0 then
    BlockRead(lFile, Result[0], Length(Result));
  Close(lFile);
end;


// True when aLeft and aRight hold the same bytes
function SameBytes(const aLeft, aRight: TByteArray): Boolean;

var
  lIndex: Integer;
begin
  Result:=Length(aLeft)=Length(aRight);
  if Result then
    for lIndex:=0 to High(aLeft) do
      if aLeft[lIndex]<>aRight[lIndex] then
        Exit(False);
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


// Opens cFileName with code page aCodePage for reading
procedure OpenRead(var aFile: Text; aCodePage: TSystemCodePage);

begin
  Assign(aFile, cFileName);
  SetTextCodePage(aFile, aCodePage);
  Reset(aFile);
end;


// Name of a code page, for messages
function CPName(aBigEndian: Boolean): string;

begin
  if aBigEndian then
    Result:='CP_UTF16BE'
  else
    Result:='CP_UTF16';
end;


// Code page for the requested byte order
function CP(aBigEndian: Boolean): TSystemCodePage;

begin
  if aBigEndian then
    Result:=CP_UTF16BE
  else
    Result:=CP_UTF16;
end;


procedure TestWrite(aBigEndian: Boolean);

var
  lFile: Text;
begin
  Assign(lFile, cFileName);
  SetTextCodePage(lFile, CP(aBigEndian));
  Rewrite(lFile);
  Check(GetTextCodePage(lFile)=CP(aBigEndian), CPName(aBigEndian)+': GetTextCodePage returns the UTF-16 code page');
  Writeln(lFile, cLine);
  Writeln(lFile, 42);
  Write(lFile, 'x');
  Close(lFile);
  Check(SameBytes(ReadRaw(cFileName), Bytes(cLine+LineEnding+'42'+LineEnding+'x', aBigEndian)),
    CPName(aBigEndian)+': Writeln of a UnicodeString, an integer and a char gives UTF-16 with UTF-16 line endings');
end;


procedure TestRead(aBigEndian: Boolean);

var
  lFile: Text;
  lLine: UnicodeString;
  lNumber: Integer;
  lChar: AnsiChar;
begin
  WriteRaw(cFileName, Bytes(cLine+LineEnding+'42'+LineEnding+'x', aBigEndian));
  OpenRead(lFile, CP(aBigEndian));
  Readln(lFile, lLine);
  Check(lLine=cLine, CPName(aBigEndian)+': Readln of a UnicodeString gives '+Units(lLine)+', expected '+Units(cLine));
  Readln(lFile, lNumber);
  Check(lNumber=42, CPName(aBigEndian)+': Readln of an integer gives 42');
  Read(lFile, lChar);
  Check(lChar='x', CPName(aBigEndian)+': Read of a char gives x');
  Check(Eof(lFile), CPName(aBigEndian)+': Eof after the last character');
  Close(lFile);
end;


procedure TestByteOrderMark;

var
  lFile: Text;
  lLine: UnicodeString;
begin
  WriteRaw(cFileName, Bytes(#$FEFF+cLine+LineEnding, False));
  OpenRead(lFile, CP_UTF16);
  Readln(lFile, lLine);
  Close(lFile);
  Check(lLine=#$FEFF+cLine, 'a byte order mark is read as U+FEFF, gives '+Units(lLine));
end;


procedure TestCodePageAfterReset;

var
  lFile: Text;
  lLine: UnicodeString;
begin
  WriteRaw(cFileName, Bytes(cLine+LineEnding, False));
  Assign(lFile, cFileName);
  Reset(lFile);
  SetTextCodePage(lFile, CP_UTF16);
  Readln(lFile, lLine);
  Close(lFile);
  Check(lLine=cLine, 'SetTextCodePage after Reset: Readln gives '+Units(lLine));
end;


procedure TestInvalid;

const
  cRaw: array[0..10] of Byte = ($41, $00, $00, $DC, $42, $00, $3D, $D8, $43, $00, $44);
var
  lFile: Text;
  lLine: UnicodeString;
  lRaw: TByteArray;
begin
  lRaw:=nil;
  SetLength(lRaw, Length(cRaw));
  Move(cRaw[0], lRaw[0], Length(cRaw));
  WriteRaw(cFileName, lRaw);
  OpenRead(lFile, CP_UTF16);
  Readln(lFile, lLine);
  Close(lFile);
  Check(lLine='A'#$FFFD'B'#$FFFD'C'#$FFFD,
    'lone surrogates and an odd last byte are read as U+FFFD, gives '+Units(lLine));
end;


procedure TestManyLines(aBigEndian: Boolean; aBufferSize: Integer);

var
  lFile: Text;
  lBuffer: array of Byte;
  lAll, lLine, lRead: UnicodeString;
  lIndex, lCount: Integer;
  lNumber: string;
  lOK: Boolean;

  // Line aIndex of the test text
  function MakeLine(aIndex: Integer): UnicodeString;

  var
    lRepeat: Integer;
  begin
    Str(aIndex, lNumber);
    Result:=UnicodeString(lNumber);
    for lRepeat:=0 to aIndex mod 7 do
      Result:=Result+cLine;
  end;

begin
  lBuffer:=nil;
  SetLength(lBuffer, aBufferSize);
  lCount:=2000;
  lAll:='';
  Assign(lFile, cFileName);
  SetTextCodePage(lFile, CP(aBigEndian));
  SetTextBuf(lFile, lBuffer[0], aBufferSize);
  Rewrite(lFile);
  for lIndex:=1 to lCount do
    begin
    lLine:=MakeLine(lIndex);
    Writeln(lFile, lLine);
    lAll:=lAll+lLine+LineEnding;
    end;
  Close(lFile);
  Check(SameBytes(ReadRaw(cFileName), Bytes(lAll, aBigEndian)),
    CPName(aBigEndian)+', buffer '+HexStr(aBufferSize, 4)+': many lines are written as UTF-16');
  Assign(lFile, cFileName);
  SetTextCodePage(lFile, CP(aBigEndian));
  SetTextBuf(lFile, lBuffer[0], aBufferSize);
  Reset(lFile);
  lOK:=True;
  lIndex:=0;
  while lOK and not Eof(lFile) do
    begin
    Inc(lIndex);
    Readln(lFile, lRead);
    lOK:=lRead=MakeLine(lIndex);
    end;
  Close(lFile);
  Check(lOK and (lIndex=lCount), CPName(aBigEndian)+', buffer '+HexStr(aBufferSize, 4)+': many lines read back unchanged');
end;


procedure TestWideChar;

var
  lFile: Text;
  lFirst, lSecond: WideChar;
begin
  WriteRaw(cFileName, Bytes('A'#$03A3+LineEnding, False));
  OpenRead(lFile, CP_UTF16);
  Read(lFile, lFirst, lSecond);
  Close(lFile);
  Check((lFirst='A') and (lSecond=#$03A3), 'Read of WideChars gives A and U+03A3');
end;


procedure TestUTF8String;

var
  lFile: Text;
  lLine: UTF8String;
begin
  WriteRaw(cFileName, Bytes('A'#$03A3#$00E9+LineEnding, False));
  OpenRead(lFile, CP_UTF16);
  Readln(lFile, lLine);
  Close(lFile);
  Check((Length(lLine)=5) and (lLine[1]='A') and (Ord(lLine[2])=$CE) and (Ord(lLine[3])=$A3)
    and (Ord(lLine[4])=$C3) and (Ord(lLine[5])=$A9), 'Readln of a UTF8String gives the UTF-8 bytes');
end;


procedure TestWriteUTF8AnsiString;

var
  lFile: Text;
  lText: RawByteString;
begin
  lText:='';
  SetLength(lText, 3);
  lText[1]:='A';
  lText[2]:=AnsiChar($CE);
  lText[3]:=AnsiChar($A3);
  SetCodePage(lText, CP_UTF8, False);
  Assign(lFile, cFileName);
  SetTextCodePage(lFile, CP_UTF16BE);
  Rewrite(lFile);
  Write(lFile, lText);
  Close(lFile);
  Check(SameBytes(ReadRaw(cFileName), Bytes('A'#$03A3, True)), 'Write of a UTF-8 string gives UTF-16');
end;


procedure TestAppend(aBigEndian: Boolean);

var
  lFile: Text;
begin
  Assign(lFile, cFileName);
  SetTextCodePage(lFile, CP(aBigEndian));
  Rewrite(lFile);
  Writeln(lFile, 'first');
  Close(lFile);
  Append(lFile);
  Writeln(lFile, cLine);
  Close(lFile);
  Check(SameBytes(ReadRaw(cFileName), Bytes('first'+LineEnding+cLine+LineEnding, aBigEndian)),
    CPName(aBigEndian)+': Append adds UTF-16');
end;


procedure TestIncompleteAtClose;

var
  lFile: Text;
begin
  Assign(lFile, cFileName);
  SetTextCodePage(lFile, CP_UTF16);
  Rewrite(lFile);
  Write(lFile, 'A', AnsiChar($CE));
  Close(lFile);
  Check(SameBytes(ReadRaw(cFileName), Bytes('A'#$FFFD, False)), 'an incomplete UTF-8 sequence at Close is written as U+FFFD');
end;


var
  lFile: Text;
begin
  TestWrite(False);
  TestWrite(True);
  TestRead(False);
  TestRead(True);
  TestByteOrderMark;
  TestCodePageAfterReset;
  TestInvalid;
  TestManyLines(False, 256);
  TestManyLines(True, 256);
  TestManyLines(False, 13);
  TestManyLines(True, 4096);
  TestWideChar;
  TestUTF8String;
  TestWriteUTF8AnsiString;
  TestAppend(False);
  TestAppend(True);
  TestIncompleteAtClose;
  Assign(lFile, cFileName);
  Erase(lFile);
  if gFailures>0 then
    begin
    Writeln(gFailures, ' check(s) failed');
    Halt(1);
    end;
  Writeln('ok');
end.
