{ %target=win32,win64 }
{ The single byte FindFirst/FindNext convert a found name without best fit:
  a character the code page cannot hold must not become a path character }
program tfindbestfit;

{$mode objfpc}{$H+}

uses
  Windows, SysUtils;

var
  gErrors: Integer = 0;
  gRoot: UnicodeString;


{ The temporary directory, without a conversion to the ANSI code page }
function SystemTempDir: UnicodeString;

begin
  SetLength(Result,MAX_PATH+1);
  SetLength(Result,GetTempPathW(Length(Result),PWideChar(Result)));
end;


function Hex(const aValue: RawByteString): string;

var
  lIdx: Integer;

begin
  Result:='';
  for lIdx:=1 to Length(aValue) do
    Result:=Result+IntToHex(Ord(aValue[lIdx]),2)+' ';
end;


function SameBytes(const aLeft, aRight: RawByteString): Boolean;

begin
  Result:=(Length(aLeft)=Length(aRight)) and
          ((Length(aLeft)=0) or (CompareByte(aLeft[1],aRight[1],Length(aLeft))=0));
end;


procedure CreateEmptyFile(const aName: UnicodeString);

var
  lHandle: THandle;

begin
  lHandle:=FileCreate(aName);
  if lHandle=THandle(-1) then
    begin
    Writeln('Cannot create ',UTF8Encode(aName));
    Halt(1);
    end;
  FileClose(lHandle);
end;


{ Checks that the single byte FindFirst/FindNext find exactly aExpected in aDir,
  each name compared byte for byte. }
procedure CheckFound(const aRow: string; const aDir: UnicodeString;
  const aExpected: array of RawByteString);

var
  lFound: array of RawByteString;
  lInfo: TRawByteSearchRec;
  lPattern: RawByteString;
  lName: UnicodeString;
  lExpIdx, lFoundIdx: Integer;
  lMatched: Boolean;

begin
  lFound:=nil;
  lPattern:=UTF8Encode(aDir+'*');
  if FindFirst(lPattern,faAnyFile and not faDirectory,lInfo)=0 then
    try
      repeat
        SetLength(lFound,Length(lFound)+1);
        lFound[High(lFound)]:=lInfo.Name;
      until FindNext(lInfo)<>0;
    finally
      FindClose(lInfo);
    end;
  if Length(lFound)<>Length(aExpected) then
    begin
    Writeln(aRow,' ERROR: found ',Length(lFound),' names, expected ',Length(aExpected));
    Inc(gErrors);
    end;
  for lExpIdx:=0 to High(aExpected) do
    begin
    lMatched:=False;
    for lFoundIdx:=0 to High(lFound) do
      if SameBytes(lFound[lFoundIdx],aExpected[lExpIdx]) then
        lMatched:=True;
    if lMatched then
      Writeln(aRow,' "',Hex(aExpected[lExpIdx]),'" OK')
    else
      begin
      Writeln(aRow,' ERROR: "',Hex(aExpected[lExpIdx]),'" not found');
      Inc(gErrors);
      end;
    end;
  for lFoundIdx:=0 to High(lFound) do
    begin
    if StringCodePage(lFound[lFoundIdx])<>DefaultRTLFileSystemCodePage then
      begin
      Writeln(aRow,' ERROR: "',Hex(lFound[lFoundIdx]),'" has code page ',StringCodePage(lFound[lFoundIdx]));
      Inc(gErrors);
      end;
    { what the name says, read in its own code page }
    lName:=UnicodeString(lFound[lFoundIdx]);
    if (Pos('\',lName)<>0) or (Pos('/',lName)<>0) or (Pos(':',lName)<>0) or (lName='..') then
      begin
      Writeln(aRow,' ERROR: found the path name "',Hex(lFound[lFoundIdx]),'"');
      Inc(gErrors);
      end;
    end;
end;


{ Checks that searching aDir again with each name the single byte FindFirst/
  FindNext found there finds nothing, or only the file of exactly that name:
  a replaced character must not act as a wildcard }
procedure CheckSearchAgain(const aRow: string; const aDir: UnicodeString);

var
  lInfo: TRawByteSearchRec;
  lAgain: TUnicodeSearchRec;
  lNames: array of RawByteString;
  lName: UnicodeString;
  lIdx: Integer;

begin
  lNames:=nil;
  if FindFirst(UTF8Encode(aDir+'*'),faAnyFile and not faDirectory,lInfo)=0 then
    try
      repeat
        SetLength(lNames,Length(lNames)+1);
        lNames[High(lNames)]:=lInfo.Name;
      until FindNext(lInfo)<>0;
    finally
      FindClose(lInfo);
    end;
  if Length(lNames)=0 then
    begin
    Writeln(aRow,' ERROR: found no names');
    Inc(gErrors);
    end;
  for lIdx:=0 to High(lNames) do
    begin
    lName:=UnicodeString(lNames[lIdx]);
    if FindFirst(aDir+lName,faAnyFile and not faDirectory,lAgain)=0 then
      begin
      if lAgain.Name=lName then
        Writeln(aRow,' "',Hex(lNames[lIdx]),'" finds itself, OK')
      else
        begin
        Writeln(aRow,' ERROR: "',Hex(lNames[lIdx]),'" finds "',UTF8Encode(lAgain.Name),'"');
        Inc(gErrors);
        end;
      FindClose(lAgain);
      end
    else
      Writeln(aRow,' "',Hex(lNames[lIdx]),'" finds nothing, OK');
    end;
end;


{ The bytes the code page holds for aName, as the RTL converts a string
  (with best fit, where the code page has one). }
function Narrow(const aName: UnicodeString; aCodePage: TSystemCodePage): RawByteString;

begin
  Result:='';
  widestringmanager.Unicode2AnsiMoveProc(PUnicodeChar(aName),Result,aCodePage,Length(aName));
end;


const
  cDoubleByte: array[0..3] of TSystemCodePage = (932, 936, 949, 950);

var
  lDirA, lDirB, lDirC, lTraversal, lAccent, lPathChars, lDots, lSnowman: UnicodeString;
  lSavedCodePage: TSystemCodePage;
  lExpected: RawByteString;
  lCpIdx: Integer;

begin
  gRoot:=SystemTempDir;
  if gRoot='' then
    begin
    Writeln('Cannot get the temporary directory');
    Halt(1);
    end;
  gRoot:=IncludeTrailingPathDelimiter(gRoot)+'tfindbestfit'+UnicodeString(IntToStr(GetProcessID));
  lDirA:=gRoot+'\a\';
  lDirB:=gRoot+'\b\';
  lDirC:=gRoot+'\c\';
  if not ForceDirectories(lDirA) or not ForceDirectories(lDirB) or not ForceDirectories(lDirC) then
    begin
    Writeln('Cannot create ',UTF8Encode(gRoot));
    Halt(1);
    end;
  { '..' + U+FF3C FULLWIDTH REVERSE SOLIDUS + 'x.txt': with best fit '..\x.txt' }
  lTraversal:='..'+WideChar($FF3C)+'x.txt';
  { 'b' + U+00E9: cp1252 holds it }
  lAccent:='b'+WideChar($E9)+'.txt';
  { U+FF1A FULLWIDTH COLON, U+FF0F FULLWIDTH SOLIDUS: with best fit 'c:/.txt' }
  lPathChars:='c'+WideChar($FF1A)+WideChar($FF0F)+'.txt';
  { two U+FF0E FULLWIDTH FULL STOP: with best fit '..' }
  lDots:=WideChar($FF0E)+WideChar($FF0E);
  { U+2603 SNOWMAN: no look-alike in cp1252 }
  lSnowman:='d'+WideChar($2603)+'.txt';
  { a directory holding one name, so FindFirst finds it }
  CreateEmptyFile(lDirA+lTraversal);
  { names that FindNext finds }
  CreateEmptyFile(lDirB+'a.txt');
  CreateEmptyFile(lDirB+lAccent);
  CreateEmptyFile(lDirB+lPathChars);
  CreateEmptyFile(lDirB+lDots);
  CreateEmptyFile(lDirC+lSnowman);
  lSavedCodePage:=DefaultRTLFileSystemCodePage;
  try
    SetMultiByteRTLFileSystemCodePage(1252);
    CheckFound('1 cp1252 FindFirst',lDirA,['..|x.txt']);
    CheckFound('2 cp1252 FindNext',lDirB,['a.txt','b'#$E9'.txt','c||.txt','||']);
    { a found name used as a search pattern must not match another file, as '?' would }
    CheckSearchAgain('3 cp1252 search again',lDirB);
    { a character without a look-alike gives '|' too }
    CheckFound('4 cp1252 no look-alike',lDirC,['d|.txt']);
    SetMultiByteRTLFileSystemCodePage(CP_UTF8);
    CheckFound('5 utf-8',lDirA,[UTF8Encode(lTraversal)]);
    { GB18030 does not accept WC_NO_BEST_FIT_CHARS; it holds every character }
    if not IsValidCodePage(54936) then
      Writeln('6 gb18030 skipped: the code page is not installed')
    else
      begin
      lExpected:=Narrow(lTraversal,54936);
      if (lExpected='') or (Pos('\',lExpected)<>0) then
        begin
        Writeln('6 gb18030 ERROR: cannot convert, got "',Hex(lExpected),'"');
        Inc(gErrors);
        end
      else
        begin
        SetMultiByteRTLFileSystemCodePage(54936);
        CheckFound('6 gb18030',lDirA,[lExpected]);
        end;
      end;
    { EBCDIC: '|' is not the byte $7C there }
    if not IsValidCodePage(37) then
      Writeln('7 cp37 skipped: the code page is not installed')
    else
      begin
      lExpected:=Narrow('..|x.txt',37);
      if Length(lExpected)<>8 then
        begin
        Writeln('7 cp37 ERROR: cannot convert, got "',Hex(lExpected),'"');
        Inc(gErrors);
        end
      else
        begin
        SetMultiByteRTLFileSystemCodePage(37);
        CheckFound('7 cp37',lDirA,[lExpected]);
        CheckSearchAgain('7 cp37 search again',lDirA);
        end;
      end;
    { double-byte code pages: the replaced character is the one byte '|' }
    for lCpIdx:=Low(cDoubleByte) to High(cDoubleByte) do
      if not IsValidCodePage(cDoubleByte[lCpIdx]) then
        Writeln('8 cp',cDoubleByte[lCpIdx],' skipped: the code page is not installed')
      else
        begin
        SetMultiByteRTLFileSystemCodePage(cDoubleByte[lCpIdx]);
        CheckFound('8 cp'+IntToStr(cDoubleByte[lCpIdx]),lDirC,['d|.txt']);
        end;
  finally
    SetMultiByteRTLFileSystemCodePage(lSavedCodePage);
    DeleteFile(lDirA+lTraversal);
    DeleteFile(lDirB+'a.txt');
    DeleteFile(lDirB+lAccent);
    DeleteFile(lDirB+lPathChars);
    DeleteFile(lDirB+lDots);
    DeleteFile(lDirC+lSnowman);
    RemoveDir(lDirA);
    RemoveDir(lDirB);
    RemoveDir(lDirC);
    RemoveDir(gRoot);
  end;
  Writeln(gErrors,' errors');
  Halt(gErrors);
end.
