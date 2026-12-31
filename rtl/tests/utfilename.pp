unit utfilename;

{$IFDEF FPC}
{$mode objfpc}{$H+}
{$ENDIF}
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
  System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

Function TestFuncs(testidx:integer;const res,expected: string) : Boolean;
begin
  Result:=AssertEquals('Failure at '+IntToStr(TestIdx),expected,res);
end;

Function TestFileName : TTestString;

begin
  Result:='';
  // Default Unix
  AllowDirectorySeparators:=['/','\'];
  AllowDriveSeparators:=[];
  If not TestFuncs(1,ExtractFilePath('./:'),'./') then exit;
  If not TestFuncs(2,ExtractFileName('./:'),':') then exit;
  If not TestFuncs(3,ExtractFileDrive('./:'),'') then exit;

  If not TestFuncs(4,ExtractFilePath('C:/blah:blah'),'C:/') then exit;
  If not TestFuncs(5,ExtractFileName('C:/blah:blah'),'blah:blah') then exit;
  If not TestFuncs(6,ExtractFileDrive('C:/blah:blah'),'') then exit;

  If not TestFuncs(7,ExtractFilePath('./\'),'./\') then exit;
  If not TestFuncs(8,ExtractFileName('./\'),'') then exit;
  If not TestFuncs(9,ExtractFileDrive('./\'),'') then exit;

  If not TestFuncs(10,ExtractFilePath('./c:'),'./') then exit;
  If not TestFuncs(11,ExtractFileName('./c:'),'c:') then exit;
  If not TestFuncs(12,ExtractFileDrive('./c:'),'') then exit;

  If not TestFuncs(13,ExtractFilePath('\\server\share\file'),'\\server\share\') then exit;
  If not TestFuncs(14,ExtractFileName('\\server\share\file'),'file') then exit;
  If not TestFuncs(15,ExtractFileDrive('\\server\share\file'),'\\server\share') then exit;

  // Kylix compatibility mode
  AllowDirectorySeparators:=['/'];
  AllowDriveSeparators:=[];
  If not TestFuncs(101,ExtractFilePath('./:'),'./') then exit;
  If not TestFuncs(102,ExtractFileName('./:'),':') then exit;
  If not TestFuncs(103,ExtractFileDrive('./:'),'') then exit;

  If not TestFuncs(104,ExtractFilePath('C:/blah:blah'),'C:/') then exit;
  If not TestFuncs(105,ExtractFileName('C:/blah:blah'),'blah:blah') then exit;
  If not TestFuncs(106,ExtractFileDrive('C:/blah:blah'),'') then exit;

  If not TestFuncs(107,ExtractFilePath('./\'),'./') then exit;
  If not TestFuncs(108,ExtractFileName('./\'),'\') then exit;
  If not TestFuncs(109,ExtractFileDrive('./\'),'') then exit;

  If not TestFuncs(110,ExtractFilePath('./c:'),'./') then exit;
  If not TestFuncs(111,ExtractFileName('./c:'),'c:') then exit;
  If not TestFuncs(112,ExtractFileDrive('./c:'),'') then exit;

  If not TestFuncs(113,ExtractFilePath('\\server\share\file'),'') then exit;
  If not TestFuncs(114,ExtractFileName('\\server\share\file'),'\\server\share\file') then exit;
  If not TestFuncs(115,ExtractFileDrive('\\server\share\file'),'') then exit;

  // Default Windows/DOS/SO2
  AllowDirectorySeparators:=['/','\'];
  AllowDriveSeparators:=[':'];
  If not TestFuncs(201,ExtractFilePath('./:'),'./:') then exit;
  If not TestFuncs(202,ExtractFileName('./:'),'') then exit;
  If not TestFuncs(203,ExtractFileDrive('./:'),'') then exit;

  If not TestFuncs(204,ExtractFilePath('C:/blah:blah'),'C:/blah:') then exit;
  If not TestFuncs(205,ExtractFileName('C:/blah:blah'),'blah') then exit;
  If not TestFuncs(206,ExtractFileDrive('C:/blah:blah'),'C:') then exit;

  If not TestFuncs(207,ExtractFilePath('./\'),'./\') then exit;
  If not TestFuncs(208,ExtractFileName('./\'),'') then exit;
  If not TestFuncs(209,ExtractFileDrive('./\'),'') then exit;

  If not TestFuncs(210,ExtractFilePath('./c:'),'./c:') then exit;
  If not TestFuncs(211,ExtractFileName('./c:'),'') then exit;
  If not TestFuncs(212,ExtractFileDrive('./c:'),'') then exit;

  If not TestFuncs(213,ExtractFilePath('\\server\share\file'),'\\server\share\') then exit;
  If not TestFuncs(214,ExtractFileName('\\server\share\file'),'file') then exit;
  If not TestFuncs(215,ExtractFileDrive('\\server\share\file'),'\\server\share') then exit;

  // Windows/DOS/SO2 Delphi Compatibility
  AllowDirectorySeparators:=['\'];
  AllowDriveSeparators:=[':'];
  If not TestFuncs(301,ExtractFilePath('./:'),'./:') then exit;
  If not TestFuncs(302,ExtractFileName('./:'),'') then exit;
  If not TestFuncs(303,ExtractFileDrive('./:'),'') then exit;

  If not TestFuncs(304,ExtractFilePath('C:/blah:blah'),'C:/blah:') then exit;
  If not TestFuncs(305,ExtractFileName('C:/blah:blah'),'blah') then exit;
  If not TestFuncs(306,ExtractFileDrive('C:/blah:blah'),'C:') then exit;

  If not TestFuncs(307,ExtractFilePath('./\'),'./\') then exit;
  If not TestFuncs(308,ExtractFileName('./\'),'') then exit;
  If not TestFuncs(309,ExtractFileDrive('./\'),'') then exit;

  If not TestFuncs(310,ExtractFilePath('./c:'),'./c:') then exit;
  If not TestFuncs(311,ExtractFileName('./c:'),'') then exit;
  If not TestFuncs(312,ExtractFileDrive('./c:'),'') then exit;

  If not TestFuncs(313,ExtractFilePath('\\server\share\file'),'\\server\share\') then exit;
  If not TestFuncs(314,ExtractFileName('\\server\share\file'),'file') then exit;
  If not TestFuncs(315,ExtractFileDrive('\\server\share\file'),'\\server\share') then exit;
end;


// Checks that 2 file names are equal
procedure CheckName(const aMessage,aExpected,aActual : String);

begin
  AssertEquals(aMessage,aExpected,aActual);
end;


procedure TestExtractFileDrive;

begin
  AllowDirectorySeparators:=['\'];
  AllowDriveSeparators:=[':'];
  CheckName('tw6491: Drive only','c:',ExtractFileDrive('c:'));
  CheckName('tw6491: Directory','c:',ExtractFileDrive('c:\temp'));
  CheckName('tw6491: File','c:',ExtractFileDrive('c:\temp\hos.txt'));
  CheckName('tw6491: File with spaces','c:',ExtractFileDrive('c:\Program Files\My Program\run.bat'));
end;


// Checks IncludeTrailingPathDelimiter and ExcludeTrailingPathDelimiter
procedure CheckDelimiter(const aPath,aInclude,aExclude : String);

begin
  CheckName('tw10717: IncludeTrailingPathDelimiter of '+aPath,aInclude,IncludeTrailingPathDelimiter(aPath));
  CheckName('tw10717: ExcludeTrailingPathDelimiter of '+aPath,aExclude,ExcludeTrailingPathDelimiter(aPath));
end;


procedure TestTrailingPathDelimiter;

const
  D = PathDelim;

begin
{$IFDEF UNIX}
  AllowDirectorySeparators:=['/'];
{$ENDIF}
  CheckDelimiter('./:','./:'+D,'./:');
  CheckDelimiter('C:/blah:blah','C:/blah:blah'+D,'C:/blah:blah');
  CheckDelimiter('./c:','./c:'+D,'./c:');
  CheckDelimiter('\\server\share\file','\\server\share\file'+D,'\\server\share\file');
{$IFDEF UNIX}
  CheckDelimiter('./\','./\/','./\');
{$ELSE}
  CheckDelimiter('./\','./\','./');
{$ENDIF}
end;


// Checks ExtractRelativePath, ignoring which directory separator is used
procedure CheckRelativePath(const aBase,aDest,aExpected : String);

begin
  CheckName('tw10224: From '+aBase+' to '+aDest,SetDirSeparators(aExpected),SetDirSeparators(ExtractRelativePath(aBase,aDest)));
end;


procedure TestExtractRelativePath;

begin
  CheckRelativePath('c:\one\two\three\test.pp','c:\one\two\three\four\five\test2.pp','four\five\test2.pp');
  CheckRelativePath('c:\one\two\three\four\five\test.pp','c:\one\two\three\test2.pp','..\..\test2.pp');
  CheckRelativePath('c:\one\two\three\','c:\one\two\three\four\five\test.pp','four\five\test.pp');
  CheckRelativePath('c:\one\two\three\four\five\','c:\one\two\three\test.pp','..\..\test.pp');
  CheckRelativePath('c:\one\two\three\','c:\one\two\three\four\five\','four\five\');
  CheckRelativePath('c:\one\two\three\four\five\','c:\one\two\three\','..\..\');
end;


procedure TestConcatPaths;

const
  D = PathDelim;

begin
  CheckName('tw40682: Delimiter before and after','/1/2'+D+'3/',ConcatPaths(['/1/','2','3/']));
  CheckName('tw40682: Delimiter after','1/2'+D+'3/',ConcatPaths(['1/','2','3/']));
  CheckName('tw40682: Delimiter before second','1'+D+'2'+D+'3',ConcatPaths(['1','/2','3']));
  CheckName('tw40682: Empty in the middle','1/2/3',ConcatPaths(['1/','','/2/3']));
  CheckName('tw40682: Empty first, delimiter before and after','/1/2'+D+'3/',ConcatPaths(['','/1/','2','3/']));
  CheckName('tw40682: Empty first, delimiter after','1/2'+D+'3/',ConcatPaths(['','1/','2','3/']));
  CheckName('tw40682: Empty first, delimiter before second','1'+D+'2'+D+'3',ConcatPaths(['','1','/2','3']));
  CheckName('tw40682: Empty first and in the middle','1/2/3',ConcatPaths(['','1/','','/2/3']));
  CheckName('tw40682: Empty first and second','1'+D+'2',ConcatPaths(['','','1','2']));
  CheckName('tw40682: Empty last','1'+D+'2',ConcatPaths(['1','2','']));
  CheckName('tw40682: 2 times empty','',ConcatPaths(['','']));
  CheckName('tw40682: Empty only','',ConcatPaths(['']));
  CheckName('tw40682: 1 element','1',ConcatPaths(['1']));
end;


procedure TestFileSearch;

const
  SFile = 'utfilename.tmp';
  SThisDir = '.'+DirectorySeparator;

begin
  FileClose(FileCreate(SFile));
  try
    CheckName('tw1479: File name',SFile,FileSearch(SFile,PathSeparator));
    CheckName('tw1479: File name with directory',SThisDir+SFile,FileSearch(SThisDir+SFile,PathSeparator));
  finally
    DeleteFile(SFile);
  end;
end;


procedure TestExpandFileNameCodePage;

var
  lName : AnsiString;

begin
  DefaultFileSystemCodePage:=CP_UTF8;
  DefaultRTLFileSystemCodePage:=CP_ASCII;
  lName:=DirectorySeparator+'.';
  lName:=ExpandFileName(lName);
  AssertEquals('tw26627: Code page of the result',DefaultRTLFileSystemCodePage,StringCodePage(lName));
end;


// Expands aName, with every E replaced by a non-ASCII letter, as RawByteString and as UnicodeString
procedure CheckExpandBoth(const aName,aExpected : String);

const
  SLetter : UnicodeString = #$00E9;

var
  lName,lExpected : UnicodeString;
  lResult : RawByteString;

begin
  lName:=UnicodeStringReplace(UnicodeString(SetDirSeparators(aName)),'E',SLetter,[rfReplaceAll]);
  lExpected:=UnicodeStringReplace(UnicodeString(SetDirSeparators(aExpected)),'E',SLetter,[rfReplaceAll]);
  lExpected:=ExpandFileName(UnicodeString(DirectorySeparator))+lExpected;
  lResult:=ExpandFileName(RawByteString(UTF8Encode(DirectorySeparator+lName)));
  AssertTrue('RawByteString '+aName,UTF8Encode(lExpected)=lResult);
  AssertTrue('UnicodeString '+aName,lExpected=ExpandFileName(DirectorySeparator+lName));
end;


procedure TestExpandDotNames;

begin
  CheckExpandBoth('a/..b/c/..','a/..b');
  CheckExpandBoth('..b/c/..','..b');
  CheckExpandBoth('a/..b/..','a');
  CheckExpandBoth('a/..b/../c/..','a');
  CheckExpandBoth('a/..b','a/..b');
  CheckExpandBoth('a/b../c/..','a/b..');
  CheckExpandBoth('a/..','');
  CheckExpandBoth('..','');
end;


procedure TestExpandNonAscii;

begin
  DefaultFileSystemCodePage:=CP_UTF8;
  DefaultRTLFileSystemCodePage:=CP_UTF8;
  CheckExpandBoth('E//b','E/b');
  CheckExpandBoth('E/./b','E/b');
  CheckExpandBoth('E/b/.','E/b');
  CheckExpandBoth('E/a/../b','E/b');
  CheckExpandBoth('EEE/a/../b/../c','EEE/c');
  CheckExpandBoth('EE/a/..','EE');
end;


{$IFDEF MSWINDOWS}
// Checks the RawByteString and UnicodeString versions of ExpandFileName
procedure CheckExpand(const aFileName,aBasePath,aExpected : String);

begin
  CheckName('tw40834: RawByteString '+aFileName+' in '+aBasePath,aExpected,
            String(ExpandFileName(RawByteString(aFileName),RawByteString(aBasePath))));
  CheckName('tw40834: UnicodeString '+aFileName+' in '+aBasePath,aExpected,
            String(ExpandFileName(UnicodeString(aFileName),UnicodeString(aBasePath))));
end;


procedure TestExpandWindowsFileName;

begin
  CheckExpand('..\test.xyz','\\pc\share','\\pc\share\test.xyz');
  CheckExpand('\test.xyz','\\pc\share','\\pc\share\test.xyz');
  CheckExpand('\test.xyz','\\pc\share\def','\\pc\share\test.xyz');
  CheckExpand('\test.xyz','\\pc\share\def\','\\pc\share\test.xyz');
  CheckExpand('test.xyz','\\pc\share\def','\\pc\share\def\test.xyz');
  CheckExpand('..\test.xyz','\\pc\share\def','\\pc\share\test.xyz');
  CheckExpand('..\..\test.xyz','\\pc\share\a\b','\\pc\share\test.xyz');
  CheckExpand('..\..\..\test.xyz','\\pc\share\a\b','\\pc\share\test.xyz');
  CheckExpand('a\.\b\..\test.xyz','\\pc\share','\\pc\share\a\test.xyz');
  CheckExpand('\a\..\test.xyz','\\pc\share\def','\\pc\share\test.xyz');
  CheckExpand('\\other\data\test.xyz','\\pc\share','\\other\data\test.xyz');
  CheckExpand('\\other\data\x\..\..\test.xyz','\\pc\share','\\other\data\test.xyz');
  CheckExpand('\test.xyz','C:\a\b','C:\test.xyz');
  CheckExpand('..\test.xyz','C:\a\b','C:\a\test.xyz');
  CheckExpand('..\..\..\test.xyz','C:\a\b','C:\test.xyz');
end;
{$ENDIF MSWINDOWS}


{$IF DEFINED(MSWINDOWS) or DEFINED(GO32V2)}
procedure TestExpandDriveLetter;

begin
  CheckName('tw6980: Drive letter in uppercase','C:\test',ExpandFileName('c:\test'));
end;
{$ENDIF}


procedure TestFileNameCase;

const
  SFile = 'utfilenamecase.dat';
  SOtherCase = 'UtFileNameCase.dat';

begin
  FileClose(FileCreate(SFile));
  try
    AssertEquals('File with other case exists',not IsFileNameCaseSensitive(SFile),FileExists(SOtherCase));
    AssertTrue('Case sensitive names preserve case',IsFileNameCasePreserving(SFile) or not IsFileNameCaseSensitive(SFile));
  finally
    DeleteFile(SFile);
  end;
end;


begin
  SysutilsTest('TestFileName',@TestFileName);
  SysutilsTest('FileNameCase',@TestFileNameCase);
  SysutilsTest('FileNameDrive',@TestExtractFileDrive);
  SysutilsTest('FileNameTrailingDelimiter',@TestTrailingPathDelimiter);
  SysutilsTest('FileNameRelativePath',@TestExtractRelativePath);
  SysutilsTest('FileNameConcatPaths',@TestConcatPaths);
  SysutilsTest('FileNameFileSearch',@TestFileSearch);
  SysutilsTest('FileNameExpandCodePage',@TestExpandFileNameCodePage);
  SysutilsTest('FileNameExpandNonAscii',@TestExpandNonAscii);
{$IFNDEF HASAMIGA}
  SysutilsTest('FileNameExpandDotNames',@TestExpandDotNames);
{$ENDIF}
{$IF DEFINED(MSWINDOWS) or DEFINED(GO32V2)}
  SysutilsTest('FileNameExpandDriveLetter',@TestExpandDriveLetter);
{$ENDIF}
{$IFDEF MSWINDOWS}
  SysutilsTest('FileNameExpandWindows',@TestExpandWindowsFileName);
{$ENDIF}
end.
