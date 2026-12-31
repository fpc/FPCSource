unit utffirst;
{$mode objfpc}
{$h+}
{$codepage utf8}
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
  System.Classes, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

Function dotffirstutf8 : TTestString;

const
  FNAME = utf8string('adéfg');

var
  f: thandle;
  res: longint;
  fnamecmp,
  fsearch : utf8string;
  rsr: TRawByteSearchRec;

begin
  Result:='';
  DeleteFile(FNAME);
  f:=FileCreate(FNAME);
  if f<=0 then
    Exit('Cannot create file');
  FileClose(f);

  { determine how the file system reports the name of the file (with the é
    precomposed or decomposed) so we can pass the correct form to findfirst. We cannot
    deal with this automatically in findfirst itself, because some OSes/file systems
    allow both forms to coexist. }
  if (findfirst('ad*fg',faAnyFile and not(faDirectory),rsr)<>0) then
    Exit('Findfirst 1 did not return result')
  else
    begin
      fnamecmp:=rsr.name;
      findclose(rsr);
    end;

  fsearch:=fnamecmp;
  fsearch[1]:='?';
  res:=findfirst(fsearch,faAnyFile and not(faDirectory),rsr);

  if Not AssertEquals('Findfirst 2: res',0,Res) then
    exit;
  if not AssertEquals('Findfirst 2 : name',fnamecmp,rsr.name) then
    begin
    findclose(rsr);
    exit;
    end;
  findclose(rsr);
  fsearch:=fnamecmp;
  fsearch[2]:='?';
  if (findfirst(fsearch,faAnyFile and not(faDirectory),rsr)<>0) or
     (rsr.name<>fnamecmp) then
    Exit('FindFirst 3 failed')
  else
    findclose(rsr);

  { must succeed regardless of whether the é is decomposed or not }
  if (findfirst('ad?fg',faAnyFile and not(faDirectory),rsr)<>0) or
     (rsr.name<>fnamecmp) then
    Exit('FindFirst 4 failed')
  else
    findclose(rsr);

  { this should succeed if if the the é is decomposed (at least "ls ade?fg" succeeds
    on Mac OS X) }
  if (fnamecmp[3]='e') then
    if (findfirst('ade?fg',faAnyFile and not(faDirectory),rsr)<>0) then
      Exit('FindFirst 5')
    else
      findclose(rsr);

  fsearch:=fnamecmp;
  fsearch[length(fsearch)-1]:='?';
  if (findfirst(fsearch,faAnyFile and not(faDirectory),rsr)<>0) or
     (rsr.name<>fnamecmp) then
    Exit('FindFirst 6')
  else
    findclose(rsr);

  fsearch:=fnamecmp;
  fsearch[length(fsearch)]:='?';
  if (findfirst(fsearch,faAnyFile and not(faDirectory),rsr)<>0) or
     (rsr.name<>fnamecmp) then
    Exit('FindFirst 7')
  else
    findclose(rsr);

  if (findfirst('a*fg',faAnyFile and not(faDirectory),rsr)<>0) or
     (rsr.name<>fnamecmp) then
    Exit('FindFirst 8')
  else
    findclose(rsr);

  if (findfirst('ad*',faAnyFile and not(faDirectory),rsr)<>0) or
     (rsr.name<>fnamecmp) then
    Exit('FindFirst 9')
  else
    findclose(rsr);

  fsearch:=fnamecmp;
  fsearch[length(fsearch)-1]:='*';
  if (findfirst(fsearch,faAnyFile and not(faDirectory),rsr)<>0) or
     (rsr.name<>fnamecmp) then
    Exit('FindFirst 10')
  else
    findclose(rsr);
end;

Function tffirstutf8 : TTestString;
const
  FNAME = utf8string('adéfg');

Var
  curdir: utf8string;

begin
  RemoveDir('tffdir');
  if not DirectoryExists('tffdir') then
    if not CreateDir('tffdir') then
      exit('Failed to create test dir tffdir');
  curdir:=utf8string(GetCurrentDir);
  if not SetCurrentDir('tffdir') then
    Exit('Cannot chdir to  test dir');
  DefaultRTLFileSystemCodePage:=CP_UTF8;
  Result:=dotffirstutf8;
  DeleteFile(FNAME);
  SetCurrentDir(curdir);
  RemoveDir('tffdir');
end;



Function dotffirstutf16 : TTestString;

const
  FNAME = unicodestring('adéfg');
var
  f: thandle;
  res: longint;
  fnamecmp,
  fsearch,
  curdir: unicodestring;
  usr: TUnicodeSearchRec;
begin
  DeleteFile(FNAME);
  f:=FileCreate(FNAME);
  if f<=0 then
    Exit('Failed to create file');
  FileClose(f);

  { determine how the file system reports the name of the file (with the é
    precomposed or decomposed) so we can pass the correct form to findfirst. We cannot
    deal with this automatically in findfirst itself, because some OSes/file systems
    allow both forms to coexist. }
  if (findfirst('ad*fg',faAnyFile and not(faDirectory),usr)<>0) then
    Exit('Failed at 11')
  else
    begin
      fnamecmp:=usr.name;
      findclose(usr);
    end;

  fsearch:=fnamecmp;
  fsearch[1]:='?';
  res:=findfirst(fsearch,faAnyFile and not(faDirectory),usr);
  if Not AssertEquals('Findfirst 2 res',0,Res) then exit;
  if Not AssertEquals('Findfirst 2 name',fnamecmp,usr.name) then
    begin
    findClose(usr);
    exit;
    end;
  findclose(usr);

  fsearch:=fnamecmp;
  fsearch[2]:='?';
  if (findfirst(fsearch,faAnyFile and not(faDirectory),usr)<>0) or
     (usr.name<>fnamecmp) then
    Exit('Failed at 13')
  else
    findclose(usr);

  { must succeed regardless of whether the é is decomposed or not }
  if (findfirst('ad?fg',faAnyFile and not(faDirectory),usr)<>0) or
     (usr.name<>fnamecmp) then
    Exit('Failed at 14')
  else
    findclose(usr);

  { this should succeed if if the the é is decomposed (at least "ls ade?fg" succeeds
    on Mac OS X) }
  if (fnamecmp[3]='e') then
    if (findfirst('ade?fg',faAnyFile and not(faDirectory),usr)<>0) then
      Exit('Failed at 15')
    else
      findclose(usr);

  fsearch:=fnamecmp;
  fsearch[length(fsearch)-1]:='?';
  if (findfirst(fsearch,faAnyFile and not(faDirectory),usr)<>0) or
     (usr.name<>fnamecmp) then
    Exit('Failed at 16')
  else
    findclose(usr);

  fsearch:=fnamecmp;
  fsearch[length(fsearch)]:='?';
  if (findfirst(fsearch,faAnyFile and not(faDirectory),usr)<>0) or
     (usr.name<>fnamecmp) then
    Exit('Failed at 17')
  else
    findclose(usr);

  if (findfirst('a*fg',faAnyFile and not(faDirectory),usr)<>0) or
     (usr.name<>fnamecmp) then
    Exit('Failed at 18')
  else
    findclose(usr);

  if (findfirst('ad*',faAnyFile and not(faDirectory),usr)<>0) or
     (usr.name<>fnamecmp) then
    Exit('Failed at 19')
  else
    findclose(usr);

  fsearch:=fnamecmp;
  fsearch[length(fsearch)-1]:='*';
  if (findfirst(fsearch,faAnyFile and not(faDirectory),usr)<>0) or
     (usr.name<>fnamecmp) then
    Exit('Failed at 20')
  else
    findclose(usr);
end;

Function tffirstutf16 : TTestString;
const
  FNAME = unicodestring('adéfg');

Var
  curdir: utf8string;

begin
  RemoveDir('tffdir');
  if not DirectoryExists('tffdir') then
    if not CreateDir('tffdir') then
      exit('Failed to create test dir tffdir');
  curdir:=utf8string(GetCurrentDir);
  if not SetCurrentDir('tffdir') then
    Exit('Cannot chdir to  test dir');
  DefaultRTLFileSystemCodePage:=CP_UTF8;
  Result:=Dotffirstutf16;
  DeleteFile(FNAME);
  SetCurrentDir(curdir);
  RemoveDir('tffdir');
end;

const
  SSearchDir = 'utffirst';

// Creates the files aNames in a new directory
procedure CreateFiles(const aNames : Array of String);

var
  I : Integer;

begin
  AssertTrue('Create directory',DirectoryExists(SSearchDir) or CreateDir(SSearchDir));
  for I:=0 to High(aNames) do
    FileClose(FileCreate(SSearchDir+DirectorySeparator+aNames[I]));
end;


// Deletes the files aNames and the directory
procedure DeleteFiles(const aNames : Array of String);

var
  I : Integer;

begin
  for I:=0 to High(aNames) do
    DeleteFile(SSearchDir+DirectorySeparator+aNames[I]);
  RemoveDir(SSearchDir);
end;


// Counts the files that match aMask, and checks the age of each
function CountFiles(const aMask : String; aAttr : Longint) : Integer;

var
  lInfo : TSearchRec;
  lAge : Int64;

begin
  Result:=0;
  if FindFirst(aMask,aAttr,lInfo)=0 then
    repeat
      if (lInfo.Attr and faDirectory)=0 then
        begin
        Inc(Result);
        lAge:=FileAge(ExtractFilePath(aMask)+lInfo.Name);
        AssertTrue('tw719: FileAge of '+lInfo.Name,lAge<>-1);
        AssertTrue('tw719: Date of '+lInfo.Name,Abs(FileDateToDateTime(lAge)-Now)<2);
        end;
    until FindNext(lInfo)<>0;
  FindClose(lInfo);
end;


procedure TestFindFirstMask;

const
  Names : Array[0..2] of String = ('host1.txt','host2.txt','other.txt');

var
  lInfo : TSearchRec;

begin
  CreateFiles(Names);
  try
    AssertEquals('tw1255: Directory and wildcard',2,CountFiles(SSearchDir+DirectorySeparator+'host*',faAnyFile));
    AssertEquals('tw1255: Directory and wildcard as extension',1,CountFiles(SSearchDir+DirectorySeparator+'other.*',faAnyFile));
    AssertTrue('Change directory',SetCurrentDir(SSearchDir));
    AssertEquals('tw719: *.*',3,CountFiles('*.*',faAnyFile));
    AssertEquals('tw14020: Current directory and all files',3,CountFiles('.'+DirectorySeparator+AllFilesMask,0));
  finally
    SetCurrentDir('..');
    DeleteFiles(Names);
  end;
  FindFirst('c:\*.*',faVolumeID,lInfo);
  FindClose(lInfo);
end;


{$IFDEF UNIX}
procedure TestFindFirstHidden;

const
  Names : Array[0..0] of String = ('.hidden');

var
  lInfo : TSearchRec;
  lFound : Boolean;

begin
  CreateFiles(Names);
  try
    lFound:=False;
    if FindFirst(SSearchDir+'/'+AllFilesMask,faHidden,lInfo)=0 then
      repeat
        if lInfo.Name=Names[0] then
          begin
          lFound:=True;
          AssertTrue('tw14020: Attribute of hidden file',(lInfo.Attr and faHidden)<>0);
          end;
      until FindNext(lInfo)<>0;
    FindClose(lInfo);
    AssertTrue('tw14020: Hidden file found',lFound);
  finally
    DeleteFiles(Names);
  end;
end;
{$ENDIF UNIX}


{$IF DEFINED(UNIX) and not DEFINED(ANDROID)}
const
  SEte = {$IF SizeOf(Char)=1}#$C3#$A9't'#$C3#$A9{$ELSE}#$00E9't'#$00E9{$ENDIF};

// Checks the names of the files that match aMask. Order the expected names, end each one with a comma.
procedure CheckMask(const aMask,aExpected : String);

var
  lList : TStringList;
  lInfo : TSearchRec;
  lName,lNames : String;

begin
  lNames:='';
  lList:=TStringList.Create;
  lList.UseLocale:=False;
  try
    if FindFirst(SSearchDir+'/'+aMask,faAnyFile and not faDirectory,lInfo)=0 then
      repeat
        lList.Add(lInfo.Name);
      until FindNext(lInfo)<>0;
    FindClose(lInfo);
    lList.Sort;
    for lName in lList do
      lNames:=lNames+lName+',';
  finally
    lList.Free;
  end;
  AssertEquals('Files for '+aMask,aExpected,lNames);
end;


// Checks masks that differ in case from the names
procedure CheckInsensitive;

begin
  CheckMask('*.txt','Alpha.TXT,beta.txt,'+SEte+'.TXT,');
  CheckMask('a*','Alpha.TXT,');
  CheckMask('?LPHA.*','Alpha.TXT,');
  CheckMask('G*a.DAT','GAMMA.dat,');
  CheckMask('*X*','Alpha.TXT,beta.txt,'+SEte+'.TXT,');
  CheckMask(SEte+'.t?t',SEte+'.TXT,');
  CheckMask('*.doc','');
end;


procedure TestFindFirstCase;

const
  Names : Array[0..3] of String = ('Alpha.TXT','beta.txt','GAMMA.dat',SEte+'.TXT');

var
  lSensitive : Boolean;

begin
  DefaultSystemCodePage:=CP_UTF8;
  DefaultFileSystemCodePage:=CP_UTF8;
  DefaultRTLFileSystemCodePage:=CP_UTF8;
  CreateFiles(Names);
  try
    lSensitive:=IsFileNameCaseSensitive(SSearchDir);
    if lSensitive then
      begin
      CheckMask('*.txt','beta.txt,');
      CheckMask('a*','');
      CheckMask('G*a.DAT','');
      CheckMask('*A*','Alpha.TXT,GAMMA.dat,');
      end
    else
      CheckInsensitive;
    FileNameCaseSensitive:=False;
    CheckInsensitive;
    FileNameCaseSensitive:=True;
    if lSensitive then
      CheckMask('*.txt','beta.txt,');
  finally
    DeleteFiles(Names);
  end;
end;
{$ENDIF}


begin
  Case GetSysTestOS of
    'linux','freebsd','openbsd','netbsd','win32','win64','darwin','haiku','morphos','wasip1','wasip1threads' :
       begin
       SysutilsTest('TestFFirstUtf8',@tffirstutf8);
       SysutilsTest('TestFFirstUtf16',@tffirstutf16);
       end;
  end;
  SysUtilsTest('FindFirstMask',@TestFindFirstMask);
{$IF DEFINED(UNIX) and not DEFINED(ANDROID)}
  SysUtilsTest('FindFirstCase',@TestFindFirstCase);
{$ENDIF}
{$IFDEF UNIX}
  SysUtilsTest('FindFirstHidden',@TestFindFirstHidden);
{$ENDIF}
end.
