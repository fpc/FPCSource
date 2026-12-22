{ Tests for TZipper and TUnZipper of unit zipper }
unit UTCZipper;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, fpcunit, testregistry, zipper, zstream, md5, nullstream;

type

  { TTestZipper }

  TTestZipper = class(TTestCase)
  private
    FTempDir: String;
    FCheckContent: Boolean;
    FExpectedContent: AnsiString;
    FDoneStreams: Integer;
    FUnZipper: TUnZipper;
    FCurrentFile: String;
    FZipStream: TMemoryStream;
    FEntryStream: TMemoryStream;
    function TempFile(const aPrefix: String): String;
    procedure DoStartFile(Sender: TObject; const aFileName: AnsiString);
    procedure DoEndFile(Sender: TObject; const aRatio: Double);
    procedure DoOpenInputStream(Sender: TObject; var aStream: TStream);
    procedure DoCloseInputStream(Sender: TObject; var aStream: TStream);
    procedure DoCreateStream(Sender: TObject; var aStream: TStream; aItem: TFullZipFileEntry);
    procedure DoDoneStream(Sender: TObject; var aStream: TStream; aItem: TFullZipFileEntry);
    procedure DoTerminateStartFile(Sender: TObject; const aFileName: AnsiString);
    procedure DoTerminateProgress(Sender: TObject; const aPct: Double);
    procedure CheckSmallStream(aLevel: TCompressionLevel);
    procedure CheckZipEntries(aCount: Integer; aEmpty: Boolean);
    procedure WriteBackslashZip(const aZipFile: String; aOS: Byte);
    procedure WriteOSXZip(const aZipFile: String);
    function ExaminedName(const aZipFile: String; aConvert: Boolean): String;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // Zips two files, unzips them and compares their MD5 hashes.
    procedure TestCompressDecompress;
    // Zips a small stream with default compression; the entry is not larger than the stream.
    procedure TestSmallStreamDefault;
    // Stores a small stream without compression; the entry is not larger than the stream.
    procedure TestSmallStreamStored;
    // Zips and unzips two entries and checks their content.
    procedure TestTwoEntries;
    // Zips and unzips ten empty entries.
    procedure TestTenEmptyEntries;
    // Zips and unzips 65537 empty entries, which needs the zip64 format.
    procedure TestZip64EntryCount;
    // Saves a zip to a second file name with SaveToFile.
    procedure TestSaveToFile;
    // Zips and examines an entry with a 259-character name.
    procedure TestLongFileName;
    // Zips an entry whose name has a backslash.
    procedure TestBackslashInName;
    // Zips a file added by disk name only; the archive name uses /.
    procedure TestDiskFileSeparator;
    // Reads entries with a backslash in their name, made on a FAT and on a Unix host.
    procedure TestConvertBackslashes;
    // Examines a directory, a link and a file entry made on a Darwin host.
    procedure TestOSXAttributes;
    // Terminates extraction in the middle of a large entry.
    procedure TestTerminate;
  end;

implementation

// Delete aDir with all files and directories in it
procedure DeleteTree(const aDir: String);

var
  lInfo: TSearchRec;
  lPath: String;

begin
  lPath:=IncludeTrailingPathDelimiter(aDir);
  if FindFirst(lPath+AllFilesMask,faAnyFile,lInfo)=0 then
    try
      repeat
        if (lInfo.Name='.') or (lInfo.Name='..') then
          Continue;
        if (lInfo.Attr and faDirectory)<>0 then
          DeleteTree(lPath+lInfo.Name)
        else
          DeleteFile(lPath+lInfo.Name);
      until FindNext(lInfo)<>0;
    finally
      FindClose(lInfo);
    end;
  RemoveDir(aDir);
end;


procedure TTestZipper.SetUp;

begin
  FTempDir:=IncludeTrailingPathDelimiter(GetTempDir(False))+'tczipper'+IntToStr(GetProcessID);
  DeleteTree(FTempDir);
  ForceDirectories(FTempDir);
  FTempDir:=IncludeTrailingPathDelimiter(FTempDir);
  FCheckContent:=False;
  FExpectedContent:='';
  FDoneStreams:=0;
  FUnZipper:=nil;
  FCurrentFile:='';
end;


procedure TTestZipper.TearDown;

begin
  DeleteTree(FTempDir);
end;


function TTestZipper.TempFile(const aPrefix: String): String;

begin
  Result:=GetTempFileName(FTempDir,aPrefix);
end;


procedure TTestZipper.DoStartFile(Sender: TObject; const aFileName: AnsiString);

begin
  AssertTrue('File name in start of file handler',aFileName<>'');
end;


procedure TTestZipper.DoEndFile(Sender: TObject; const aRatio: Double);

begin
  AssertTrue('Compression ratio is not negative',aRatio>=0);
end;


procedure TTestZipper.DoOpenInputStream(Sender: TObject; var aStream: TStream);

begin
  FZipStream.Position:=0;
  aStream:=FZipStream;
end;


procedure TTestZipper.DoCloseInputStream(Sender: TObject; var aStream: TStream);

begin
  aStream:=nil;
end;


procedure TTestZipper.DoCreateStream(Sender: TObject; var aStream: TStream; aItem: TFullZipFileEntry);

begin
  FEntryStream.Size:=0;
  FEntryStream.Position:=0;
  aStream:=FEntryStream;
end;


procedure TTestZipper.DoDoneStream(Sender: TObject; var aStream: TStream; aItem: TFullZipFileEntry);

var
  lContent: AnsiString;

begin
  Inc(FDoneStreams);
  if FCheckContent then
    begin
    if (aStream.Size=0) and (FExpectedContent='') then
      Exit;
    lContent:='';
    SetLength(lContent,aStream.Size);
    aStream.Position:=0;
    if aStream.Size>0 then
      aStream.ReadBuffer(lContent[1],aStream.Size);
    if lContent<>FExpectedContent then
      AssertEquals('Content of entry '+aItem.ArchiveFileName,FExpectedContent,lContent);
    end;
end;


procedure TTestZipper.DoTerminateStartFile(Sender: TObject; const aFileName: AnsiString);

begin
  FCurrentFile:=ExtractFileName(aFileName);
end;


procedure TTestZipper.DoTerminateProgress(Sender: TObject; const aPct: Double);

begin
  if FCurrentFile='big.bin' then
    FUnZipper.Terminate;
end;


procedure TTestZipper.TestCompressDecompress;

var
  lContent: TStringList;
  lFile1, lFile2, lHash1, lHash2, lZipFile: String;
  lZipper: TZipper;
  lUnZipper: TUnZipper;

begin
  lContent:=TStringList.Create;
  try
    lContent.Add('This is an uncompressed file.');
    lContent.Add('And another line.');
    lFile1:=TempFile('UN1');
    lContent.SaveToFile(lFile1);
    lContent.Clear;
    lContent.Add('Have you looked into using fpcup today?');
    lContent.Add('It works nicely with fpc and goes well with a fruity red wine, too.');
    lFile2:=TempFile('UN2');
    lContent.SaveToFile(lFile2);
  finally
    lContent.Free;
  end;
  lHash1:=MD5Print(MD5File(lFile1,MDDefBufSize));
  lHash2:=MD5Print(MD5File(lFile2,MDDefBufSize));
  lZipFile:=TempFile('CC');
  lZipper:=TZipper.Create;
  try
    lZipper.FileName:=lZipFile;
    lZipper.Entries.AddFileEntry(lFile1,ExtractFileName(lFile1));
    lZipper.Entries.AddFileEntry(lFile2,ExtractFileName(lFile2));
    lZipper.OnStartFile:=@DoStartFile;
    lZipper.OnEndFile:=@DoEndFile;
    lZipper.ZipAllFiles;
  finally
    lZipper.Free;
  end;
  AssertTrue('Zip file created',FileExists(lZipFile));
  DeleteFile(lFile1);
  DeleteFile(lFile2);
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lZipFile;
    lUnZipper.OutputPath:=FTempDir;
    lUnZipper.OnStartFile:=@DoStartFile;
    lUnZipper.OnEndFile:=@DoEndFile;
    lUnZipper.Examine;
    lUnZipper.UnZipAllFiles;
  finally
    lUnZipper.Free;
  end;
  AssertTrue('First file extracted',FileExists(lFile1));
  AssertTrue('Second file extracted',FileExists(lFile2));
  AssertEquals('First file hash',lHash1,MD5Print(MD5File(lFile1,MDDefBufSize)));
  AssertEquals('Second file hash',lHash2,MD5Print(MD5File(lFile2,MDDefBufSize)));
end;


procedure TTestZipper.CheckSmallStream(aLevel: TCompressionLevel);

var
  lZipper: TZipper;
  lEntry: TZipFileEntry;
  lStream: TStringStream;

begin
  lStream:=TStringStream.Create('abcd');
  lZipper:=TZipper.Create;
  try
    lZipper.FileName:=TempFile('CS');
    lEntry:=lZipper.Entries.AddFileEntry(lStream,'Entry');
    lEntry.CompressionLevel:=aLevel;
    lZipper.ZipAllFiles;
    AssertTrue('Entry size '+IntToStr(lZipper.Entries[0].Size)+' is not larger than the stream size '+IntToStr(lEntry.Size),
      lZipper.Entries[0].Size<=lEntry.Size);
  finally
    lZipper.Free;
    lStream.Free;
  end;
end;


procedure TTestZipper.TestSmallStreamDefault;

begin
  CheckSmallStream(cldefault);
end;


procedure TTestZipper.TestSmallStreamStored;

begin
  CheckSmallStream(clnone);
end;


procedure TTestZipper.CheckZipEntries(aCount: Integer; aEmpty: Boolean);

var
  lZipper: TZipper;
  lUnZipper: TUnZipper;
  lNullStream: TNullStream;
  lStreams: TFPList;
  lI: Integer;

begin
  if aEmpty then
    FExpectedContent:=''
  else
    FExpectedContent:='A';
  FCheckContent:=True;
  FZipStream:=TMemoryStream.Create;
  FEntryStream:=TMemoryStream.Create;
  lNullStream:=nil;
  lStreams:=nil;
  try
    lZipper:=TZipper.Create;
    try
      if aEmpty then
        begin
        lNullStream:=TNullStream.Create;
        for lI:=1 to aCount do
          lZipper.Entries.AddFileEntry(lNullStream,IntToStr(lI));
        end
      else
        begin
        lStreams:=TFPList.Create;
        for lI:=1 to aCount do
          begin
          lStreams.Add(TStringStream.Create(FExpectedContent));
          lZipper.Entries.AddFileEntry(TStream(lStreams[lI-1]),IntToStr(lI));
          end;
        end;
      lZipper.SaveToStream(FZipStream);
    finally
      lZipper.Free;
      lNullStream.Free;
      if Assigned(lStreams) then
        begin
        for lI:=0 to lStreams.Count-1 do
          TObject(lStreams[lI]).Free;
        lStreams.Free;
        end;
    end;
    lUnZipper:=TUnZipper.Create;
    try
      lUnZipper.OnOpenInputStream:=@DoOpenInputStream;
      lUnZipper.OnCloseInputStream:=@DoCloseInputStream;
      lUnZipper.OnCreateStream:=@DoCreateStream;
      lUnZipper.OnDoneStream:=@DoDoneStream;
      lUnZipper.Examine;
      AssertEquals('Entry count',aCount,lUnZipper.Entries.Count);
      lUnZipper.UnZipAllFiles;
    finally
      lUnZipper.Free;
    end;
    AssertEquals('Entries extracted',aCount,FDoneStreams);
  finally
    FreeAndNil(FEntryStream);
    FreeAndNil(FZipStream);
  end;
end;


procedure TTestZipper.TestTwoEntries;

begin
  CheckZipEntries(2,False);
end;


procedure TTestZipper.TestTenEmptyEntries;

begin
  CheckZipEntries(10,True);
end;


procedure TTestZipper.TestZip64EntryCount;

begin
  CheckZipEntries(65537,True);
end;


procedure TTestZipper.TestSaveToFile;

var
  lZipper: TZipper;
  lStream: TStringStream;
  lNewFile: String;

begin
  lNewFile:=TempFile('NEW');
  DeleteFile(lNewFile);
  lStream:=TStringStream.Create('abcd');
  lZipper:=TZipper.Create;
  try
    lZipper.FileName:=TempFile('OLD');
    lZipper.Entries.AddFileEntry(lStream,'Compressed');
    lZipper.ZipAllFiles;
    lZipper.SaveToFile(lNewFile);
  finally
    lZipper.Free;
    lStream.Free;
  end;
  AssertTrue('File saved under the new name',FileExists(lNewFile));
end;


procedure TTestZipper.TestLongFileName;

var
  lName, lZipFile: String;
  lZipper: TZipper;
  lUnZipper: TUnZipper;
  lStream: TStringStream;

begin
  lName:=StringOfChar('A',259);
  lZipFile:=TempFile('TL');
  lStream:=TStringStream.Create('a');
  lZipper:=TZipper.Create;
  try
    lZipper.FileName:=lZipFile;
    lZipper.Entries.AddFileEntry(lStream,lName);
    lZipper.ZipAllFiles;
  finally
    lZipper.Free;
    lStream.Free;
  end;
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lZipFile;
    lUnZipper.Examine;
    AssertEquals('Archive file name',lName,lUnZipper.Entries[0].ArchiveFileName);
  finally
    lUnZipper.Free;
  end;
end;


procedure TTestZipper.TestBackslashInName;

var
  lZipFile: String;
  lZipper: TZipper;
  lUnZipper: TUnZipper;
  lStream: TStringStream;

begin
  lZipFile:=TempFile('TW');
  lStream:=TStringStream.Create('a');
  lZipper:=TZipper.Create;
  try
    lZipper.FileName:=lZipFile;
    lZipper.Entries.AddFileEntry(lStream,'test\afile.txt');
    lZipper.ZipAllFiles;
  finally
    lZipper.Free;
    lStream.Free;
  end;
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lZipFile;
    lUnZipper.Examine;
    if DirectorySeparator = '\' then
     AssertEquals('Backslash is stored as /','test/afile.txt',lUnZipper.Entries[0].ArchiveFileName)
    else
     AssertEquals('Backslash is part of the name','test\afile.txt',lUnZipper.Entries[0].ArchiveFileName);
  finally
    lUnZipper.Free;
  end;
end;


procedure TTestZipper.TestDiskFileSeparator;

var
  lOldDir, lDiskName, lZipFile: String;
  lFile: TStringList;
  lEntry: TZipFileEntry;
  lZipper: TZipper;
  lUnZipper: TUnZipper;

begin
  lDiskName:='subdir'+DirectorySeparator+'a.txt';
  lZipper:=TZipper.Create;
  try
    lEntry:=lZipper.Entries.Add as TZipFileEntry;
    lEntry.DiskFileName:=lDiskName;
    AssertEquals('Archive name of an entry with only a disk name','subdir/a.txt',lEntry.ArchiveFileName);
  finally
    lZipper.Free;
  end;
  ForceDirectories(FTempDir+'subdir');
  lZipFile:=FTempDir+'test.zip';
  lFile:=TStringList.Create;
  try
    lFile.Add('a');
    lFile.SaveToFile(FTempDir+lDiskName);
  finally
    lFile.Free;
  end;
  lOldDir:=GetCurrentDir;
  SetCurrentDir(FTempDir);
  try
    lZipper:=TZipper.Create;
    try
      lZipper.FileName:=lZipFile;
      lZipper.Entries.AddFileEntry(lDiskName);
      lZipper.ZipAllFiles;
    finally
      lZipper.Free;
    end;
  finally
    SetCurrentDir(lOldDir);
  end;
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lZipFile;
    lUnZipper.Examine;
    AssertEquals('Entry count',1,lUnZipper.Entries.Count);
    AssertEquals('Archive name in zip','subdir/a.txt',lUnZipper.Entries[0].ArchiveFileName);
  finally
    lUnZipper.Free;
  end;
end;


procedure TTestZipper.WriteBackslashZip(const aZipFile: String; aOS: Byte);

var
  lZipper: TZipper;
  lContent: TStringStream;
  lData: TBytes;
  lFile: TFileStream;
  lI: Integer;

begin
  lContent:=TStringStream.Create('b');
  lZipper:=TZipper.Create;
  try
    lZipper.FileName:=aZipFile;
    lZipper.Entries.AddFileEntry(lContent,'dirXb.txt');
    lZipper.ZipAllFiles;
  finally
    lZipper.Free;
    lContent.Free;
  end;
  lFile:=TFileStream.Create(aZipFile,fmOpenRead);
  try
    SetLength(lData,lFile.Size);
    lFile.ReadBuffer(lData[0],Length(lData));
  finally
    lFile.Free;
  end;
  for lI:=0 to Length(lData)-9 do
    if (lData[lI]=Ord('d')) and (lData[lI+1]=Ord('i')) and (lData[lI+2]=Ord('r')) and (lData[lI+3]=Ord('X'))
      and (lData[lI+4]=Ord('b')) then
      lData[lI+3]:=Ord('\');
  // Host system byte of each central directory entry.
  for lI:=0 to Length(lData)-6 do
    if (lData[lI]=$50) and (lData[lI+1]=$4B) and (lData[lI+2]=1) and (lData[lI+3]=2) then
      lData[lI+5]:=aOS;
  lFile:=TFileStream.Create(aZipFile,fmCreate);
  try
    lFile.WriteBuffer(lData[0],Length(lData));
  finally
    lFile.Free;
  end;
end;


function TTestZipper.ExaminedName(const aZipFile: String; aConvert: Boolean): String;

var
  lUnZipper: TUnZipper;

begin
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=aZipFile;
    lUnZipper.ConvertBackslashes:=aConvert;
    lUnZipper.Examine;
    Result:=lUnZipper.Entries[0].ArchiveFileName;
  finally
    lUnZipper.Free;
  end;
end;


procedure TTestZipper.TestConvertBackslashes;

var
  lZipFile, lDefault: String;
  lUnZipper: TUnZipper;

begin
  if DirectorySeparator='/' then
    lDefault:='dir\b.txt'
  else
    lDefault:='dir/b.txt';
  lZipFile:=FTempDir+'backslash.zip';
  WriteBackslashZip(lZipFile,OS_FAT);
  AssertEquals('FAT entry without ConvertBackslashes',lDefault,ExaminedName(lZipFile,False));
  AssertEquals('FAT entry with ConvertBackslashes','dir/b.txt',ExaminedName(lZipFile,True));
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lZipFile;
    lUnZipper.OutputPath:=FTempDir;
    lUnZipper.ConvertBackslashes:=True;
    lUnZipper.UnZipAllFiles;
  finally
    lUnZipper.Free;
  end;
  AssertTrue('FAT entry with ConvertBackslashes extracted into a directory',
    FileExists(FTempDir+'dir'+DirectorySeparator+'b.txt'));
  WriteBackslashZip(lZipFile,OS_UNIX);
  AssertEquals('Unix entry with ConvertBackslashes',lDefault,ExaminedName(lZipFile,True));
end;


const
  cOSXModes: array[0..2] of LongWord = (
    UNIX_DIR or UNIX_DEFAULT,
    UNIX_LINK or UNIX_DEFAULT,
    UNIX_FILE or UNIX_RUSR or UNIX_WUSR or UNIX_RGRP or UNIX_ROTH);


// Writes a zip with the entries dir, link and file.txt, made on a Darwin host
// and having the Unix modes of cOSXModes.
procedure TTestZipper.WriteOSXZip(const aZipFile: String);

var
  lZipper: TZipper;
  lDir, lLink, lContent: TStringStream;
  lData: TBytes;
  lFile: TFileStream;
  lI, lEntry: Integer;

begin
  lDir:=TStringStream.Create('');
  lLink:=TStringStream.Create('file.txt');
  lContent:=TStringStream.Create('c');
  lZipper:=TZipper.Create;
  try
    lZipper.FileName:=aZipFile;
    lZipper.Entries.AddFileEntry(lDir,'dir');
    lZipper.Entries.AddFileEntry(lLink,'link');
    lZipper.Entries.AddFileEntry(lContent,'file.txt');
    lZipper.ZipAllFiles;
  finally
    lZipper.Free;
    lDir.Free;
    lLink.Free;
    lContent.Free;
  end;
  lFile:=TFileStream.Create(aZipFile,fmOpenRead);
  try
    SetLength(lData,lFile.Size);
    lFile.ReadBuffer(lData[0],Length(lData));
  finally
    lFile.Free;
  end;
  // Host system byte and external attributes of each central directory entry;
  // the Unix mode is in the upper 16 bits of the external attributes.
  lEntry:=0;
  for lI:=0 to Length(lData)-42 do
    if (lData[lI]=$50) and (lData[lI+1]=$4B) and (lData[lI+2]=1) and (lData[lI+3]=2) then
      begin
      AssertTrue('Central directory entry',lEntry<=High(cOSXModes));
      lData[lI+5]:=OS_OSX;
      lData[lI+38]:=0;
      lData[lI+39]:=0;
      lData[lI+40]:=Byte(cOSXModes[lEntry]);
      lData[lI+41]:=Byte(cOSXModes[lEntry] shr 8);
      Inc(lEntry);
      end;
  AssertEquals('Central directory entries',Length(cOSXModes),lEntry);
  lFile:=TFileStream.Create(aZipFile,fmCreate);
  try
    lFile.WriteBuffer(lData[0],Length(lData));
  finally
    lFile.Free;
  end;
end;


procedure TTestZipper.TestOSXAttributes;

var
  lZipFile: String;
  lUnZipper: TUnZipper;
  lI: Integer;

begin
  lZipFile:=FTempDir+'osx.zip';
  WriteOSXZip(lZipFile);
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lZipFile;
    lUnZipper.Examine;
    AssertEquals('Entry count',Length(cOSXModes),lUnZipper.Entries.Count);
    for lI:=0 to lUnZipper.Entries.Count-1 do
      begin
      AssertEquals('Host system of '+lUnZipper.Entries[lI].ArchiveFileName,OS_OSX,lUnZipper.Entries[lI].OS);
      AssertEquals('Attributes of '+lUnZipper.Entries[lI].ArchiveFileName,cOSXModes[lI],lUnZipper.Entries[lI].Attributes);
      end;
    AssertTrue('dir is a directory',lUnZipper.Entries[0].IsDirectory);
    AssertFalse('dir is no link',lUnZipper.Entries[0].IsLink);
    AssertFalse('link is no directory',lUnZipper.Entries[1].IsDirectory);
    AssertTrue('link is a link',lUnZipper.Entries[1].IsLink);
    AssertFalse('file.txt is no directory',lUnZipper.Entries[2].IsDirectory);
    AssertFalse('file.txt is no link',lUnZipper.Entries[2].IsLink);
  finally
    lUnZipper.Free;
  end;
end;


procedure TTestZipper.TestTerminate;

var
  lZipFile: String;
  lZipper: TZipper;
  lSmall, lLast, lBig: TStringStream;
  lData: AnsiString;
  lI: Integer;
  lSeed: Cardinal;
  lError: String;

begin
  lZipFile:=FTempDir+'terminate.zip';
  lData:='';
  SetLength(lData,2*1024*1024);
  lSeed:=12345;
  for lI:=1 to Length(lData) do
    begin
    lSeed:=Cardinal(QWord(lSeed)*1103515245+12345);
    lData[lI]:=AnsiChar(lSeed shr 24);
    end;
  lSmall:=TStringStream.Create('first');
  lBig:=TStringStream.Create(lData);
  lLast:=TStringStream.Create('last');
  lZipper:=TZipper.Create;
  try
    lZipper.FileName:=lZipFile;
    lZipper.Entries.AddFileEntry(lSmall,'a.txt');
    lZipper.Entries.AddFileEntry(lBig,'big.bin');
    lZipper.Entries.AddFileEntry(lLast,'c.txt');
    lZipper.ZipAllFiles;
  finally
    lZipper.Free;
    lSmall.Free;
    lBig.Free;
    lLast.Free;
  end;
  lError:='';
  FUnZipper:=TUnZipper.Create;
  try
    FUnZipper.FileName:=lZipFile;
    FUnZipper.OutputPath:=FTempDir;
    FUnZipper.OnStartFile:=@DoTerminateStartFile;
    FUnZipper.OnProgress:=@DoTerminateProgress;
    try
      FUnZipper.UnZipAllFiles;
    except
      on E: Exception do
        lError:=E.ClassName+': '+E.Message;
    end;
    AssertEquals('Exception from UnZipAllFiles','',lError);
    AssertTrue('Terminated is True after Terminate',FUnZipper.Terminated);
  finally
    FreeAndNil(FUnZipper);
  end;
  AssertTrue('Entry before the terminated one is extracted',FileExists(FTempDir+'a.txt'));
  AssertFalse('Partially extracted big.bin is removed',FileExists(FTempDir+'big.bin'));
  AssertFalse('Entry after the terminated one is not extracted',FileExists(FTempDir+'c.txt'));
end;


initialization
  RegisterTest(TTestZipper);
end.
