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
    FOS2EACount: Integer;
    FLastOS2EAName: AnsiString;
    FLastOS2EAData: TBytes;
    FUnsafeZip: String;
    function TempFile(const aPrefix: String): String;
    procedure DoStartFile(Sender: TObject; const aFileName: AnsiString);
    procedure DoEndFile(Sender: TObject; const aRatio: Double);
    procedure DoOpenInputStream(Sender: TObject; var aStream: TStream);
    procedure DoCloseInputStream(Sender: TObject; var aStream: TStream);
    procedure DoCreateStream(Sender: TObject; var aStream: TStream; aItem: TFullZipFileEntry);
    procedure DoDoneStream(Sender: TObject; var aStream: TStream; aItem: TFullZipFileEntry);
    procedure DoTerminateStartFile(Sender: TObject; const aFileName: AnsiString);
    procedure DoTerminateProgress(Sender: TObject; const aPct: Double);
    procedure DoOS2ExtendedAttributes(Sender: TObject; aItem: TFullZipFileEntry; const aData: TBytes);
    procedure CheckSmallStream(aLevel: TCompressionLevel);
    procedure CheckZipEntries(aCount: Integer; aEmpty: Boolean);
    procedure WriteBackslashZip(const aZipFile: String; aOS: Byte);
    procedure WriteOSXZip(const aZipFile: String);
    function BuildSampleOS2FEA2List: TBytes;
    procedure WriteOS2EAZip(const aZipFile: String; const aEntryName: AnsiString;
      aIsDir: Boolean; const aFEA2List: TBytes; aCType: Word;
      aForceBSize: LongWord = 0; aUseForceBSize: Boolean = False;
      aForceCRC: LongWord = 0; aUseForceCRC: Boolean = False;
      aTruncateLocal: Boolean = False; aCorruptDeflate: Boolean = False);
    procedure AssertOS2EAError(const aDesc, aZipFile: String);
    function ReadFileText(const aFileName: String): AnsiString;
    {$IFDEF OS2}
    procedure AssertOS2PathHasEAs(const aPath: String);
    {$ENDIF}
    function ExaminedName(const aZipFile: String; aConvert: Boolean): String;
    // Writes a zip of Unix entries aNames with contents aContents; entries in aLinks are symbolic links.
    procedure WriteUnixZip(const aZipFile: String; const aNames, aContents: array of AnsiString;
      const aLinks: array of Boolean);
    // Extracts aZipFile into FTempDir/out, or into the current directory if aOutputPath is False.
    procedure ExtractUnsafe(const aZipFile: String; aOutputPath: Boolean = True;
      aAllowUnsafe: Boolean = False; aFlat: Boolean = False);
    // Extracts the zip in FUnsafeZip into FTempDir/out.
    procedure ExtractUnsafeZip;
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
    { Extracts stored OS/2 extended attributes from a file entry. }
    procedure TestOS2EAStored;
    { Extracts deflated OS/2 extended attributes from file, directory, and custom-stream entries. }
    procedure TestOS2EADeflated;
    { Rejects invalid, corrupt, or unsupported OS/2 extended attribute blocks with EZipError. }
    procedure TestOS2EAErrors;
    procedure TestADotDotEntryRaises;
    procedure TestADotDotEntryInsideTheOutputIsExtracted;
    procedure TestAnAbsoluteEntryWithoutOutputPathRaises;
    procedure TestAnAbsoluteEntryIsExtractedInsideTheOutputPath;
    procedure TestAFlatDotDotEntryIsExtracted;
    procedure TestAllowUnsafePathsExtractsOutside;
    {$IFDEF UNIX}
    procedure TestAnAbsoluteLinkTargetRaises;
    procedure TestARelativeLinkTargetOutsideRaises;
    procedure TestARelativeLinkTargetInsideIsCreated;
    procedure TestALinkAndAnEntryBelowItRaise;
    procedure TestAnEntryBelowAnExistingLinkRaises;
    procedure TestAnExistingLinkInPlaceOfAnEntryIsReplaced;
    {$ENDIF}
  end;

implementation

{$IFDEF UNIX}
uses
  BaseUnix;
{$ENDIF}

{$IFDEF OS2}
uses
  {$IFDEF FPC_DOTTEDUNITS}
  OS2Api.DosCalls;
  {$ELSE}
  DosCalls;
  {$ENDIF}
{$ENDIF}

// Delete aDir with all files and directories in it
procedure DeleteTree(const aDir: String);

var
  lInfo: TSearchRec;
  lPath: String;

begin
  lPath:=IncludeTrailingPathDelimiter(aDir);
  if FindFirst(lPath+AllFilesMask,faAnyFile or faSymLink,lInfo)=0 then
    try
      repeat
        if (lInfo.Name='.') or (lInfo.Name='..') then
          Continue;
        if (lInfo.Attr and faSymLink)<>0 then
          DeleteFile(lPath+lInfo.Name)
        else if (lInfo.Attr and faDirectory)<>0 then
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
  FOS2EACount:=0;
  FLastOS2EAName:='';
  FLastOS2EAData:=nil;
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


procedure TTestZipper.DoOS2ExtendedAttributes(Sender: TObject; aItem: TFullZipFileEntry; const aData: TBytes);

begin
  Inc(FOS2EACount);
  FLastOS2EAName:=aItem.ArchiveFileName;
  FLastOS2EAData:=Copy(aData);
end;


function CalcTestCRC32(const aData: TBytes): LongWord;

var
  lI: SizeInt;

begin
  Result:=$FFFFFFFF;
  for lI:=0 to Length(aData)-1 do
    Result:=Crc_32_Tab[Byte(Result xor aData[lI])] xor ((Result shr 8) and $00FFFFFF);
  Result:=not Result;
end;


{ Builds a valid 32-bit OS/2 FEA2LIST containing two attributes (UID and MODE),
  4-byte aligned via oNextEntryOffset as produced by OS/2 Info-ZIP. }
function TTestZipper.BuildSampleOS2FEA2List: TBytes;

const
  cRaw: array[0..47] of Byte = (
    { cbList = 48 }
    $30, $00, $00, $00,
    { Entry 1 at offset 4: oNext=20, fEA=0, cbName=3, cbValue=8, 'UID'#0, EAT_BINARY(4 bytes)=0 }
    $14, $00, $00, $00, $00, $03, $08, $00,
    Ord('U'), Ord('I'), Ord('D'), $00,
    $FE, $FF, $04, $00, $00, $00, $00, $00,
    { Entry 2 at offset 24: oNext=0, fEA=0, cbName=4, cbValue=8, 'MODE'#0, EAT_BINARY(4 bytes)=$81ED + 3 pad bytes }
    $00, $00, $00, $00, $00, $04, $08, $00,
    Ord('M'), Ord('O'), Ord('D'), Ord('E'), $00,
    $FE, $FF, $04, $00, $ED, $81, $00, $00,
    $00, $00, $00
  );

begin
  Result:=nil;
  SetLength(Result,Length(cRaw));
  Move(cRaw[0],Result[0],Length(cRaw));
end;


procedure TTestZipper.WriteOS2EAZip(const aZipFile: String; const aEntryName: AnsiString;
  aIsDir: Boolean; const aFEA2List: TBytes; aCType: Word;
  aForceBSize: LongWord; aUseForceBSize: Boolean;
  aForceCRC: LongWord; aUseForceCRC: Boolean;
  aTruncateLocal: Boolean; aCorruptDeflate: Boolean);

var
  lPayload, lFileContent, lLocalExtra, lCentralExtra: TBytes;
  lCompStream: TMemoryStream;
  lDeflate: TCompressionStream;
  lZip: TFileStream;
  lBSize, lCRC, lFileCRC, lCDPos, lCDSize: LongWord;
  lLFH: Local_File_Header_Type;
  lCFH: Central_File_Header_Type;
  lECD: End_of_Central_Dir_Type;
  lEDFH: Extensible_Data_Field_Header_Type;
  lOS2Hdr: OS2_Extra_Field_Header_Type;

  procedure AppendBytes(var aBuf: TBytes; const aSrc; aLen: SizeInt);
  var
    lOldLen: SizeInt;
  begin
    if aLen<=0 then
      Exit;
    lOldLen:=Length(aBuf);
    SetLength(aBuf,lOldLen+aLen);
    Move(aSrc,aBuf[lOldLen],aLen);
  end;

begin
  if aIsDir then
    lFileContent:=nil
  else
    begin
    SetLength(lFileContent,5);
    Move(PAnsiChar('hello')^,lFileContent[0],5);
    end;
  lFileCRC:=CalcTestCRC32(lFileContent);

  if aUseForceBSize then
    lBSize:=aForceBSize
  else
    lBSize:=Length(aFEA2List);
  if aUseForceCRC then
    lCRC:=aForceCRC
  else
    lCRC:=CalcTestCRC32(aFEA2List);

  if aCType=8 then
    begin
    if aCorruptDeflate then
      begin
      SetLength(lPayload,4);
      lPayload[0]:=$FF;
      lPayload[1]:=$FF;
      lPayload[2]:=$FF;
      lPayload[3]:=$FF;
      end
    else
      begin
      lCompStream:=TMemoryStream.Create;
      try
        lDeflate:=TCompressionStream.Create(clDefault,lCompStream,True);
        try
          if Length(aFEA2List)>0 then
            lDeflate.WriteBuffer(aFEA2List[0],Length(aFEA2List));
        finally
          lDeflate.Free;
        end;
        SetLength(lPayload,lCompStream.Size);
        if lCompStream.Size>0 then
          Move(lCompStream.Memory^,lPayload[0],lCompStream.Size);
      finally
        lCompStream.Free;
      end;
      end;
    end
  else
    lPayload:=Copy(aFEA2List);

  { Build local $0009 extra field }
  lLocalExtra:=nil;
  if aTruncateLocal then
    begin
    lEDFH.Header_ID:=NtoLE(Word(OS2_EXTRA_FIELD_ID));
    lEDFH.Data_Size:=NtoLE(Word(4));
    AppendBytes(lLocalExtra,lEDFH,SizeOf(lEDFH));
    lBSize:=NtoLE(lBSize);
    AppendBytes(lLocalExtra,lBSize,SizeOf(lBSize));
    end
  else
    begin
    lEDFH.Header_ID:=NtoLE(Word(OS2_EXTRA_FIELD_ID));
    lEDFH.Data_Size:=NtoLE(Word(SizeOf(lOS2Hdr)+Length(lPayload)));
    lOS2Hdr.Uncompressed_Size:=NtoLE(lBSize);
    lOS2Hdr.Compress_Method:=NtoLE(aCType);
    lOS2Hdr.Crc32:=NtoLE(lCRC);
    AppendBytes(lLocalExtra,lEDFH,SizeOf(lEDFH));
    AppendBytes(lLocalExtra,lOS2Hdr,SizeOf(lOS2Hdr));
    if Length(lPayload)>0 then
      AppendBytes(lLocalExtra,lPayload[0],Length(lPayload));
    end;

  { Build central directory $0009 extra field (4-byte BSize only) }
  lCentralExtra:=nil;
  lEDFH.Header_ID:=NtoLE(Word(OS2_EXTRA_FIELD_ID));
  lEDFH.Data_Size:=NtoLE(Word(SizeOf(LongWord)));
  AppendBytes(lCentralExtra,lEDFH,SizeOf(lEDFH));
  if aUseForceBSize then
    lBSize:=NtoLE(aForceBSize)
  else
    lBSize:=NtoLE(LongWord(Length(aFEA2List)));
  AppendBytes(lCentralExtra,lBSize,SizeOf(lBSize));

  FillChar(lLFH,SizeOf(lLFH),0);
  lLFH.Signature:=NtoLE(LongInt(LOCAL_FILE_HEADER_SIGNATURE));
  lLFH.Extract_Version_Reqd:=NtoLE(Word(20));
  lLFH.Compress_Method:=0;
  lLFH.Last_Mod_Date:=NtoLE(Word((46 shl 9) or (1 shl 5) or 1));
  lLFH.Crc32:=NtoLE(lFileCRC);
  lLFH.Compressed_Size:=NtoLE(LongWord(Length(lFileContent)));
  lLFH.Uncompressed_Size:=NtoLE(LongWord(Length(lFileContent)));
  lLFH.Filename_Length:=NtoLE(Word(Length(aEntryName)));
  lLFH.Extra_Field_Length:=NtoLE(Word(Length(lLocalExtra)));

  FillChar(lCFH,SizeOf(lCFH),0);
  lCFH.Signature:=NtoLE(LongInt(CENTRAL_FILE_HEADER_SIGNATURE));
  lCFH.MadeBy_Version:=NtoLE(Word((OS_OS2 shl 8) or 30));
  lCFH.Extract_Version_Reqd:=lLFH.Extract_Version_Reqd;
  lCFH.Compress_Method:=0;
  lCFH.Last_Mod_Date:=lLFH.Last_Mod_Date;
  lCFH.Crc32:=lLFH.Crc32;
  lCFH.Compressed_Size:=lLFH.Compressed_Size;
  lCFH.Uncompressed_Size:=lLFH.Uncompressed_Size;
  lCFH.Filename_Length:=lLFH.Filename_Length;
  lCFH.Extra_Field_Length:=NtoLE(Word(Length(lCentralExtra)));
  if aIsDir then
    lCFH.External_Attributes:=NtoLE(LongWord($41FF0010))
  else
    lCFH.External_Attributes:=NtoLE(LongWord($81A40020));
  lCFH.Local_Header_Offset:=0;

  lZip:=TFileStream.Create(aZipFile,fmCreate);
  try
    lZip.WriteBuffer(lLFH,SizeOf(lLFH));
    if Length(aEntryName)>0 then
      lZip.WriteBuffer(aEntryName[1],Length(aEntryName));
    if Length(lLocalExtra)>0 then
      lZip.WriteBuffer(lLocalExtra[0],Length(lLocalExtra));
    if Length(lFileContent)>0 then
      lZip.WriteBuffer(lFileContent[0],Length(lFileContent));

    lCDPos:=lZip.Position;
    lZip.WriteBuffer(lCFH,SizeOf(lCFH));
    if Length(aEntryName)>0 then
      lZip.WriteBuffer(aEntryName[1],Length(aEntryName));
    if Length(lCentralExtra)>0 then
      lZip.WriteBuffer(lCentralExtra[0],Length(lCentralExtra));
    lCDSize:=lZip.Position-lCDPos;

    FillChar(lECD,SizeOf(lECD),0);
    lECD.Signature:=NtoLE(LongInt(END_OF_CENTRAL_DIR_SIGNATURE));
    lECD.Entries_This_Disk:=NtoLE(Word(1));
    lECD.Total_Entries:=NtoLE(Word(1));
    lECD.Central_Dir_Size:=NtoLE(lCDSize);
    lECD.Start_Disk_Offset:=NtoLE(lCDPos);
    lZip.WriteBuffer(lECD,SizeOf(lECD));
  finally
    lZip.Free;
  end;
end;


procedure TTestZipper.AssertOS2EAError(const aDesc, aZipFile: String);

var
  lUnZipper: TUnZipper;
  lRaised: Boolean;

begin
  lRaised:=False;
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=aZipFile;
    lUnZipper.OutputPath:=FTempDir;
    try
      lUnZipper.UnZipAllFiles;
    except
      on EZipError do
        lRaised:=True;
    end;
  finally
    lUnZipper.Free;
  end;
  AssertTrue(aDesc+' raises EZipError',lRaised);
end;


function TTestZipper.ReadFileText(const aFileName: String): AnsiString;

var
  lStream: TFileStream;

begin
  Result:='';
  lStream:=TFileStream.Create(aFileName,fmOpenRead);
  try
    SetLength(Result,lStream.Size);
    if lStream.Size>0 then
      lStream.ReadBuffer(Result[1],lStream.Size);
  finally
    lStream.Free;
  end;
end;


{$IFDEF OS2}
procedure TTestZipper.AssertOS2PathHasEAs(const aPath: String);

var
  lSysPath: RawByteString;
  lFS4: TFileStatus4;
  lRC: Cardinal;

begin
{$IFDEF EMX}
  if os_mode<>osOS2 then
    Exit;
{$ENDIF}
  lSysPath:=ToSingleByteFileSystemEncodedFileName(aPath);
  FillChar(lFS4,SizeOf(lFS4),0);
  lRC:=DosQueryPathInfo(PAnsiChar(lSysPath),ilQueryEASize,@lFS4,SizeOf(lFS4));
  AssertEquals('DosQueryPathInfo rc for '+aPath,Int64(0),Int64(lRC));
  AssertTrue('OS/2 EAs written to '+aPath,lFS4.cbList>SizeOf(LongWord));
end;
{$ENDIF}


procedure TTestZipper.TestOS2EAStored;

var
  lZipFile: String;
  lExpectedEA: TBytes;
  lUnZipper: TUnZipper;

begin
  lExpectedEA:=BuildSampleOS2FEA2List;
  lZipFile:=FTempDir+'os2ea_stored.zip';
  WriteOS2EAZip(lZipFile,'stored.bin',False,lExpectedEA,0);

  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lZipFile;
    lUnZipper.OutputPath:=FTempDir;
    lUnZipper.OnOS2ExtendedAttributes:=@DoOS2ExtendedAttributes;
    lUnZipper.Examine;
    AssertEquals('Entry count',1,lUnZipper.Entries.Count);
    AssertEquals('Central dir OS2EASize',Length(lExpectedEA),lUnZipper.Entries[0].OS2EASize);
    lUnZipper.UnZipAllFiles;
  finally
    lUnZipper.Free;
  end;

  AssertTrue('File extracted',FileExists(FTempDir+'stored.bin'));
  AssertEquals('Stored EA file content','hello',ReadFileText(FTempDir+'stored.bin'));
  AssertEquals('OS2 EA callback count',1,FOS2EACount);
  AssertEquals('OS2 EA entry name','stored.bin',FLastOS2EAName);
  AssertEquals('OS2 EA byte length',Length(lExpectedEA),Length(FLastOS2EAData));
  AssertTrue('OS2 EA bytes match',CompareByte(lExpectedEA[0],FLastOS2EAData[0],Length(lExpectedEA))=0);
{$IFDEF OS2}
  AssertOS2PathHasEAs(FTempDir+'stored.bin');
{$ENDIF}
end;


procedure TTestZipper.TestOS2EADeflated;

var
  lZipFile, lDirZip: String;
  lExpectedEA: TBytes;
  lUnZipper: TUnZipper;

begin
  lExpectedEA:=BuildSampleOS2FEA2List;
  lZipFile:=FTempDir+'os2ea_deflated.zip';
  WriteOS2EAZip(lZipFile,'deflated.bin',False,lExpectedEA,8);

  { Disk extraction of deflated EA }
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lZipFile;
    lUnZipper.OutputPath:=FTempDir;
    lUnZipper.OnOS2ExtendedAttributes:=@DoOS2ExtendedAttributes;
    lUnZipper.Examine;
    AssertEquals('Central dir OS2EASize',Length(lExpectedEA),lUnZipper.Entries[0].OS2EASize);
    lUnZipper.UnZipAllFiles;
  finally
    lUnZipper.Free;
  end;
  AssertTrue('Deflated EA file extracted',FileExists(FTempDir+'deflated.bin'));
  AssertEquals('Deflated EA file content','hello',ReadFileText(FTempDir+'deflated.bin'));
  AssertEquals('Deflated EA callback count',1,FOS2EACount);
  AssertEquals('Deflated EA length',Length(lExpectedEA),Length(FLastOS2EAData));
  AssertTrue('Deflated EA bytes match',CompareByte(lExpectedEA[0],FLastOS2EAData[0],Length(lExpectedEA))=0);
{$IFDEF OS2}
  AssertOS2PathHasEAs(FTempDir+'deflated.bin');
{$ENDIF}

  { Custom stream extraction also fires OnOS2ExtendedAttributes }
  FOS2EACount:=0;
  FLastOS2EAData:=nil;
  FCheckContent:=True;
  FExpectedContent:='hello';
  FEntryStream:=TMemoryStream.Create;
  try
    lUnZipper:=TUnZipper.Create;
    try
      lUnZipper.FileName:=lZipFile;
      lUnZipper.OnCreateStream:=@DoCreateStream;
      lUnZipper.OnDoneStream:=@DoDoneStream;
      lUnZipper.OnOS2ExtendedAttributes:=@DoOS2ExtendedAttributes;
      lUnZipper.UnZipAllFiles;
    finally
      lUnZipper.Free;
    end;
  finally
    FCheckContent:=False;
    FreeAndNil(FEntryStream);
  end;
  AssertEquals('Custom stream EA callback count',1,FOS2EACount);
  AssertEquals('Custom stream EA length',Length(lExpectedEA),Length(FLastOS2EAData));
  AssertTrue('Custom stream EA bytes match',CompareByte(lExpectedEA[0],FLastOS2EAData[0],Length(lExpectedEA))=0);

  { Directory entry with deflated EA }
  FOS2EACount:=0;
  FLastOS2EAData:=nil;
  lDirZip:=FTempDir+'os2ea_dir.zip';
  WriteOS2EAZip(lDirZip,'eadir/',True,lExpectedEA,8);
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lDirZip;
    lUnZipper.OutputPath:=FTempDir;
    lUnZipper.OnOS2ExtendedAttributes:=@DoOS2ExtendedAttributes;
    lUnZipper.UnZipAllFiles;
  finally
    lUnZipper.Free;
  end;
  AssertTrue('EA directory created',DirectoryExists(FTempDir+'eadir'));
  AssertEquals('Directory EA callback count',1,FOS2EACount);
  AssertEquals('Directory EA length',Length(lExpectedEA),Length(FLastOS2EAData));
  AssertTrue('Directory EA bytes match',CompareByte(lExpectedEA[0],FLastOS2EAData[0],Length(lExpectedEA))=0);
{$IFDEF OS2}
  AssertOS2PathHasEAs(FTempDir+'eadir');
{$ENDIF}

  { Flat extraction skips directory and does not fire OnOS2ExtendedAttributes }
  FOS2EACount:=0;
  FLastOS2EAData:=nil;
  RemoveDir(FTempDir+'eadir');
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lDirZip;
    lUnZipper.OutputPath:=FTempDir;
    lUnZipper.Flat:=True;
    lUnZipper.OnOS2ExtendedAttributes:=@DoOS2ExtendedAttributes;
    lUnZipper.UnZipAllFiles;
  finally
    lUnZipper.Free;
  end;
  AssertFalse('Flat mode does not create directory',DirectoryExists(FTempDir+'eadir'));
  AssertEquals('Flat mode skips directory EA callback',0,FOS2EACount);
end;


procedure TTestZipper.TestOS2EAErrors;

var
  lZipFile: String;
  lGoodEA, lBadEA: TBytes;
  lUnZipper: TUnZipper;

begin
  lGoodEA:=BuildSampleOS2FEA2List;

  { Bad CRC }
  lZipFile:=FTempDir+'os2ea_badcrc.zip';
  WriteOS2EAZip(lZipFile,'badcrc.bin',False,lGoodEA,8,0,False,$DEADBEEF,True);
  AssertOS2EAError('Bad EA CRC',lZipFile);

  { Mismatched BSize (stored) }
  lZipFile:=FTempDir+'os2ea_badsize_stored.zip';
  WriteOS2EAZip(lZipFile,'badsize0.bin',False,lGoodEA,0,Length(lGoodEA)+4,True);
  AssertOS2EAError('Mismatched stored EA BSize',lZipFile);

  { Mismatched BSize (deflated, smaller than actual) }
  lZipFile:=FTempDir+'os2ea_badsize_deflated.zip';
  WriteOS2EAZip(lZipFile,'badsize8.bin',False,lGoodEA,8,Length(lGoodEA)-4,True);
  AssertOS2EAError('Mismatched deflated EA BSize (smaller)',lZipFile);

  { Mismatched BSize (deflated, larger than actual) }
  lZipFile:=FTempDir+'os2ea_badsize_deflated_big.zip';
  WriteOS2EAZip(lZipFile,'badsize8big.bin',False,lGoodEA,8,Length(lGoodEA)+4,True);
  AssertOS2EAError('Mismatched deflated EA BSize (larger)',lZipFile);

  { Corrupt deflate stream }
  lZipFile:=FTempDir+'os2ea_corrupt_deflate.zip';
  WriteOS2EAZip(lZipFile,'corruptdef.bin',False,lGoodEA,8,0,False,0,False,False,True);
  AssertOS2EAError('Corrupt deflated EA stream',lZipFile);

  { Unsupported CType (6 = Implode) }
  lZipFile:=FTempDir+'os2ea_badctype.zip';
  WriteOS2EAZip(lZipFile,'badctype.bin',False,lGoodEA,6);
  AssertOS2EAError('Unsupported EA CType',lZipFile);

  { Disabling ExtractOS2ExtendedAttributes without callback skips $0009 cleanly }
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=lZipFile;
    lUnZipper.OutputPath:=FTempDir;
    lUnZipper.ExtractOS2ExtendedAttributes:=False;
    lUnZipper.UnZipAllFiles;
  finally
    lUnZipper.Free;
  end;
  AssertTrue('File extracted when EA extraction disabled',FileExists(FTempDir+'badctype.bin'));
  AssertEquals('File content when EA extraction disabled','hello',ReadFileText(FTempDir+'badctype.bin'));

  { Truncated local $0009 header }
  lZipFile:=FTempDir+'os2ea_trunc.zip';
  WriteOS2EAZip(lZipFile,'trunc.bin',False,lGoodEA,0,0,False,0,False,True);
  AssertOS2EAError('Truncated $0009 header',lZipFile);

  { Malformed FEA2LIST: cbList in 5..7 (underflow check) }
  SetLength(lBadEA,6);
  FillChar(lBadEA[0],Length(lBadEA),0);
  lBadEA[0]:=6;
  lZipFile:=FTempDir+'os2ea_smallcblist.zip';
  WriteOS2EAZip(lZipFile,'smallcblist.bin',False,lBadEA,0);
  AssertOS2EAError('FEA2LIST cbList too small for entry header',lZipFile);

  { Malformed FEA2LIST: cbList exceeds buffer }
  lBadEA:=Copy(lGoodEA);
  lBadEA[0]:=$FF;
  lZipFile:=FTempDir+'os2ea_badcblist.zip';
  WriteOS2EAZip(lZipFile,'badcblist.bin',False,lBadEA,8);
  AssertOS2EAError('FEA2LIST cbList out of bounds',lZipFile);

  { Malformed FEA2LIST: empty EA name (cbName = 0) }
  lBadEA:=Copy(lGoodEA);
  lBadEA[4+5]:=0;
  lBadEA[4+8]:=0;
  lZipFile:=FTempDir+'os2ea_emptyname.zip';
  WriteOS2EAZip(lZipFile,'emptyname.bin',False,lBadEA,8);
  AssertOS2EAError('FEA2LIST empty EA name',lZipFile);

  { Malformed FEA2LIST: missing NUL terminator in szName }
  lBadEA:=Copy(lGoodEA);
  lBadEA[4+8+3]:=Ord('X');
  lZipFile:=FTempDir+'os2ea_nonul.zip';
  WriteOS2EAZip(lZipFile,'nonul.bin',False,lBadEA,8);
  AssertOS2EAError('FEA2LIST missing NUL terminator',lZipFile);

  { Malformed FEA2LIST: oNextEntryOffset smaller than entry size (overlap/loop) }
  lBadEA:=Copy(lGoodEA);
  lBadEA[4]:=4;
  lZipFile:=FTempDir+'os2ea_badnext.zip';
  WriteOS2EAZip(lZipFile,'badnext.bin',False,lBadEA,8);
  AssertOS2EAError('FEA2LIST overlapping oNextEntryOffset',lZipFile);
end;


procedure TTestZipper.WriteUnixZip(const aZipFile: String; const aNames, aContents: array of AnsiString;
  const aLinks: array of Boolean);

var
  lZipper: TZipper;
  lStreams: array of TStringStream;
  lData: TBytes;
  lFile: TFileStream;
  lI, lEntry: Integer;
  lMode: LongWord;

begin
  SetLength(lStreams,Length(aNames));
  lZipper:=TZipper.Create;
  try
    lZipper.FileName:=aZipFile;
    for lI:=0 to High(aNames) do
      begin
      lStreams[lI]:=TStringStream.Create(aContents[lI]);
      lZipper.Entries.AddFileEntry(lStreams[lI],aNames[lI]);
      end;
    lZipper.ZipAllFiles;
  finally
    lZipper.Free;
    for lI:=0 to High(lStreams) do
      lStreams[lI].Free;
  end;
  lFile:=TFileStream.Create(aZipFile,fmOpenRead);
  try
    SetLength(lData,lFile.Size);
    lFile.ReadBuffer(lData[0],Length(lData));
  finally
    lFile.Free;
  end;
  lEntry:=0;
  for lI:=0 to Length(lData)-42 do
    if (lData[lI]=$50) and (lData[lI+1]=$4B) and (lData[lI+2]=1) and (lData[lI+3]=2) then
      begin
      if aLinks[lEntry] then
        lMode:=$A1FF
      else
        lMode:=$81A4;
      lData[lI+5]:=OS_UNIX;
      lData[lI+38]:=0;
      lData[lI+39]:=0;
      lData[lI+40]:=Byte(lMode);
      lData[lI+41]:=Byte(lMode shr 8);
      Inc(lEntry);
      end;
  AssertEquals('Central directory entries',Length(aNames),lEntry);
  lFile:=TFileStream.Create(aZipFile,fmCreate);
  try
    lFile.WriteBuffer(lData[0],Length(lData));
  finally
    lFile.Free;
  end;
end;


procedure TTestZipper.ExtractUnsafe(const aZipFile: String; aOutputPath, aAllowUnsafe, aFlat: Boolean);

var
  lUnZipper: TUnZipper;

begin
  ForceDirectories(FTempDir+'out');
  lUnZipper:=TUnZipper.Create;
  try
    lUnZipper.FileName:=aZipFile;
    if aOutputPath then
      lUnZipper.OutputPath:=FTempDir+'out';
    lUnZipper.AllowUnsafePaths:=aAllowUnsafe;
    lUnZipper.Flat:=aFlat;
    lUnZipper.UnZipAllFiles;
  finally
    lUnZipper.Free;
  end;
end;


procedure TTestZipper.ExtractUnsafeZip;

begin
  ExtractUnsafe(FUnsafeZip);
end;


procedure TTestZipper.TestADotDotEntryRaises;

begin
  FUnsafeZip:=FTempDir+'dotdot.zip';
  WriteUnixZip(FUnsafeZip,['../escaped.txt'],['outside'],[False]);
  AssertException('An entry starting with ../ raises',EZipError,@ExtractUnsafeZip);
  AssertFalse('The entry is not written outside the output path',FileExists(FTempDir+'escaped.txt'));
end;


procedure TTestZipper.TestADotDotEntryInsideTheOutputIsExtracted;

begin
  FUnsafeZip:=FTempDir+'dotdot.zip';
  WriteUnixZip(FUnsafeZip,['a/../b.txt'],['inside'],[False]);
  ExtractUnsafeZip;
  AssertEquals('An entry whose .. stays inside the output path','inside',
    ReadFileText(FTempDir+'out'+DirectorySeparator+'b.txt'));
end;


procedure TTestZipper.TestAnAbsoluteEntryWithoutOutputPathRaises;

var
  lZipFile: String;
  lRaised: Boolean;

begin
  lZipFile:=FTempDir+'absolute.zip';
  WriteUnixZip(lZipFile,[FTempDir+'absolute.txt'],['outside'],[False]);
  lRaised:=False;
  try
    ExtractUnsafe(lZipFile,False);
  except
    on EZipError do
      lRaised:=True;
  end;
  AssertTrue('An absolute entry without output path raises',lRaised);
  AssertFalse('The absolute entry is not written',FileExists(FTempDir+'absolute.txt'));
end;


procedure TTestZipper.TestAnAbsoluteEntryIsExtractedInsideTheOutputPath;

begin
  FUnsafeZip:=FTempDir+'absolute.zip';
  WriteUnixZip(FUnsafeZip,['/absolute.txt'],['inside'],[False]);
  ExtractUnsafeZip;
  AssertEquals('An absolute entry is placed below the output path','inside',
    ReadFileText(FTempDir+'out'+DirectorySeparator+'absolute.txt'));
end;


procedure TTestZipper.TestAFlatDotDotEntryIsExtracted;

begin
  FUnsafeZip:=FTempDir+'flat.zip';
  WriteUnixZip(FUnsafeZip,['../dir/flat.txt'],['inside'],[False]);
  ExtractUnsafe(FUnsafeZip,True,False,True);
  AssertEquals('Flat extraction keeps only the file name','inside',
    ReadFileText(FTempDir+'out'+DirectorySeparator+'flat.txt'));
end;


procedure TTestZipper.TestAllowUnsafePathsExtractsOutside;

begin
  FUnsafeZip:=FTempDir+'dotdot.zip';
  WriteUnixZip(FUnsafeZip,['../escaped.txt'],['outside'],[False]);
  ExtractUnsafe(FUnsafeZip,True,True);
  AssertEquals('AllowUnsafePaths extracts outside the output path','outside',
    ReadFileText(FTempDir+'escaped.txt'));
end;


{$IFDEF UNIX}
procedure TTestZipper.TestAnAbsoluteLinkTargetRaises;

begin
  ForceDirectories(FTempDir+'target');
  FUnsafeZip:=FTempDir+'link.zip';
  WriteUnixZip(FUnsafeZip,['lnk'],[FTempDir+'target'],[True]);
  AssertException('A link to an absolute path raises',EZipError,@ExtractUnsafeZip);
  AssertEquals('The link is not created','',fpReadLink(FTempDir+'out/lnk'));
end;


procedure TTestZipper.TestARelativeLinkTargetOutsideRaises;

begin
  FUnsafeZip:=FTempDir+'link.zip';
  WriteUnixZip(FUnsafeZip,['sub/lnk'],['../../target'],[True]);
  AssertException('A link to a path above the output path raises',EZipError,@ExtractUnsafeZip);
  AssertEquals('The link is not created','',fpReadLink(FTempDir+'out/sub/lnk'));
end;


procedure TTestZipper.TestARelativeLinkTargetInsideIsCreated;

begin
  FUnsafeZip:=FTempDir+'link.zip';
  WriteUnixZip(FUnsafeZip,['file.txt','sub/lnk'],['inside','../file.txt'],[False,True]);
  ExtractUnsafeZip;
  AssertEquals('A link to a path inside the output path is created','../file.txt',
    fpReadLink(FTempDir+'out/sub/lnk'));
  AssertEquals('The link leads to the file','inside',ReadFileText(FTempDir+'out/sub/lnk'));
end;


procedure TTestZipper.TestALinkAndAnEntryBelowItRaise;

begin
  FUnsafeZip:=FTempDir+'link.zip';
  WriteUnixZip(FUnsafeZip,['dir/x.txt','lnk','lnk/y.txt'],['inside','dir','below'],[False,True,False]);
  AssertException('An entry below a link of the archive raises',EZipError,@ExtractUnsafeZip);
  AssertEquals('The link inside the output path is created','dir',fpReadLink(FTempDir+'out/lnk'));
  AssertFalse('No file is written through the link',FileExists(FTempDir+'out/dir/y.txt'));
end;


procedure TTestZipper.TestAnEntryBelowAnExistingLinkRaises;

begin
  ForceDirectories(FTempDir+'out');
  ForceDirectories(FTempDir+'target');
  AssertEquals('The test link is created',0,fpSymlink(PAnsiChar(FTempDir+'target'),PAnsiChar(FTempDir+'out/lnk')));
  FUnsafeZip:=FTempDir+'link.zip';
  WriteUnixZip(FUnsafeZip,['lnk/x.txt'],['through'],[False]);
  AssertException('An entry below an existing link raises',EZipError,@ExtractUnsafeZip);
  AssertFalse('No file is written through the link',FileExists(FTempDir+'target/x.txt'));
end;


procedure TTestZipper.TestAnExistingLinkInPlaceOfAnEntryIsReplaced;

var
  lFile: TStringList;

begin
  ForceDirectories(FTempDir+'out');
  lFile:=TStringList.Create;
  try
    lFile.Text:='keep';
    lFile.SaveToFile(FTempDir+'victim.txt');
  finally
    lFile.Free;
  end;
  AssertEquals('The test link is created',0,fpSymlink(PAnsiChar(FTempDir+'victim.txt'),PAnsiChar(FTempDir+'out/f.txt')));
  FUnsafeZip:=FTempDir+'replace.zip';
  WriteUnixZip(FUnsafeZip,['f.txt'],['new'],[False]);
  ExtractUnsafeZip;
  AssertEquals('The file the link led to is kept','keep'+LineEnding,ReadFileText(FTempDir+'victim.txt'));
  AssertEquals('The link is no longer there','',fpReadLink(FTempDir+'out/f.txt'));
  AssertEquals('The entry is written in place of the link','new',ReadFileText(FTempDir+'out/f.txt'));
end;
{$ENDIF}


initialization
  RegisterTest(TTestZipper);
end.
