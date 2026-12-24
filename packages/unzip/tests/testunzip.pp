{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ Console test runner for packages/unzip (unzip51g) }
program testunzip;

{$mode objfpc}{$H+}

uses
  SysUtils, Classes, consoletestrunner, fpcunit, testregistry,
  zstream, ziptypes, unzip51g
{$IFDEF OS2}
  , {$IFDEF FPC_DOTTEDUNITS}OS2Api.DosCalls{$ELSE}DosCalls{$ENDIF}
{$ENDIF};

type
  TLocalFileHeader = packed record
    Signature: LongInt;
    ExtractVersion: Word;
    BitFlag: Word;
    CompressMethod: Word;
    LastModTime: Word;
    LastModDate: Word;
    Crc32: LongWord;
    CompressedSize: LongWord;
    UncompressedSize: LongWord;
    FileNameLength: Word;
    ExtraFieldLength: Word;
  end;

  TCentralFileHeader = packed record
    Signature: LongInt;
    MadeByVersion: Word;
    ExtractVersion: Word;
    BitFlag: Word;
    CompressMethod: Word;
    LastModTime: Word;
    LastModDate: Word;
    Crc32: LongWord;
    CompressedSize: LongWord;
    UncompressedSize: LongWord;
    FileNameLength: Word;
    ExtraFieldLength: Word;
    FileCommentLength: Word;
    StartingDiskNum: Word;
    InternalAttributes: Word;
    ExternalAttributes: LongWord;
    LocalHeaderOffset: LongWord;
  end;

  TEndOfCentralDir = packed record
    Signature: LongInt;
    DiskNumber: Word;
    CentralDirStartDisk: Word;
    EntriesThisDisk: Word;
    TotalEntries: Word;
    CentralDirSize: LongWord;
    StartDiskOffset: LongWord;
    CommentLength: Word;
  end;

  TExtraFieldHeader = packed record
    HeaderID: Word;
    DataSize: Word;
  end;

  TOS2ExtraFieldHeader = packed record
    UncompressedSize: LongWord;
    CompressMethod: Word;
    Crc32: LongWord;
  end;

  TZipEntrySpec = record
    Name: AnsiString;
    Content: AnsiString;
    Method: Word;
    BitFlag: Word;
    UseDataDescSig: Boolean;
    CorruptCRC: Boolean;
    Attr: LongWord;
  end;

  { TTestUnzip }

  TTestUnzip = class(TTestCase)
  private
    FOldDir: String;
    FTempDir: String;
    function BuildSampleOS2FEA2List: TBytes;
    procedure WriteZipArchive(const aZipFile: String; const aEntries: array of TZipEntrySpec);
    procedure WriteOS2EAZip(const aZipFile: String; const aEntryName: AnsiString;
      aIsDir: Boolean; const aFEA2List: TBytes; aCType: Word;
      aForceBSize: LongWord = 0; aUseForceBSize: Boolean = False;
      aForceCRC: LongWord = 0; aUseForceCRC: Boolean = False;
      aTruncateLocal: Boolean = False; aCorruptDeflate: Boolean = False);
    function ReadFileText(const aFileName: String): AnsiString;
    function ExtractLongNameEA(const aData: TBytes; out aLongName: AnsiString): Boolean;
    function FindLoggedLongName(const aPath: AnsiString; out aLongName: AnsiString): Boolean;
    {$IFDEF OS2}
    procedure AssertOS2PathHasEAs(const aPath: String);
    procedure AssertOS2PathLongName(const aPath: String; const aExpected: AnsiString);
    {$ENDIF}
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { Tests ZipTypes helpers and GetSupportedMethods. }
    procedure TestZipTypesAndMethods;
    { Tests IsZip on valid, missing, non-zip, empty, and .exe files. }
    procedure TestIsZip;
    { Tests GetFirstInZip, GetNextInZip, CloseZipFile, and UnzipSize. }
    procedure TestEnumerateAndUnzipSize;
    { Tests ViewZip listing, filtering, and error handling. }
    procedure TestViewZip;
    { Tests FileUnzip, FileUnzipEx, callbacks, overwrite prompt, wildcards, and NoRecurseDirs. }
    procedure TestFileUnzipAndCallbacks;
    { Tests deflated entries using bit 3 data descriptors with and without signature. }
    procedure TestDataDescriptor;
    { Tests UnzipFile error codes for corrupt CRC, encryption, unsupported methods, and I/O errors. }
    procedure TestUnzipErrors;
    { Extracts stored OS/2 extended attributes from a file entry. }
    procedure TestOS2EAStored;
    { Extracts deflated OS/2 extended attributes from file and directory entries. }
    procedure TestOS2EADeflated;
    { Rejects invalid, corrupt, or unsupported OS/2 extended attribute blocks. }
    procedure TestOS2EAErrors;
    { Maps non-8.3 filenames to 8.3 names and emits OS/2 .LONGNAME EAs. }
    procedure TestOS2LongNameMapping;
    { Handles nested long directories, 8.3 collisions, overwrite prompts, and NoRecurseDirs. }
    procedure TestOS2LongNameDirsAndCollisions;
    { Combines .LONGNAME EA with archive $0009 EAs and verifies CRC error cleanup. }
    procedure TestOS2LongNameWithOS2EA;
  end;

const
  LOCAL_FILE_HEADER_SIG   = $04034B50;
  CENTRAL_FILE_HEADER_SIG = $02014B50;
  END_OF_CENTRAL_DIR_SIG  = $06054B50;
  DATA_DESC_SIG           = $08074B50;

type
  TOS2EALogEntry = record
    Path: AnsiString;
    Data: TBytes;
  end;

var
  GOS2EACount: Integer;
  GLastOS2EAName: AnsiString;
  GLastOS2EAData: TBytes;
  GOS2EALog: array of TOS2EALogEntry;
  GReportStartArchive: Integer;
  GReportEndArchive: Integer;
  GReportFileStart: Integer;
  GReportFileUnzipping: Integer;
  GReportFileCompleted: Integer;
  GReportFileFailure: Integer;
  GReportSkipped: Integer;
  GReportBytes: Int64;
  GViewNames: TStringList;
  GQuestionCount: Integer;
  GQuestionAnswer: Boolean;

procedure HandleReport(Retcode: LongInt; Rec: pReportRec);
begin
  if Rec=nil then
    Exit;
  case Rec^.Status of
    unzip_starting: Inc(GReportStartArchive);
    unzip_completed: Inc(GReportEndArchive);
    file_starting: Inc(GReportFileStart);
    file_unzipping:
      begin
      Inc(GReportFileUnzipping);
      if Rec^.PackMethod=9 then
        Inc(GReportSkipped)
      else
        Inc(GReportBytes,Retcode);
      end;
    file_completed: Inc(GReportFileCompleted);
    file_failure, unzip_SeriousError: Inc(GReportFileFailure);
  end;
end;

procedure HandleViewReport(Retcode: LongInt; Rec: pReportRec);
begin
  if (Rec<>nil) and (Rec^.Time<>-1) and Assigned(GViewNames) then
    GViewNames.Add(StrPas(Rec^.FileName));
end;

function HandleQuestion(Rec: pReportRec): Boolean;
begin
  Inc(GQuestionCount);
  Result:=GQuestionAnswer;
end;

procedure HandleOS2EA(FileName: PAnsiChar; Data: Pointer; DataSize: LongWord);
var
  lIdx: Integer;
begin
  Inc(GOS2EACount);
  GLastOS2EAName:=StrPas(FileName);
  GLastOS2EAData:=nil;
  if (Data<>nil) and (DataSize>0) then
    begin
    SetLength(GLastOS2EAData,DataSize);
    Move(Data^,GLastOS2EAData[0],DataSize);
    end;
  lIdx:=Length(GOS2EALog);
  SetLength(GOS2EALog,lIdx+1);
  GOS2EALog[lIdx].Path:=GLastOS2EAName;
  GOS2EALog[lIdx].Data:=Copy(GLastOS2EAData);
end;

function CalcCRC32(const aData: TBytes): LongWord;
var
  lI, lJ: Integer;
  lCrc: LongWord;
begin
  lCrc:=$FFFFFFFF;
  for lI:=0 to Length(aData)-1 do
    begin
    lCrc:=lCrc xor aData[lI];
    for lJ:=0 to 7 do
      if (lCrc and 1)<>0 then
        lCrc:=(lCrc shr 1) xor $EDB88320
      else
        lCrc:=lCrc shr 1;
    end;
  Result:=not lCrc;
end;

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

procedure TTestUnzip.SetUp;
begin
  FOldDir:=GetCurrentDir;
  FTempDir:=IncludeTrailingPathDelimiter(GetTempDir(False))+'tcunzip'+IntToStr(GetProcessID);
  DeleteTree(FTempDir);
  ForceDirectories(FTempDir);
  SetCurrentDir(FTempDir);
  FTempDir:=IncludeTrailingPathDelimiter(FTempDir);
  GOS2EACount:=0;
  GLastOS2EAName:='';
  GLastOS2EAData:=nil;
  GOS2EALog:=nil;
  GReportStartArchive:=0;
  GReportEndArchive:=0;
  GReportFileStart:=0;
  GReportFileUnzipping:=0;
  GReportFileCompleted:=0;
  GReportFileFailure:=0;
  GReportSkipped:=0;
  GReportBytes:=0;
  GQuestionCount:=0;
  GQuestionAnswer:=True;
  SetUnZipReportProc(nil);
  SetUnZipQuestionProc(nil);
  SetUnZipOS2EAProc(nil);
  SetNoRecurseDirs(False);
  SetExtractOS2ExtendedAttributes(True);
  SetForceOS2LongNameEA(False);
end;

procedure TTestUnzip.TearDown;
begin
  SetUnZipReportProc(nil);
  SetUnZipQuestionProc(nil);
  SetUnZipOS2EAProc(nil);
  SetNoRecurseDirs(False);
  SetExtractOS2ExtendedAttributes(True);
  SetForceOS2LongNameEA(False);
  GOS2EALog:=nil;
  SetCurrentDir(FOldDir);
  DeleteTree(FTempDir);
end;

procedure TTestUnzip.WriteZipArchive(const aZipFile: String; const aEntries: array of TZipEntrySpec);
var
  lZip, lCD: TMemoryStream;
  lComp: TMemoryStream;
  lDeflate: TCompressionStream;
  lRaw, lPayload: TBytes;
  lLFH: TLocalFileHeader;
  lCFH: TCentralFileHeader;
  lECD: TEndOfCentralDir;
  lI: Integer;
  lCrc, lHdrOff, lCDPos, lCDSize, lDDVal: LongWord;
begin
  lZip:=TMemoryStream.Create;
  lCD:=TMemoryStream.Create;
  try
    for lI:=0 to High(aEntries) do
      begin
      lRaw:=nil;
      if Length(aEntries[lI].Content)>0 then
        begin
        SetLength(lRaw,Length(aEntries[lI].Content));
        Move(aEntries[lI].Content[1],lRaw[0],Length(lRaw));
        end;
      lCrc:=CalcCRC32(lRaw);
      if aEntries[lI].CorruptCRC then
        lCrc:=lCrc xor $FFFFFFFF;

      lPayload:=nil;
      if aEntries[lI].Method=8 then
        begin
        lComp:=TMemoryStream.Create;
        try
          lDeflate:=TCompressionStream.Create(clDefault,lComp,True);
          try
            if Length(lRaw)>0 then
              lDeflate.WriteBuffer(lRaw[0],Length(lRaw));
          finally
            lDeflate.Free;
          end;
          SetLength(lPayload,lComp.Size);
          if lComp.Size>0 then
            Move(lComp.Memory^,lPayload[0],lComp.Size);
        finally
          lComp.Free;
        end;
        end
      else
        lPayload:=Copy(lRaw);

      lHdrOff:=lZip.Position;
      FillChar(lLFH,SizeOf(lLFH),0);
      lLFH.Signature:=NtoLE(LongInt(LOCAL_FILE_HEADER_SIG));
      lLFH.ExtractVersion:=NtoLE(Word(20));
      lLFH.BitFlag:=NtoLE(aEntries[lI].BitFlag);
      lLFH.CompressMethod:=NtoLE(aEntries[lI].Method);
      lLFH.LastModTime:=NtoLE(Word((12 shl 11) or (34 shl 5) or 10));
      lLFH.LastModDate:=NtoLE(Word((46 shl 9) or (6 shl 5) or 15));
      if (aEntries[lI].BitFlag and 8)=0 then
        begin
        lLFH.Crc32:=NtoLE(lCrc);
        lLFH.CompressedSize:=NtoLE(LongWord(Length(lPayload)));
        lLFH.UncompressedSize:=NtoLE(LongWord(Length(lRaw)));
        end;
      lLFH.FileNameLength:=NtoLE(Word(Length(aEntries[lI].Name)));
      lZip.WriteBuffer(lLFH,SizeOf(lLFH));
      if Length(aEntries[lI].Name)>0 then
        lZip.WriteBuffer(aEntries[lI].Name[1],Length(aEntries[lI].Name));
      if Length(lPayload)>0 then
        lZip.WriteBuffer(lPayload[0],Length(lPayload));
      if (aEntries[lI].BitFlag and 8)<>0 then
        begin
        if aEntries[lI].UseDataDescSig then
          begin
          lDDVal:=NtoLE(LongWord(DATA_DESC_SIG));
          lZip.WriteBuffer(lDDVal,SizeOf(lDDVal));
          end;
        lDDVal:=NtoLE(lCrc);
        lZip.WriteBuffer(lDDVal,SizeOf(lDDVal));
        lDDVal:=NtoLE(LongWord(Length(lPayload)));
        lZip.WriteBuffer(lDDVal,SizeOf(lDDVal));
        lDDVal:=NtoLE(LongWord(Length(lRaw)));
        lZip.WriteBuffer(lDDVal,SizeOf(lDDVal));
        end;

      FillChar(lCFH,SizeOf(lCFH),0);
      lCFH.Signature:=NtoLE(LongInt(CENTRAL_FILE_HEADER_SIG));
      lCFH.MadeByVersion:=NtoLE(Word(20));
      lCFH.ExtractVersion:=lLFH.ExtractVersion;
      lCFH.BitFlag:=lLFH.BitFlag;
      lCFH.CompressMethod:=lLFH.CompressMethod;
      lCFH.LastModTime:=lLFH.LastModTime;
      lCFH.LastModDate:=lLFH.LastModDate;
      lCFH.Crc32:=NtoLE(lCrc);
      lCFH.CompressedSize:=NtoLE(LongWord(Length(lPayload)));
      lCFH.UncompressedSize:=NtoLE(LongWord(Length(lRaw)));
      lCFH.FileNameLength:=lLFH.FileNameLength;
      lCFH.ExternalAttributes:=NtoLE(aEntries[lI].Attr);
      lCFH.LocalHeaderOffset:=NtoLE(lHdrOff);
      lCD.WriteBuffer(lCFH,SizeOf(lCFH));
      if Length(aEntries[lI].Name)>0 then
        lCD.WriteBuffer(aEntries[lI].Name[1],Length(aEntries[lI].Name));
      end;

    lCDPos:=lZip.Position;
    lCDSize:=lCD.Size;
    if lCDSize>0 then
      lZip.WriteBuffer(lCD.Memory^,lCDSize);

    FillChar(lECD,SizeOf(lECD),0);
    lECD.Signature:=NtoLE(LongInt(END_OF_CENTRAL_DIR_SIG));
    lECD.EntriesThisDisk:=NtoLE(Word(Length(aEntries)));
    lECD.TotalEntries:=NtoLE(Word(Length(aEntries)));
    lECD.CentralDirSize:=NtoLE(lCDSize);
    lECD.StartDiskOffset:=NtoLE(lCDPos);
    lZip.WriteBuffer(lECD,SizeOf(lECD));

    lZip.SaveToFile(aZipFile);
  finally
    lCD.Free;
    lZip.Free;
  end;
end;

function TTestUnzip.BuildSampleOS2FEA2List: TBytes;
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

procedure TTestUnzip.WriteOS2EAZip(const aZipFile: String; const aEntryName: AnsiString;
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
  lLFH: TLocalFileHeader;
  lCFH: TCentralFileHeader;
  lECD: TEndOfCentralDir;
  lEDFH: TExtraFieldHeader;
  lOS2Hdr: TOS2ExtraFieldHeader;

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
  lFileCRC:=CalcCRC32(lFileContent);

  if aUseForceBSize then
    lBSize:=aForceBSize
  else
    lBSize:=Length(aFEA2List);
  if aUseForceCRC then
    lCRC:=aForceCRC
  else
    lCRC:=CalcCRC32(aFEA2List);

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

  lLocalExtra:=nil;
  if aTruncateLocal then
    begin
    lEDFH.HeaderID:=NtoLE(Word(OS2_Extra_Field_ID));
    lEDFH.DataSize:=NtoLE(Word(4));
    AppendBytes(lLocalExtra,lEDFH,SizeOf(lEDFH));
    lBSize:=NtoLE(lBSize);
    AppendBytes(lLocalExtra,lBSize,SizeOf(lBSize));
    end
  else
    begin
    lEDFH.HeaderID:=NtoLE(Word(OS2_Extra_Field_ID));
    lEDFH.DataSize:=NtoLE(Word(SizeOf(lOS2Hdr)+Length(lPayload)));
    lOS2Hdr.UncompressedSize:=NtoLE(lBSize);
    lOS2Hdr.CompressMethod:=NtoLE(aCType);
    lOS2Hdr.Crc32:=NtoLE(lCRC);
    AppendBytes(lLocalExtra,lEDFH,SizeOf(lEDFH));
    AppendBytes(lLocalExtra,lOS2Hdr,SizeOf(lOS2Hdr));
    if Length(lPayload)>0 then
      AppendBytes(lLocalExtra,lPayload[0],Length(lPayload));
    end;

  lCentralExtra:=nil;
  lEDFH.HeaderID:=NtoLE(Word(OS2_Extra_Field_ID));
  lEDFH.DataSize:=NtoLE(Word(SizeOf(LongWord)));
  AppendBytes(lCentralExtra,lEDFH,SizeOf(lEDFH));
  if aUseForceBSize then
    lBSize:=NtoLE(aForceBSize)
  else
    lBSize:=NtoLE(LongWord(Length(aFEA2List)));
  AppendBytes(lCentralExtra,lBSize,SizeOf(lBSize));

  FillChar(lLFH,SizeOf(lLFH),0);
  lLFH.Signature:=NtoLE(LongInt(LOCAL_FILE_HEADER_SIG));
  lLFH.ExtractVersion:=NtoLE(Word(20));
  lLFH.CompressMethod:=0;
  lLFH.LastModDate:=NtoLE(Word((46 shl 9) or (1 shl 5) or 1));
  lLFH.Crc32:=NtoLE(lFileCRC);
  lLFH.CompressedSize:=NtoLE(LongWord(Length(lFileContent)));
  lLFH.UncompressedSize:=NtoLE(LongWord(Length(lFileContent)));
  lLFH.FileNameLength:=NtoLE(Word(Length(aEntryName)));
  lLFH.ExtraFieldLength:=NtoLE(Word(Length(lLocalExtra)));

  FillChar(lCFH,SizeOf(lCFH),0);
  lCFH.Signature:=NtoLE(LongInt(CENTRAL_FILE_HEADER_SIG));
  lCFH.MadeByVersion:=NtoLE(Word((6 shl 8) or 30));
  lCFH.ExtractVersion:=lLFH.ExtractVersion;
  lCFH.CompressMethod:=0;
  lCFH.LastModDate:=lLFH.LastModDate;
  lCFH.Crc32:=lLFH.Crc32;
  lCFH.CompressedSize:=lLFH.CompressedSize;
  lCFH.UncompressedSize:=lLFH.UncompressedSize;
  lCFH.FileNameLength:=lLFH.FileNameLength;
  lCFH.ExtraFieldLength:=NtoLE(Word(Length(lCentralExtra)));
  if aIsDir then
    lCFH.ExternalAttributes:=NtoLE(LongWord($41FF0010))
  else
    lCFH.ExternalAttributes:=NtoLE(LongWord($81A40020));
  lCFH.LocalHeaderOffset:=0;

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
    lECD.Signature:=NtoLE(LongInt(END_OF_CENTRAL_DIR_SIG));
    lECD.EntriesThisDisk:=NtoLE(Word(1));
    lECD.TotalEntries:=NtoLE(Word(1));
    lECD.CentralDirSize:=NtoLE(lCDSize);
    lECD.StartDiskOffset:=NtoLE(lCDPos);
    lZip.WriteBuffer(lECD,SizeOf(lECD));
  finally
    lZip.Free;
  end;
end;

function TTestUnzip.ReadFileText(const aFileName: String): AnsiString;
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

function TTestUnzip.ExtractLongNameEA(const aData: TBytes; out aLongName: AnsiString): Boolean;
var
  lCbList, lNextOff, lValOff: LongWord;
  lNameLen: Byte;
  lValLen, lEAType, lStrLen: Word;
  lEAName: AnsiString;
begin
  aLongName:='';
  Result:=False;
  if Length(aData)<4 then
    Exit;
  lCbList:=LEtoN(Unaligned(PLongWord(@aData[0])^));
  if (lCbList<>LongWord(Length(aData))) or (lCbList<12) then
    Exit;
  lNextOff:=LEtoN(Unaligned(PLongWord(@aData[4])^));
  if lNextOff<>0 then
    Exit;
  if aData[8]<>0 then
    Exit;
  lNameLen:=aData[9];
  lValLen:=LEtoN(Unaligned(PWord(@aData[10])^));
  if (lNameLen<>Length(OS2_EA_LongName)) or
     (12+LongWord(lNameLen)+1+LongWord(lValLen)<>lCbList) then
    Exit;
  if aData[12+lNameLen]<>0 then
    Exit;
  SetLength(lEAName,lNameLen);
  Move(aData[12],lEAName[1],lNameLen);
  if lEAName<>OS2_EA_LongName then
    Exit;
  lValOff:=12+LongWord(lNameLen)+1;
  if lValLen<4 then
    Exit;
  lEAType:=LEtoN(Unaligned(PWord(@aData[lValOff])^));
  lStrLen:=LEtoN(Unaligned(PWord(@aData[lValOff+2])^));
  if (lEAType<>OS2_EA_Type_ASCII) or (LongWord(lStrLen)+4<>LongWord(lValLen)) then
    Exit;
  SetLength(aLongName,lStrLen);
  if lStrLen>0 then
    Move(aData[lValOff+4],aLongName[1],lStrLen);
  Result:=True;
end;

function TTestUnzip.FindLoggedLongName(const aPath: AnsiString; out aLongName: AnsiString): Boolean;
var
  lI: Integer;
begin
  aLongName:='';
  Result:=False;
  for lI:=High(GOS2EALog) downto 0 do
    if (GOS2EALog[lI].Path=aPath) and ExtractLongNameEA(GOS2EALog[lI].Data,aLongName) then
      Exit(True);
end;

{$IFDEF OS2}
procedure TTestUnzip.AssertOS2PathHasEAs(const aPath: String);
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

procedure TTestUnzip.AssertOS2PathLongName(const aPath: String; const aExpected: AnsiString);
var
  lSysPath: RawByteString;
  lGEABuf: array[0..31] of Byte;
  lFEABuf: array[0..511] of Byte;
  lEAOp: TEAOp2;
  lRC: Cardinal;
  lNameLen: LongWord;
  lCbList: LongWord;
  lBytes: TBytes;
  lActual: AnsiString;
begin
{$IFDEF EMX}
  if os_mode<>osOS2 then
    Exit;
{$ENDIF}
  lSysPath:=ToSingleByteFileSystemEncodedFileName(aPath);
  lNameLen:=Length(OS2_EA_LongName);
  FillChar(lGEABuf,SizeOf(lGEABuf),0);
  Unaligned(PLongWord(@lGEABuf[0])^):=NtoLE(LongWord(4+4+1+lNameLen+1));
  lGEABuf[8]:=Byte(lNameLen);
  Move(OS2_EA_LongName[1],lGEABuf[9],lNameLen);
  FillChar(lFEABuf,SizeOf(lFEABuf),0);
  Unaligned(PLongWord(@lFEABuf[0])^):=NtoLE(LongWord(SizeOf(lFEABuf)));
  lEAOp.fpGEA2List:=PGEA2List(@lGEABuf[0]);
  lEAOp.fpFEA2List:=PFEA2List(@lFEABuf[0]);
  lEAOp.oError:=0;
  lRC:=DosQueryPathInfo(PAnsiChar(lSysPath),ilQueryEAs,PFileStatus(@lEAOp),SizeOf(lEAOp));
  AssertEquals('DosQueryPathInfo ilQueryEAs rc for '+aPath,Int64(0),Int64(lRC));
  lCbList:=LEtoN(Unaligned(PLongWord(@lFEABuf[0])^));
  AssertTrue('Returned FEA2LIST size valid for '+aPath,(lCbList>=12) and (lCbList<=SizeOf(lFEABuf)));
  lBytes:=nil;
  SetLength(lBytes,lCbList);
  Move(lFEABuf[0],lBytes[0],lCbList);
  AssertTrue('Extracted OS/2 .LONGNAME EA for '+aPath,ExtractLongNameEA(lBytes,lActual));
  AssertEquals('OS/2 .LONGNAME EA value for '+aPath,aExpected,lActual);
end;
{$ENDIF}

procedure TTestUnzip.TestZipTypesAndMethods;
var
  lMethods: LongInt;
begin
  AssertEquals('Upper converts lowercase','ABC123_XYZ',Upper('abc123_XyZ'));
  AssertEquals('StripPath Unix path','file.txt',StripPath('/a/b/c/file.txt'));
  AssertEquals('StripPath DOS path','file.txt',StripPath('C:\dir\sub\file.txt'));
  AssertEquals('StripPath drive only','file.txt',StripPath('D:file.txt'));
  AssertEquals('StripPath bare filename','file.txt',StripPath('file.txt'));

  lMethods:=GetSupportedMethods;
  AssertTrue('Method 0 (stored) supported',(lMethods and (1 shl 0))<>0);
  AssertTrue('Method 1 (shrunk) supported',(lMethods and (1 shl 1))<>0);
  AssertTrue('Method 6 (imploded) supported',(lMethods and (1 shl 6))<>0);
  AssertTrue('Method 8 (deflated) supported',(lMethods and (1 shl 8))<>0);
  AssertFalse('Method 9 unsupported',(lMethods and (1 shl 9))<>0);
end;

procedure TTestUnzip.TestIsZip;
var
  lEntries: array[0..0] of TZipEntrySpec;
  lStream: TFileStream;
  lText: AnsiString;
begin
  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='a.txt';
  lEntries[0].Content:='hello';
  WriteZipArchive('valid.zip',lEntries);

  AssertTrue('Valid zip recognized',IsZip('valid.zip'));
  AssertFalse('Missing file is not zip',IsZip('missing.zip'));

  { Non-zip file }
  lStream:=TFileStream.Create('plain.txt',fmCreate);
  try
    lText:='not a zip archive';
    lStream.WriteBuffer(lText[1],Length(lText));
  finally
    lStream.Free;
  end;
  AssertFalse('Plain text file is not zip',IsZip('plain.txt'));

  { Empty file }
  lStream:=TFileStream.Create('empty.zip',fmCreate);
  lStream.Free;
  AssertFalse('Empty file is not zip',IsZip('empty.zip'));

  { .exe is explicitly rejected by IsZip }
  lStream:=TFileStream.Create('sfx.exe',fmCreate);
  try
    lText:='PK'#3#4'dummy';
    lStream.WriteBuffer(lText[1],Length(lText));
  finally
    lStream.Free;
  end;
  AssertFalse('.exe rejected by IsZip',IsZip('sfx.exe'));
end;

procedure TTestUnzip.TestEnumerateAndUnzipSize;
var
  lEntries: array[0..2] of TZipEntrySpec;
  lRec: TZipRec;
  lRC: LongInt;
  lTotalSize, lCompSize, lExpectedComp: LongInt;
begin
  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='stored.txt';
  lEntries[0].Content:='stored content';
  lEntries[0].Method:=0;
  lEntries[0].Attr:=$20;

  lEntries[1].Name:='sub/deflated.txt';
  lEntries[1].Content:=StringOfChar('A',1000);
  lEntries[1].Method:=8;
  lEntries[1].Attr:=$20;

  lEntries[2].Name:='empty.bin';
  lEntries[2].Content:='';
  lEntries[2].Method:=0;
  lEntries[2].Attr:=$20;

  WriteZipArchive('enum.zip',lEntries);

  AssertEquals('Missing file GetFirstInZip',unzip_FileError,GetFirstInZip('nope.zip',lRec));

  lRC:=GetFirstInZip('enum.zip',lRec);
  AssertEquals('First entry rc',unzip_Ok,lRC);
  AssertEquals('First entry name','stored.txt',StrPas(lRec.FileName));
  AssertEquals('First entry size',Length(lEntries[0].Content),lRec.Size);
  AssertEquals('First entry method',0,lRec.PackMethod);
  AssertEquals('First entry attr',$20,lRec.Attr);
  lExpectedComp:=lRec.CompressSize;

  lRC:=GetNextInZip(lRec);
  AssertEquals('Second entry rc',unzip_Ok,lRC);
  AssertEquals('Second entry name','sub'+DirSep+'deflated.txt',StrPas(lRec.FileName));
  AssertEquals('Second entry size',1000,lRec.Size);
  AssertEquals('Second entry method',8,lRec.PackMethod);
  AssertTrue('Deflated entry compressed smaller',lRec.CompressSize<lRec.Size);
  Inc(lExpectedComp,lRec.CompressSize);

  lRC:=GetNextInZip(lRec);
  AssertEquals('Third entry rc',unzip_Ok,lRC);
  AssertEquals('Third entry name','empty.bin',StrPas(lRec.FileName));
  AssertEquals('Third entry size',0,lRec.Size);
  Inc(lExpectedComp,lRec.CompressSize);

  lRC:=GetNextInZip(lRec);
  AssertEquals('End of entries returns unzip_NoMoreItems',unzip_NoMoreItems,lRC);
  CloseZipFile(lRec);

  { Verify UnzipSize totals }
  lCompSize:=-1;
  lTotalSize:=UnzipSize('enum.zip',lCompSize);
  AssertEquals('UnzipSize total uncompressed',Length(lEntries[0].Content)+1000,lTotalSize);
  AssertEquals('UnzipSize total compressed',lExpectedComp,lCompSize);
  AssertEquals('UnzipSize empty filename',0,UnzipSize('',lCompSize));
  AssertEquals('UnzipSize missing file',0,UnzipSize('nope.zip',lCompSize));
end;

procedure TTestUnzip.TestViewZip;
var
  lEntries: array[0..2] of TZipEntrySpec;
  lCount: LongInt;
begin
  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='alpha.txt';
  lEntries[0].Content:='one';
  lEntries[1].Name:='beta.dat';
  lEntries[1].Content:='two';
  lEntries[2].Name:='gamma.txt';
  lEntries[2].Content:='three';
  WriteZipArchive('view.zip',lEntries);

  GViewNames:=TStringList.Create;
  try
    AssertEquals('ViewZip missing zip param',unzip_MissingParameter,ViewZip('',AllFiles,@HandleViewReport));
    AssertEquals('ViewZip nil callback',unzip_MissingParameter,ViewZip('view.zip',AllFiles,nil));
    AssertEquals('ViewZip non-zip file',unzip_NotZipfile,ViewZip('nope.zip',AllFiles,@HandleViewReport));

    lCount:=ViewZip('view.zip',AllFiles,@HandleViewReport);
    AssertEquals('ViewZip all count',3,lCount);
    AssertEquals('ViewZip all reported count',3,GViewNames.Count);
    AssertEquals('ViewZip entry 0','alpha.txt',GViewNames[0]);
    AssertEquals('ViewZip entry 1','beta.dat',GViewNames[1]);
    AssertEquals('ViewZip entry 2','gamma.txt',GViewNames[2]);

    GViewNames.Clear;
    lCount:=ViewZip('view.zip','*.txt',@HandleViewReport);
    AssertEquals('ViewZip *.txt count',2,lCount);
    AssertEquals('ViewZip *.txt reported count',2,GViewNames.Count);
    AssertEquals('ViewZip *.txt entry 0','alpha.txt',GViewNames[0]);
    AssertEquals('ViewZip *.txt entry 1','gamma.txt',GViewNames[1]);
  finally
    FreeAndNil(GViewNames);
  end;
end;

procedure TTestUnzip.TestFileUnzipAndCallbacks;
var
  lEntries: array[0..5] of TZipEntrySpec;
  lBigText: AnsiString;
  lI: Integer;
  lCount: LongInt;
  lStream: TFileStream;
  lExisting: AnsiString;
begin
  { Build >64KB compressible payload to exercise multi-chunk sliding window flush }
  SetLength(lBigText,70000);
  for lI:=1 to Length(lBigText) do
    lBigText[lI]:=AnsiChar(Ord('A')+(lI mod 26));

  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='first.txt';
  lEntries[0].Content:='stored file';
  lEntries[0].Method:=0;

  lEntries[1].Name:='big.bin';
  lEntries[1].Content:=lBigText;
  lEntries[1].Method:=8;

  lEntries[2].Name:='empty.txt';
  lEntries[2].Content:='';
  lEntries[2].Method:=0;

  lEntries[3].Name:='dir1/';
  lEntries[3].Content:='';
  lEntries[3].Method:=0;
  lEntries[3].Attr:=$10;

  lEntries[4].Name:='dir1/dir2/';
  lEntries[4].Content:='';
  lEntries[4].Method:=0;
  lEntries[4].Attr:=$10;

  lEntries[5].Name:='dir1/dir2/nested.txt';
  lEntries[5].Content:='nested payload';
  lEntries[5].Method:=8;

  WriteZipArchive('multi.zip',lEntries);

  { Parameter validation }
  AssertEquals('FileUnzip empty zip',unzip_MissingParameter,FileUnzip('','out',AllFiles,nil,nil));
  AssertEquals('FileUnzip empty target',unzip_MissingParameter,FileUnzip('multi.zip','',AllFiles,nil,nil));
  AssertEquals('FileUnzip non-zip',unzip_NotZipfile,FileUnzip('missing.zip','out',AllFiles,nil,nil));

  { Full extraction with FileUnzipEx + SetUnZipReportProc }
  ForceDirectories('out1');
  SetUnZipReportProc(@HandleReport);
  lCount:=FileUnzipEx('multi.zip','out1',AllFiles);
  AssertEquals('FileUnzipEx count',6,lCount);
  AssertEquals('Report archive start',1,GReportStartArchive);
  AssertEquals('Report archive end',1,GReportEndArchive);
  AssertEquals('Report file starts',6,GReportFileStart);
  AssertEquals('Report file completed',6,GReportFileCompleted);
  AssertEquals('Report file failures',0,GReportFileFailure);
  AssertEquals('Report total bytes',
    Int64(Length(lEntries[0].Content)+Length(lBigText)+Length(lEntries[5].Content)),GReportBytes);

  AssertEquals('first.txt content','stored file',ReadFileText('out1'+DirectorySeparator+'first.txt'));
  AssertEquals('big.bin content',lBigText,ReadFileText('out1'+DirectorySeparator+'big.bin'));
  AssertTrue('empty.txt exists',FileExists('out1'+DirectorySeparator+'empty.txt'));
  AssertEquals('empty.txt content','',ReadFileText('out1'+DirectorySeparator+'empty.txt'));
  AssertTrue('dir1/dir2 created',DirectoryExists('out1'+DirectorySeparator+'dir1'+DirectorySeparator+'dir2'));
  AssertEquals('nested.txt content','nested payload',
    ReadFileText('out1'+DirectorySeparator+'dir1'+DirectorySeparator+'dir2'+DirectorySeparator+'nested.txt'));

  { Wildcard filter (*.txt) creates missing parent directories automatically }
  ForceDirectories('out_wild');
  lCount:=FileUnzip('multi.zip','out_wild','*.txt',nil,nil);
  AssertEquals('Wildcard *.txt count',3,lCount);
  AssertTrue('Wildcard first.txt extracted',FileExists('out_wild'+DirectorySeparator+'first.txt'));
  AssertFalse('Wildcard big.bin skipped',FileExists('out_wild'+DirectorySeparator+'big.bin'));
  AssertTrue('Wildcard nested.txt extracted',
    FileExists('out_wild'+DirectorySeparator+'dir1'+DirectorySeparator+'dir2'+DirectorySeparator+'nested.txt'));
  AssertEquals('Wildcard nested.txt content','nested payload',
    ReadFileText('out_wild'+DirectorySeparator+'dir1'+DirectorySeparator+'dir2'+DirectorySeparator+'nested.txt'));

  { NoRecurseDirs flattens nested paths }
  ForceDirectories('out_flat');
  SetNoRecurseDirs(True);
  lCount:=FileUnzip('multi.zip','out_flat',AllFiles,nil,nil);
  SetNoRecurseDirs(False);
  AssertEquals('NoRecurseDirs count',6,lCount);
  AssertEquals('Flattened nested.txt content','nested payload',
    ReadFileText('out_flat'+DirectorySeparator+'nested.txt'));
  AssertFalse('Flattened subdir not created',DirectoryExists('out_flat'+DirectorySeparator+'dir1'));

  { Question callback: decline overwrite }
  ForceDirectories('out_ow');
  lStream:=TFileStream.Create('out_ow'+DirectorySeparator+'first.txt',fmCreate);
  try
    lExisting:='keep me';
    lStream.WriteBuffer(lExisting[1],Length(lExisting));
  finally
    lStream.Free;
  end;
  GReportSkipped:=0;
  GQuestionCount:=0;
  GQuestionAnswer:=False;
  SetUnZipReportProc(@HandleReport);
  SetUnZipQuestionProc(@HandleQuestion);
  lCount:=FileUnzipEx('multi.zip','out_ow','first.txt');
  AssertEquals('Declined overwrite count',1,lCount);
  AssertEquals('Question callback called once',1,GQuestionCount);
  AssertEquals('Skipped report count',1,GReportSkipped);
  AssertEquals('Original file preserved','keep me',ReadFileText('out_ow'+DirectorySeparator+'first.txt'));

  { Question callback: allow overwrite (FileUnzip clears callbacks on exit) }
  GQuestionCount:=0;
  GQuestionAnswer:=True;
  SetUnZipQuestionProc(@HandleQuestion);
  lCount:=FileUnzipEx('multi.zip','out_ow','first.txt');
  AssertEquals('Allowed overwrite count',1,lCount);
  AssertEquals('Question callback called once on overwrite',1,GQuestionCount);
  AssertEquals('File overwritten with archive content','stored file',
    ReadFileText('out_ow'+DirectorySeparator+'first.txt'));
end;

procedure TTestUnzip.TestDataDescriptor;
var
  lEntries: array[0..1] of TZipEntrySpec;
  lCount: LongInt;
begin
  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='dd_nosig.txt';
  lEntries[0].Content:='data descriptor without signature';
  lEntries[0].Method:=8;
  lEntries[0].BitFlag:=8;
  lEntries[0].UseDataDescSig:=False;

  lEntries[1].Name:='dd_sig.txt';
  lEntries[1].Content:='data descriptor with PK78 signature';
  lEntries[1].Method:=8;
  lEntries[1].BitFlag:=8;
  lEntries[1].UseDataDescSig:=True;

  WriteZipArchive('datadesc.zip',lEntries);
  ForceDirectories('out_dd');
  lCount:=FileUnzip('datadesc.zip','out_dd',AllFiles,nil,nil);
  AssertEquals('Data descriptor extract count',2,lCount);
  AssertEquals('dd_nosig.txt content','data descriptor without signature',
    ReadFileText('out_dd'+DirectorySeparator+'dd_nosig.txt'));
  AssertEquals('dd_sig.txt content','data descriptor with PK78 signature',
    ReadFileText('out_dd'+DirectorySeparator+'dd_sig.txt'));
end;

procedure TTestUnzip.TestUnzipErrors;
var
  lEntries: array[0..0] of TZipEntrySpec;
  lStream: TFileStream;
  lText: AnsiString;
  lRC: LongInt;
begin
  ForceDirectories('err_core');

  { Missing archive }
  lRC:=UnzipFile('does_not_exist.zip','err_core/a.txt',0,0,0);
  AssertEquals('Missing archive returns unzip_ReadErr',unzip_ReadErr,lRC);

  { Invalid local header signature }
  lStream:=TFileStream.Create('badhdr.zip',fmCreate);
  try
    lText:=StringOfChar('X',64);
    lStream.WriteBuffer(lText[1],Length(lText));
  finally
    lStream.Free;
  end;
  lRC:=UnzipFile('badhdr.zip','err_core/a.txt',0,0,0);
  AssertEquals('Invalid signature returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Corrupt CRC removes output file }
  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='badcrc.txt';
  lEntries[0].Content:='crc test payload';
  lEntries[0].Method:=8;
  lEntries[0].CorruptCRC:=True;
  WriteZipArchive('file_badcrc.zip',lEntries);
  lRC:=UnzipFile('file_badcrc.zip','err_core/badcrc.txt',0,0,0);
  AssertEquals('Corrupt file CRC returns unzip_CRCErr',unzip_CRCErr,lRC);
  AssertFalse('Corrupt output file is erased',FileExists('err_core'+DirectorySeparator+'badcrc.txt'));

  { Encrypted entry }
  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='secret.txt';
  lEntries[0].Content:='secret';
  lEntries[0].Method:=0;
  lEntries[0].BitFlag:=1;
  WriteZipArchive('encrypted.zip',lEntries);
  lRC:=UnzipFile('encrypted.zip','err_core/secret.txt',0,0,0);
  AssertEquals('Encrypted entry returns unzip_Encrypted',unzip_Encrypted,lRC);

  { Unsupported compression method }
  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='bzip2.bin';
  lEntries[0].Content:='data';
  lEntries[0].Method:=12;
  WriteZipArchive('unsupported.zip',lEntries);
  lRC:=UnzipFile('unsupported.zip','err_core/bzip2.bin',0,0,0);
  AssertEquals('Unsupported method returns unzip_NotSupported',unzip_NotSupported,lRC);
end;

procedure TTestUnzip.TestOS2EAStored;
var
  lZipFile: AnsiString;
  lExpectedEA: TBytes;
  lCount: LongInt;
begin
  lExpectedEA:=BuildSampleOS2FEA2List;
  lZipFile:='os2ea_stored.zip';
  WriteOS2EAZip(lZipFile,'stored.bin',False,lExpectedEA,0);

  ForceDirectories('out');
  SetUnZipOS2EAProc(@HandleOS2EA);
  lCount:=FileUnzip(PAnsiChar(lZipFile),'out',AllFiles,nil,nil);
  AssertEquals('FileUnzip count',1,lCount);
  AssertTrue('Stored file extracted',FileExists('out'+DirectorySeparator+'stored.bin'));
  AssertEquals('Stored file content','hello',ReadFileText('out'+DirectorySeparator+'stored.bin'));
  AssertEquals('OS2 EA callback count',1,GOS2EACount);
  AssertEquals('OS2 EA byte length',Length(lExpectedEA),Length(GLastOS2EAData));
  AssertTrue('OS2 EA bytes match',CompareByte(lExpectedEA[0],GLastOS2EAData[0],Length(lExpectedEA))=0);
{$IFDEF OS2}
  AssertOS2PathHasEAs('out'+DirectorySeparator+'stored.bin');
{$ENDIF}
end;

procedure TTestUnzip.TestOS2EADeflated;
var
  lZipFile, lDirZip: AnsiString;
  lExpectedEA: TBytes;
  lCount: LongInt;
begin
  lExpectedEA:=BuildSampleOS2FEA2List;
  lZipFile:='os2ea_deflated.zip';
  WriteOS2EAZip(lZipFile,'deflated.bin',False,lExpectedEA,8);

  ForceDirectories('out');
  SetUnZipOS2EAProc(@HandleOS2EA);
  lCount:=FileUnzip(PAnsiChar(lZipFile),'out',AllFiles,nil,nil);
  AssertEquals('Deflated FileUnzip count',1,lCount);
  AssertTrue('Deflated file extracted',FileExists('out'+DirectorySeparator+'deflated.bin'));
  AssertEquals('Deflated file content','hello',ReadFileText('out'+DirectorySeparator+'deflated.bin'));
  AssertEquals('Deflated EA callback count',1,GOS2EACount);
  AssertEquals('Deflated EA length',Length(lExpectedEA),Length(GLastOS2EAData));
  AssertTrue('Deflated EA bytes match',CompareByte(lExpectedEA[0],GLastOS2EAData[0],Length(lExpectedEA))=0);
{$IFDEF OS2}
  AssertOS2PathHasEAs('out'+DirectorySeparator+'deflated.bin');
{$ENDIF}

  { Directory entry with deflated EA }
  GOS2EACount:=0;
  GLastOS2EAData:=nil;
  lDirZip:='os2ea_dir.zip';
  WriteOS2EAZip(lDirZip,'eadir/',True,lExpectedEA,8);
  lCount:=FileUnzip(PAnsiChar(lDirZip),'out',AllFiles,nil,nil);
  AssertEquals('Directory FileUnzip count',1,lCount);
  AssertTrue('EA directory created',DirectoryExists('out'+DirectorySeparator+'eadir'));
  AssertEquals('Directory EA callback count',1,GOS2EACount);
  AssertEquals('Directory EA length',Length(lExpectedEA),Length(GLastOS2EAData));
  AssertTrue('Directory EA bytes match',CompareByte(lExpectedEA[0],GLastOS2EAData[0],Length(lExpectedEA))=0);
{$IFDEF OS2}
  AssertOS2PathHasEAs('out'+DirectorySeparator+'eadir');
{$ENDIF}

  { NoRecurseDirs skips directory EA callback }
  GOS2EACount:=0;
  GLastOS2EAData:=nil;
  RemoveDir('out'+DirectorySeparator+'eadir');
  SetNoRecurseDirs(True);
  lCount:=FileUnzip(PAnsiChar(lDirZip),'out',AllFiles,nil,nil);
  AssertEquals('NoRecurseDirs FileUnzip count',1,lCount);
  AssertFalse('NoRecurseDirs does not create directory',DirectoryExists('out'+DirectorySeparator+'eadir'));
  AssertEquals('NoRecurseDirs skips directory EA callback',0,GOS2EACount);
end;

procedure TTestUnzip.TestOS2EAErrors;
var
  lZipFile: AnsiString;
  lGoodEA, lBadEA: TBytes;
  lRC: LongInt;
begin
  lGoodEA:=BuildSampleOS2FEA2List;
  ForceDirectories('err');

  { Bad CRC }
  lZipFile:='os2ea_badcrc.zip';
  WriteOS2EAZip(lZipFile,'badcrc.bin',False,lGoodEA,8,0,False,$DEADBEEF,True);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/badcrc.bin',0,0,0);
  AssertEquals('Bad EA CRC returns unzip_CRCErr',unzip_CRCErr,lRC);

  { Mismatched BSize (stored) }
  lZipFile:='os2ea_badsize0.zip';
  WriteOS2EAZip(lZipFile,'badsize0.bin',False,lGoodEA,0,Length(lGoodEA)+4,True);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/badsize0.bin',0,0,0);
  AssertEquals('Mismatched stored BSize returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Mismatched BSize (deflated, smaller) }
  lZipFile:='os2ea_badsize8s.zip';
  WriteOS2EAZip(lZipFile,'badsize8s.bin',False,lGoodEA,8,Length(lGoodEA)-4,True);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/badsize8s.bin',0,0,0);
  AssertEquals('Smaller deflated BSize returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Mismatched BSize (deflated, larger) }
  lZipFile:='os2ea_badsize8b.zip';
  WriteOS2EAZip(lZipFile,'badsize8b.bin',False,lGoodEA,8,Length(lGoodEA)+4,True);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/badsize8b.bin',0,0,0);
  AssertEquals('Larger deflated BSize returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Corrupt deflate stream }
  lZipFile:='os2ea_corruptdef.zip';
  WriteOS2EAZip(lZipFile,'corruptdef.bin',False,lGoodEA,8,0,False,0,False,False,True);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/corruptdef.bin',0,0,0);
  AssertEquals('Corrupt deflated EA returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Unsupported CType (6 = Implode) }
  lZipFile:='os2ea_badctype.zip';
  WriteOS2EAZip(lZipFile,'badctype.bin',False,lGoodEA,6);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/badctype.bin',0,0,0);
  AssertEquals('Unsupported EA CType returns unzip_NotSupported',unzip_NotSupported,lRC);

  { Disabling ExtractOS2ExtendedAttributes skips $0009 cleanly }
  SetExtractOS2ExtendedAttributes(False);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/badctype.bin',0,0,0);
  SetExtractOS2ExtendedAttributes(True);
  AssertEquals('Disabled EA extraction returns unzip_Ok',unzip_Ok,lRC);
  AssertEquals('Disabled EA file content','hello',ReadFileText('err'+DirectorySeparator+'badctype.bin'));

  { Truncated local $0009 header }
  lZipFile:='os2ea_trunc.zip';
  WriteOS2EAZip(lZipFile,'trunc.bin',False,lGoodEA,0,0,False,0,False,True);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/trunc.bin',0,0,0);
  AssertEquals('Truncated $0009 header returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Malformed FEA2LIST: cbList in 5..7 }
  lBadEA:=nil;
  SetLength(lBadEA,6);
  FillChar(lBadEA[0],Length(lBadEA),0);
  lBadEA[0]:=6;
  lZipFile:='os2ea_smallcb.zip';
  WriteOS2EAZip(lZipFile,'smallcb.bin',False,lBadEA,0);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/smallcb.bin',0,0,0);
  AssertEquals('FEA2LIST cbList=6 returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Malformed FEA2LIST: cbList exceeds buffer }
  lBadEA:=Copy(lGoodEA);
  lBadEA[0]:=$FF;
  lZipFile:='os2ea_badcb.zip';
  WriteOS2EAZip(lZipFile,'badcb.bin',False,lBadEA,8);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/badcb.bin',0,0,0);
  AssertEquals('FEA2LIST cbList out of bounds returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Malformed FEA2LIST: empty EA name }
  lBadEA:=Copy(lGoodEA);
  lBadEA[4+5]:=0;
  lBadEA[4+8]:=0;
  lZipFile:='os2ea_emptyname.zip';
  WriteOS2EAZip(lZipFile,'emptyname.bin',False,lBadEA,8);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/emptyname.bin',0,0,0);
  AssertEquals('FEA2LIST empty name returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Malformed FEA2LIST: missing NUL terminator }
  lBadEA:=Copy(lGoodEA);
  lBadEA[4+8+3]:=Ord('X');
  lZipFile:='os2ea_nonul.zip';
  WriteOS2EAZip(lZipFile,'nonul.bin',False,lBadEA,8);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/nonul.bin',0,0,0);
  AssertEquals('FEA2LIST missing NUL returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);

  { Malformed FEA2LIST: overlapping oNextEntryOffset }
  lBadEA:=Copy(lGoodEA);
  lBadEA[4]:=4;
  lZipFile:='os2ea_badnext.zip';
  WriteOS2EAZip(lZipFile,'badnext.bin',False,lBadEA,8);
  lRC:=UnzipFile(PAnsiChar(lZipFile),'err/badnext.bin',0,0,0);
  AssertEquals('FEA2LIST overlapping oNextEntryOffset returns unzip_ZipFileErr',unzip_ZipFileErr,lRC);
end;

procedure TTestUnzip.TestOS2LongNameMapping;
var
  lEntries: array[0..7] of TZipEntrySpec;
  lCount: LongInt;
  lLongName: AnsiString;
begin
  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='short.txt';
  lEntries[0].Content:='c0';
  lEntries[0].Method:=0;

  lEntries[1].Name:='very_long_filename.txt';
  lEntries[1].Content:='c1';
  lEntries[1].Method:=8;

  lEntries[2].Name:='doc.html';
  lEntries[2].Content:='c2';
  lEntries[2].Method:=0;

  lEntries[3].Name:='archive.tar.gz';
  lEntries[3].Content:='c3';
  lEntries[3].Method:=8;

  lEntries[4].Name:='my file+a=b[1].jpeg';
  lEntries[4].Content:='c4';
  lEntries[4].Method:=0;

  lEntries[5].Name:='.gitignore';
  lEntries[5].Content:='c5';
  lEntries[5].Method:=0;

  lEntries[6].Name:='trailing.';
  lEntries[6].Content:='c6';
  lEntries[6].Method:=0;

  lEntries[7].Name:='aux.txt';
  lEntries[7].Content:='c7';
  lEntries[7].Method:=0;

  WriteZipArchive('longnames.zip',lEntries);

  ForceDirectories('out_ln');
  SetUnZipOS2EAProc(@HandleOS2EA);
  AssertFalse('Default ForceOS2LongNameEA is False',SetForceOS2LongNameEA(True));
  lCount:=FileUnzip('longnames.zip','out_ln',AllFiles,nil,nil);
  AssertEquals('Mapped long names extract count',8,lCount);

  { Valid 8.3 name is untouched and emits no .LONGNAME EA }
  AssertEquals('short.txt content','c0',ReadFileText('out_ln'+DirectorySeparator+'short.txt'));
  AssertFalse('short.txt has no .LONGNAME EA',
    FindLoggedLongName('out_ln'+DirectorySeparator+'short.txt',lLongName));

  { Mapped 8.3 names exist with expected contents and .LONGNAME EAs }
  AssertEquals('VERY_LON.TXT content','c1',ReadFileText('out_ln'+DirectorySeparator+'VERY_LON.TXT'));
  AssertTrue('VERY_LON.TXT .LONGNAME logged',
    FindLoggedLongName('out_ln'+DirectorySeparator+'VERY_LON.TXT',lLongName));
  AssertEquals('VERY_LON.TXT .LONGNAME value','very_long_filename.txt',lLongName);

  AssertEquals('DOC.HTM content','c2',ReadFileText('out_ln'+DirectorySeparator+'DOC.HTM'));
  AssertTrue('DOC.HTM .LONGNAME logged',
    FindLoggedLongName('out_ln'+DirectorySeparator+'DOC.HTM',lLongName));
  AssertEquals('DOC.HTM .LONGNAME value','doc.html',lLongName);

  AssertEquals('ARCHIVE_.GZ content','c3',ReadFileText('out_ln'+DirectorySeparator+'ARCHIVE_.GZ'));
  AssertTrue('ARCHIVE_.GZ .LONGNAME logged',
    FindLoggedLongName('out_ln'+DirectorySeparator+'ARCHIVE_.GZ',lLongName));
  AssertEquals('ARCHIVE_.GZ .LONGNAME value','archive.tar.gz',lLongName);

  AssertEquals('MY_FILE_.JPE content','c4',ReadFileText('out_ln'+DirectorySeparator+'MY_FILE_.JPE'));
  AssertTrue('MY_FILE_.JPE .LONGNAME logged',
    FindLoggedLongName('out_ln'+DirectorySeparator+'MY_FILE_.JPE',lLongName));
  AssertEquals('MY_FILE_.JPE .LONGNAME value','my file+a=b[1].jpeg',lLongName);

  AssertEquals('_GITIGNO content','c5',ReadFileText('out_ln'+DirectorySeparator+'_GITIGNO'));
  AssertTrue('_GITIGNO .LONGNAME logged',
    FindLoggedLongName('out_ln'+DirectorySeparator+'_GITIGNO',lLongName));
  AssertEquals('_GITIGNO .LONGNAME value','.gitignore',lLongName);

  AssertEquals('TRAILING content','c6',ReadFileText('out_ln'+DirectorySeparator+'TRAILING'));
  AssertTrue('TRAILING .LONGNAME logged',
    FindLoggedLongName('out_ln'+DirectorySeparator+'TRAILING',lLongName));
  AssertEquals('TRAILING .LONGNAME value','trailing.',lLongName);

  AssertEquals('AUX_.TXT content','c7',ReadFileText('out_ln'+DirectorySeparator+'AUX_.TXT'));
  AssertTrue('AUX_.TXT .LONGNAME logged',
    FindLoggedLongName('out_ln'+DirectorySeparator+'AUX_.TXT',lLongName));
  AssertEquals('AUX_.TXT .LONGNAME value','aux.txt',lLongName);

  AssertEquals('Total .LONGNAME EA callbacks (7 mapped, 1 valid 8.3)',7,GOS2EACount);
{$IFDEF OS2}
  AssertOS2PathLongName('out_ln'+DirectorySeparator+'VERY_LON.TXT','very_long_filename.txt');
  AssertOS2PathLongName('out_ln'+DirectorySeparator+'ARCHIVE_.GZ','archive.tar.gz');
{$ENDIF}

  { Disabling ForceOS2LongNameEA restores native long filename extraction on LFN hosts }
{$IFNDEF OS2}
  AssertTrue('Previous ForceOS2LongNameEA was True',SetForceOS2LongNameEA(False));
  GOS2EACount:=0;
  GOS2EALog:=nil;
  ForceDirectories('out_lfn');
  lCount:=FileUnzip('longnames.zip','out_lfn','very_long_filename.txt',nil,nil);
  AssertEquals('Native LFN extract count',1,lCount);
  AssertEquals('Native LFN content','c1',
    ReadFileText('out_lfn'+DirectorySeparator+'very_long_filename.txt'));
  AssertEquals('No .LONGNAME EA emitted on native LFN',0,GOS2EACount);
{$ENDIF}
end;

procedure TTestUnzip.TestOS2LongNameDirsAndCollisions;
var
  lEntries: array[0..6] of TZipEntrySpec;
  lCount: LongInt;
  lLongName: AnsiString;
  lStream: TFileStream;
  lText: AnsiString;
  lOutDir: AnsiString;
begin
  FillChar(lEntries,SizeOf(lEntries),0);
  { Nested long dirs without explicit preceding dir entries }
  lEntries[0].Name:='long_directory_one/sub_long_dir/long_file_alpha.txt';
  lEntries[0].Content:='alpha';
  lEntries[0].Method:=8;

  { Colliding second long file in the SAME long directory }
  lEntries[1].Name:='long_directory_one/sub_long_dir/long_file_beta.txt';
  lEntries[1].Content:='beta';
  lEntries[1].Method:=0;

  { Colliding second long directory }
  lEntries[2].Name:='long_directory_two/inside_second.txt';
  lEntries[2].Content:='second';
  lEntries[2].Method:=8;

  { Explicit directory entry for already-created colliding directory }
  lEntries[3].Name:='long_directory_two/';
  lEntries[3].Content:='';
  lEntries[3].Method:=0;
  lEntries[3].Attr:=$10;

  { Native 8.3 file followed by long file whose base 8.3 collides with it }
  lEntries[4].Name:='COLLIDE_.TXT';
  lEntries[4].Content:='native83';
  lEntries[4].Method:=0;

  lEntries[5].Name:='collide_long.txt';
  lEntries[5].Content:='mapped_long';
  lEntries[5].Method:=0;

  { Third colliding file in first subdir }
  lEntries[6].Name:='long_directory_one/sub_long_dir/long_file_gamma.txt';
  lEntries[6].Content:='gamma';
  lEntries[6].Method:=0;

  WriteZipArchive('longdirs.zip',lEntries);

  { Target directory itself already exists with a long name: must NOT be remapped }
  lOutDir:='existing_long_target_dir';
  ForceDirectories(lOutDir);
  SetUnZipOS2EAProc(@HandleOS2EA);
  SetForceOS2LongNameEA(True);
  lCount:=FileUnzip('longdirs.zip',PAnsiChar(lOutDir),AllFiles,nil,nil);
  AssertEquals('Nested long dirs extract count',7,lCount);

  { Verify mapped directory tree and contents }
  AssertTrue('First long dir mapped to LONG_DIR',
    DirectoryExists(lOutDir+DirectorySeparator+'LONG_DIR'));
  AssertTrue('Nested sub dir mapped to SUB_LONG',
    DirectoryExists(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'));
  AssertTrue('Second colliding dir mapped to LONG_D~1',
    DirectoryExists(lOutDir+DirectorySeparator+'LONG_D~1'));

  AssertEquals('alpha content','alpha',
    ReadFileText(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator+'LONG_FIL.TXT'));
  AssertEquals('beta content','beta',
    ReadFileText(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator+'LONG_F~1.TXT'));
  AssertEquals('gamma content','gamma',
    ReadFileText(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator+'LONG_F~2.TXT'));
  AssertEquals('second content','second',
    ReadFileText(lOutDir+DirectorySeparator+'LONG_D~1'+DirectorySeparator+'INSIDE_S.TXT'));
  AssertEquals('native 8.3 content preserved','native83',
    ReadFileText(lOutDir+DirectorySeparator+'COLLIDE_.TXT'));
  AssertEquals('colliding long file disambiguated','mapped_long',
    ReadFileText(lOutDir+DirectorySeparator+'COLLID~1.TXT'));

  { Verify .LONGNAME EAs for directories and files }
  AssertTrue('LONG_DIR .LONGNAME logged',
    FindLoggedLongName(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator,lLongName));
  AssertEquals('LONG_DIR .LONGNAME','long_directory_one',lLongName);

  AssertTrue('SUB_LONG .LONGNAME logged',
    FindLoggedLongName(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator,lLongName));
  AssertEquals('SUB_LONG .LONGNAME','sub_long_dir',lLongName);

  AssertTrue('LONG_D~1 .LONGNAME logged',
    FindLoggedLongName(lOutDir+DirectorySeparator+'LONG_D~1'+DirectorySeparator,lLongName));
  AssertEquals('LONG_D~1 .LONGNAME','long_directory_two',lLongName);

  AssertTrue('LONG_F~1.TXT .LONGNAME logged',
    FindLoggedLongName(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator+'LONG_F~1.TXT',lLongName));
  AssertEquals('LONG_F~1.TXT .LONGNAME','long_file_beta.txt',lLongName);

  AssertTrue('COLLID~1.TXT .LONGNAME logged',
    FindLoggedLongName(lOutDir+DirectorySeparator+'COLLID~1.TXT',lLongName));
  AssertEquals('COLLID~1.TXT .LONGNAME','collide_long.txt',lLongName);

{$IFDEF OS2}
  AssertOS2PathLongName(lOutDir+DirectorySeparator+'LONG_DIR','long_directory_one');
  AssertOS2PathLongName(lOutDir+DirectorySeparator+'LONG_D~1','long_directory_two');
  AssertOS2PathLongName(lOutDir+DirectorySeparator+'COLLID~1.TXT','collide_long.txt');
{$ENDIF}

  { Overwrite prompt matches existing mapped file by .LONGNAME without creating ~3 duplicate }
  lStream:=TFileStream.Create(
    lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator+'LONG_F~1.TXT',
    fmCreate);
  try
    lText:='modified_beta';
    lStream.WriteBuffer(lText[1],Length(lText));
  finally
    lStream.Free;
  end;
  GQuestionCount:=0;
  GQuestionAnswer:=False;
  lCount:=FileUnzip('longdirs.zip',PAnsiChar(lOutDir),AllFiles,nil,@HandleQuestion);
  AssertEquals('Re-extract with decline overwrite count',7,lCount);
  AssertTrue('Question callback invoked for mapped existing files',GQuestionCount>=6);
  AssertEquals('Declined mapped file preserved','modified_beta',
    ReadFileText(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator+'LONG_F~1.TXT'));
  AssertFalse('No spurious LONG_F~3.TXT created',
    FileExists(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator+'LONG_F~3.TXT'));

  { Overwrite allowed updates existing mapped file in place }
  GQuestionCount:=0;
  GQuestionAnswer:=True;
  lCount:=FileUnzip('longdirs.zip',PAnsiChar(lOutDir),AllFiles,nil,@HandleQuestion);
  AssertEquals('Re-extract with allow overwrite count',7,lCount);
  AssertEquals('Allowed overwrite restored beta content','beta',
    ReadFileText(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator+'LONG_F~1.TXT'));
  AssertFalse('Still no spurious LONG_F~3.TXT',
    FileExists(lOutDir+DirectorySeparator+'LONG_DIR'+DirectorySeparator+'SUB_LONG'+DirectorySeparator+'LONG_F~3.TXT'));

  { NoRecurseDirs flattens long files to 8.3 and skips long directory entries }
  ForceDirectories('out_ln_flat');
  GOS2EACount:=0;
  GOS2EALog:=nil;
  SetNoRecurseDirs(True);
  lCount:=FileUnzip('longdirs.zip','out_ln_flat',AllFiles,nil,nil);
  SetNoRecurseDirs(False);
  AssertEquals('NoRecurseDirs long extract count',7,lCount);
  AssertFalse('NoRecurseDirs does not create LONG_DIR',
    DirectoryExists('out_ln_flat'+DirectorySeparator+'LONG_DIR'));
  AssertFalse('NoRecurseDirs does not create LONG_D~1',
    DirectoryExists('out_ln_flat'+DirectorySeparator+'LONG_D~1'));
  AssertEquals('Flattened alpha content','alpha',
    ReadFileText('out_ln_flat'+DirectorySeparator+'LONG_FIL.TXT'));
  AssertEquals('Flattened beta content','beta',
    ReadFileText('out_ln_flat'+DirectorySeparator+'LONG_F~1.TXT'));
  AssertTrue('Flattened beta .LONGNAME logged',
    FindLoggedLongName('out_ln_flat'+DirectorySeparator+'LONG_F~1.TXT',lLongName));
  AssertEquals('Flattened beta .LONGNAME','long_file_beta.txt',lLongName);
end;

procedure TTestUnzip.TestOS2LongNameWithOS2EA;
var
  lExpectedEA: TBytes;
  lEntries: array[0..0] of TZipEntrySpec;
  lCount, lRC: LongInt;
  lLongName: AnsiString;
begin
  lExpectedEA:=BuildSampleOS2FEA2List;
  WriteOS2EAZip('long_with_ea.zip','very_long_ea_file.txt',False,lExpectedEA,8);
  WriteOS2EAZip('long_dir_with_ea.zip','very_long_ea_dir/',True,lExpectedEA,8);

  ForceDirectories('out_lnea');
  SetUnZipOS2EAProc(@HandleOS2EA);
  SetForceOS2LongNameEA(True);

  { File with both $0009 EA and mapped long filename }
  lCount:=FileUnzip('long_with_ea.zip','out_lnea',AllFiles,nil,nil);
  AssertEquals('Long file with $0009 EA extract count',1,lCount);
  AssertEquals('Long file content','hello',
    ReadFileText('out_lnea'+DirectorySeparator+'VERY_LON.TXT'));
  AssertEquals('Both $0009 EA and .LONGNAME EA delivered',2,GOS2EACount);
  AssertEquals('First callback path is mapped 8.3 path',
    'out_lnea'+DirectorySeparator+'VERY_LON.TXT',GOS2EALog[0].Path);
  AssertEquals('First callback is $0009 EA length',Length(lExpectedEA),Length(GOS2EALog[0].Data));
  AssertTrue('First callback is $0009 EA bytes',
    CompareByte(lExpectedEA[0],GOS2EALog[0].Data[0],Length(lExpectedEA))=0);
  AssertEquals('Second callback path is mapped 8.3 path',
    'out_lnea'+DirectorySeparator+'VERY_LON.TXT',GOS2EALog[1].Path);
  AssertTrue('Second callback is .LONGNAME EA',
    ExtractLongNameEA(GOS2EALog[1].Data,lLongName));
  AssertEquals('Second callback .LONGNAME value','very_long_ea_file.txt',lLongName);
{$IFDEF OS2}
  AssertOS2PathHasEAs('out_lnea'+DirectorySeparator+'VERY_LON.TXT');
  AssertOS2PathLongName('out_lnea'+DirectorySeparator+'VERY_LON.TXT','very_long_ea_file.txt');
{$ENDIF}

  { Directory with both $0009 EA and mapped long dirname }
  GOS2EACount:=0;
  GOS2EALog:=nil;
  lCount:=FileUnzip('long_dir_with_ea.zip','out_lnea',AllFiles,nil,nil);
  AssertEquals('Long dir with $0009 EA extract count',1,lCount);
  AssertTrue('Mapped long dir exists',DirectoryExists('out_lnea'+DirectorySeparator+'VERY_LON'));
  AssertEquals('Dir received both $0009 EA and .LONGNAME EA',2,GOS2EACount);
  AssertEquals('Dir first callback is $0009 EA',Length(lExpectedEA),Length(GOS2EALog[0].Data));
  AssertTrue('Dir second callback is .LONGNAME EA',
    ExtractLongNameEA(GOS2EALog[1].Data,lLongName));
  AssertEquals('Dir .LONGNAME value','very_long_ea_dir',lLongName);
{$IFDEF OS2}
  AssertOS2PathHasEAs('out_lnea'+DirectorySeparator+'VERY_LON');
  AssertOS2PathLongName('out_lnea'+DirectorySeparator+'VERY_LON','very_long_ea_dir');
{$ENDIF}

  { Corrupt CRC long file is erased and emits no .LONGNAME EA }
  GOS2EACount:=0;
  GOS2EALog:=nil;
  FillChar(lEntries,SizeOf(lEntries),0);
  lEntries[0].Name:='corrupt_long_filename.txt';
  lEntries[0].Content:='bad crc payload';
  lEntries[0].Method:=8;
  lEntries[0].CorruptCRC:=True;
  WriteZipArchive('long_badcrc.zip',lEntries);
  lRC:=UnzipFile('long_badcrc.zip','out_lnea/corrupt_long_filename.txt',0,0,0);
  AssertEquals('Corrupt CRC long file returns unzip_CRCErr',unzip_CRCErr,lRC);
  AssertFalse('Corrupt mapped file erased',
    FileExists('out_lnea'+DirectorySeparator+'CORRUPT_.TXT'));
  AssertEquals('Corrupt file emits no .LONGNAME EA',0,GOS2EACount);

  { Disabling EA extraction still maps and extracts long files cleanly }
  SetUnZipOS2EAProc(nil);
  SetExtractOS2ExtendedAttributes(False);
  ForceDirectories('out_noea');
  lCount:=FileUnzip('long_with_ea.zip','out_noea',AllFiles,nil,nil);
  SetExtractOS2ExtendedAttributes(True);
  AssertEquals('Disabled EA long file extract count',1,lCount);
  AssertEquals('Disabled EA long file content','hello',
    ReadFileText('out_noea'+DirectorySeparator+'VERY_LON.TXT'));
end;

var
  Application: TTestRunner;

begin
  RegisterTest(TTestUnzip);
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testunzip';
  Application.Run;
  Application.Free;
end.
