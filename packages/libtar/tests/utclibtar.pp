{ TTarWriter and TTarArchive of libtar on GNU, long-name and PAX archives }
unit UTCLibTar;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, libtar, fpcunit, testregistry;

type

  { TTestLibTar }

  TTestLibTar = class(TTestCase)
  private
    FStream: TMemoryStream;
    procedure LoadArchive(const aData; aSize: Integer);
    procedure WriteArchive(aWithLongName: Boolean);
    procedure CheckArchive(aExpectedCount: Integer; aWithLongName: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // Writes two files, a directory and a symbolic link and reads them back.
    procedure TestWriteRead;
    // Reads two files, a directory and a symbolic link from a GNU tar archive.
    procedure TestReadGnuArchive;
    // Writes a file with a path longer than 100 characters and reads it back.
    procedure TestWriteReadLongName;
    // Reads a file with a path longer than 100 characters from a PAX header.
    procedure TestReadLongName;
    // Reads a PAX archive with a global header and a file name longer than 100 characters.
    procedure TestReadPaxArchive;
  end;

implementation

const
  Content1 = 'Hello, World!';
  Content2 = 'Some data in a subdirectory';
  Content5 = 'Content of file with long path';
  LinkTarget = 'hello.txt';
  DirName = 'hello.txt';
  PaxDirName = 'pax_demo/';
  PaxSample = 'pax_demo/sample.txt';
  PaxSampleContent = 'Hello, PAX headers!'#10;
  PaxLongName = 'pax_demo/this_is_a_very_long_filename_that_demonstrates_how_pax_format_handles_names_exceeding_the_traditional_100_character_limit_in_ustar_format_which_is_quite_useful.txt';
  PaxLongContent = 'This file has a very long name!'#10;

  {$i libtar2data.inc}
  {$i libtar4data.inc}
  {$i libtar5data.inc}

// The 156 character path of the long-name file
function LongName: AnsiString;

begin
  Result:='very/deep/directory/structure/with/many/levels/'+StringOfChar('x', 100)+'/file.txt';
end;


procedure TTestLibTar.SetUp;

begin
  FStream:=TMemoryStream.Create;
end;


procedure TTestLibTar.TearDown;

begin
  FreeAndNil(FStream);
end;


procedure TTestLibTar.LoadArchive(const aData; aSize: Integer);

begin
  FStream.WriteBuffer(aData, aSize);
  FStream.Position:=0;
end;


procedure TTestLibTar.WriteArchive(aWithLongName: Boolean);

var
  lWriter: TTarWriter;

begin
  lWriter:=TTarWriter.Create(FStream);
  try
    lWriter.Permissions:=[tpReadByOwner, tpWriteByOwner, tpReadByGroup, tpReadByOther];
    lWriter.AddString(Content1, 'hello.txt', Now);
    lWriter.AddString(Content2, 'subdir/data.txt', Now);
    lWriter.AddDir(DirName, Now);
    lWriter.AddSymbolicLink('link.txt', LinkTarget, Now);
    if aWithLongName then
      lWriter.AddString(Content5, LongName, Now);
    lWriter.Finalize;
  finally
    lWriter.Free;
  end;
  FStream.Position:=0;
end;


procedure TTestLibTar.CheckArchive(aExpectedCount: Integer; aWithLongName: Boolean);

var
  lArchive: TTarArchive;
  lRec: TTarDirRec;
  lCount: Integer;
  lContent: RawByteString;

begin
  lCount:=0;
  lArchive:=TTarArchive.Create(FStream);
  try
    while lArchive.FindNext(lRec) do
      begin
        Inc(lCount);
        AssertTrue('Checksum of '+lRec.Name, lRec.ChecksumOK);
        case lRec.FileType of
          ftSymbolicLink:
            AssertEquals('Link target of '+lRec.Name, LinkTarget, lRec.LinkName);
          ftDirectory:
            AssertEquals('Directory name', DirName, lRec.Name);
          ftNormal:
            begin
              lContent:=lArchive.ReadFile;
              if lRec.Name='hello.txt' then
                AssertEquals('Content of hello.txt', Content1, lContent)
              else if lRec.Name='subdir/data.txt' then
                AssertEquals('Content of subdir/data.txt', Content2, lContent)
              else if aWithLongName and (lRec.Name=LongName) then
                AssertEquals('Content of the long-name file', Content5, lContent)
              else
                Fail('Unexpected entry '+lRec.Name);
            end;
        else
          ;
        end;
      end;
  finally
    lArchive.Free;
  end;
  AssertEquals('Number of entries', aExpectedCount, lCount);
end;


procedure TTestLibTar.TestWriteRead;

begin
  WriteArchive(False);
  CheckArchive(4, False);
end;


procedure TTestLibTar.TestReadGnuArchive;

begin
  LoadArchive(libtar2_tar, SizeOf(libtar2_tar));
  CheckArchive(4, False);
end;


procedure TTestLibTar.TestWriteReadLongName;

begin
  WriteArchive(True);
  CheckArchive(5, True);
end;


procedure TTestLibTar.TestReadLongName;

begin
  LoadArchive(libtar4_tar, SizeOf(libtar4_tar));
  CheckArchive(5, True);
end;


procedure TTestLibTar.TestReadPaxArchive;

var
  lArchive: TTarArchive;
  lRec: TTarDirRec;
  lCount: Integer;
  lContent: RawByteString;

begin
  LoadArchive(libtar5_tar, SizeOf(libtar5_tar));
  lCount:=0;
  lArchive:=TTarArchive.Create(FStream);
  try
    while lArchive.FindNext(lRec) do
      begin
        Inc(lCount);
        AssertTrue('Checksum of '+lRec.Name, lRec.ChecksumOK);
        if lRec.FileType=ftDirectory then
          AssertEquals('Directory name', PaxDirName, lRec.Name)
        else if lRec.FileType=ftNormal then
          begin
            lContent:=lArchive.ReadFile;
            if lRec.Name=PaxSample then
              AssertEquals('Content of '+PaxSample, PaxSampleContent, lContent)
            else if lRec.Name=PaxLongName then
              AssertEquals('Content of the long-name file', PaxLongContent, lContent)
            else
              Fail('Unexpected entry '+lRec.Name);
          end;
      end;
  finally
    lArchive.Free;
  end;
  AssertEquals('Number of entries', 3, lCount);
end;


initialization
  RegisterTest(TTestLibTar);
end.
