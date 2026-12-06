{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    Line coverage of a program: executable lines from objdump, executed lines from valgrind callgrind.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpCoverage;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes;
{$ENDIF FPC_DOTTEDUNITS}

type
  ECoverage = class(Exception);

  // Set of line numbers per source file name.
  TCoverageLineSet = class
  private
    FFiles: TStringList;
    function GetFileCount: Integer;
    function GetFileName(aIndex: Integer): String;
    function GetLines(aIndex: Integer): TBits;
  public
    constructor Create;
    destructor Destroy; override;
    // Removes all files and lines.
    procedure Clear;
    // Adds line aLine of file aFileName.
    procedure Add(const aFileName: String; aLine: Integer);
    // Returns True when line aLine of file aFileName is in the set.
    function Contains(const aFileName: String; aLine: Integer): Boolean;
    // Returns the index of file aFileName, or -1.
    function IndexOfFile(const aFileName: String): Integer;
    // Number of files in the set.
    property FileCount: Integer read GetFileCount;
    // File names, sorted.
    property FileNames[aIndex: Integer]: String read GetFileName;
    // Lines of each file: bit N is set when line N is in the set.
    property Lines[aIndex: Integer]: TBits read GetLines;
  end;

  // Coverage of one source file.
  TFileCoverage = record
    FileName: String;
    Total: Integer;
    Covered: Integer;
    Missing: array of Integer;
  end;
  TFileCoverageArray = array of TFileCoverage;

  // Line coverage of the files in SourceDir by a test program.
  TLineCoverage = class
  private
    FTestProgram: String;
    FArguments: TStrings;
    FObjdumpPath: String;
    FValgrindPath: String;
    FSourceDir: String;
    FTempDir: String;
    FExecutable: TCoverageLineSet;
    FExecuted: TCoverageLineSet;
    FSourceFiles: TStringList;
    FResults: TFileCoverageArray;
    FTotalLines: Integer;
    FCoveredLines: Integer;
    FTestOutput: String;
    FTestExitCode: Integer;
    procedure SetArguments(aValue: TStrings);
  protected
    // Runs aExecutable with aArguments; returns its standard output and exit code.
    procedure RunProcess(const aExecutable: String; aArguments: TStrings; out aOutput: String; out aExitCode: Integer); virtual;
    // Returns True when aFileName names a file in SourceDir; only the file name part is compared.
    function IsSourceFile(const aFileName: String): Boolean; virtual;
    // Fills aLines with the executable lines of the test program.
    procedure CollectExecutableLines(aLines: TCoverageLineSet); virtual;
    // Adds the lines of objdump --dwarf=decodedline output aOutput to aLines.
    procedure ParseLineTable(const aOutput: String; aLines: TCoverageLineSet); virtual;
    // Runs the test program and fills aLines with the executed lines.
    procedure CollectExecutedLines(aLines: TCoverageLineSet); virtual;
    // Fills aArguments with the valgrind command line that writes callgrind output to aOutputFile.
    procedure GetValgrindArguments(const aOutputFile: String; aArguments: TStrings); virtual;
    // Adds the lines of callgrind output file aFileName to aLines.
    procedure ParseCallgrindFile(const aFileName: String; aLines: TCoverageLineSet); virtual;
    // Computes Results, TotalLines and CoveredLines from ExecutableLines and ExecutedLines.
    procedure ComputeResults; virtual;
  public
    constructor Create; virtual;
    destructor Destroy; override;
    // Measures the coverage; returns True when every executable line ran and the test program exited with 0.
    function Execute: Boolean; virtual;
    // Adds a per-file report, the uncovered lines and a total line to aReport.
    procedure WriteReport(aReport: TStrings); virtual;
    // Test program to measure.
    property TestProgram: String read FTestProgram write FTestProgram;
    // Command line arguments of the test program.
    property Arguments: TStrings read FArguments write SetArguments;
    // objdump executable; a name without a path is searched in PATH.
    property ObjdumpPath: String read FObjdumpPath write FObjdumpPath;
    // valgrind executable that runs the callgrind tool; a name without a path is searched in PATH.
    property ValgrindPath: String read FValgrindPath write FValgrindPath;
    // Directory with the source files to report on.
    property SourceDir: String read FSourceDir write FSourceDir;
    // Directory for the callgrind output file; empty means GetTempDir.
    property TempDir: String read FTempDir write FTempDir;
    // Executable lines found by the last Execute.
    property ExecutableLines: TCoverageLineSet read FExecutable;
    // Executed lines found by the last Execute.
    property ExecutedLines: TCoverageLineSet read FExecuted;
    // Coverage per source file, sorted by file name.
    property Results: TFileCoverageArray read FResults;
    // Number of executable lines in all source files.
    property TotalLines: Integer read FTotalLines;
    // Number of executed lines in all source files.
    property CoveredLines: Integer read FCoveredLines;
    // Standard output of the test program.
    property TestOutput: String read FTestOutput;
    // Exit code of the test program.
    property TestExitCode: Integer read FTestExitCode;
  end;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Process;
{$ELSE FPC_DOTTEDUNITS}
uses
  Process;
{$ENDIF FPC_DOTTEDUNITS}

{ TCoverageLineSet }

constructor TCoverageLineSet.Create;

begin
  inherited Create;
  FFiles := TStringList.Create;
  FFiles.Sorted := True;
  FFiles.Duplicates := dupError;
  FFiles.CaseSensitive := True;
  FFiles.OwnsObjects := True;
end;


destructor TCoverageLineSet.Destroy;

begin
  FFiles.Free;
  inherited Destroy;
end;


procedure TCoverageLineSet.Clear;

begin
  FFiles.Clear;
end;


procedure TCoverageLineSet.Add(const aFileName: String; aLine: Integer);

var
  lIndex: Integer;
  lBits: TBits;

begin
  if aLine < 0 then
    raise ECoverage.CreateFmt('Invalid line number %d for %s', [aLine, aFileName]);
  if not FFiles.Find(aFileName, lIndex) then
    lIndex := FFiles.AddObject(aFileName, TBits.Create);
  lBits := TBits(FFiles.Objects[lIndex]);
  if aLine >= lBits.Size then
    lBits.Size := aLine + 1;
  lBits.SetOn(aLine);
end;


function TCoverageLineSet.Contains(const aFileName: String; aLine: Integer): Boolean;

var
  lIndex: Integer;
  lBits: TBits;

begin
  Result := False;
  if (aLine < 0) or not FFiles.Find(aFileName, lIndex) then
    Exit;
  lBits := TBits(FFiles.Objects[lIndex]);
  Result := (aLine < lBits.Size) and lBits.Bits[aLine];
end;


function TCoverageLineSet.IndexOfFile(const aFileName: String): Integer;

begin
  if not FFiles.Find(aFileName, Result) then
    Result := -1;
end;


function TCoverageLineSet.GetFileCount: Integer;

begin
  Result := FFiles.Count;
end;


function TCoverageLineSet.GetFileName(aIndex: Integer): String;

begin
  Result := FFiles[aIndex];
end;


function TCoverageLineSet.GetLines(aIndex: Integer): TBits;

begin
  Result := TBits(FFiles.Objects[aIndex]);
end;


{ TLineCoverage }

constructor TLineCoverage.Create;

begin
  inherited Create;
  FArguments := TStringList.Create;
  FObjdumpPath := 'objdump';
  FValgrindPath := 'valgrind';
  FSourceDir := 'src';
  FExecutable := TCoverageLineSet.Create;
  FExecuted := TCoverageLineSet.Create;
  FSourceFiles := TStringList.Create;
  FSourceFiles.Sorted := True;
  FSourceFiles.CaseSensitive := True;
end;


destructor TLineCoverage.Destroy;

begin
  FSourceFiles.Free;
  FExecuted.Free;
  FExecutable.Free;
  FArguments.Free;
  inherited Destroy;
end;


procedure TLineCoverage.SetArguments(aValue: TStrings);

begin
  FArguments.Assign(aValue);
end;


procedure TLineCoverage.RunProcess(const aExecutable: String; aArguments: TStrings; out aOutput: String;
  out aExitCode: Integer);

var
  lProcess: TProcess;
  lExecutable, lErrors: String;

begin
  lExecutable := aExecutable;
  if ExtractFilePath(lExecutable) = '' then
    lExecutable := ExeSearch(lExecutable, GetEnvironmentVariable('PATH'));
  if (lExecutable = '') or not FileExists(lExecutable) then
    raise ECoverage.CreateFmt('Executable %s not found', [aExecutable]);
  lProcess := TProcess.Create(nil);
  try
    lProcess.Executable := lExecutable;
    lProcess.Parameters.Assign(aArguments);
    lProcess.Options := [poUsePipes];
    try
      lProcess.RunCommandLoop(aOutput, lErrors, aExitCode);
      aExitCode := lProcess.ExitCode;
    except
      on E: EProcess do
        raise ECoverage.CreateFmt('Cannot run %s: %s', [aExecutable, E.Message]);
    end;
  finally
    lProcess.Free;
  end;
end;


function TLineCoverage.IsSourceFile(const aFileName: String): Boolean;

var
  lName: String;
  lIndex: Integer;

begin
  lName := ExtractFileName(aFileName);
  if lName = '' then
    Exit(False);
  if FSourceFiles.Find(lName, lIndex) then
    Exit(FSourceFiles.Objects[lIndex] <> nil);
  Result := FileExists(IncludeTrailingPathDelimiter(FSourceDir) + lName);
  FSourceFiles.AddObject(lName, TObject(PtrUInt(Ord(Result))));
end;


procedure TLineCoverage.CollectExecutableLines(aLines: TCoverageLineSet);

var
  lArguments: TStringList;
  lOutput: String;
  lExitCode: Integer;

begin
  lArguments := TStringList.Create;
  try
    lArguments.Add('--dwarf=decodedline');
    lArguments.Add(FTestProgram);
    RunProcess(FObjdumpPath, lArguments, lOutput, lExitCode);
  finally
    lArguments.Free;
  end;
  if lExitCode <> 0 then
    raise ECoverage.CreateFmt('%s failed with exit code %d', [FObjdumpPath, lExitCode]);
  ParseLineTable(lOutput, aLines);
end;


procedure TLineCoverage.ParseLineTable(const aOutput: String; aLines: TCoverageLineSet);

var
  lText, lFields: TStringList;
  lLine: String;
  lExt: String;
  lNumber: Integer;

begin
  lText := TStringList.Create;
  lFields := TStringList.Create;
  try
    lText.Text := aOutput;
    lFields.Delimiter := ' ';
    lFields.StrictDelimiter := False;
    for lLine in lText do
      begin
      lFields.DelimitedText := lLine;
      if lFields.Count < 3 then
        Continue;
      lExt := LowerCase(ExtractFileExt(lFields[0]));
      if (lExt <> '.pp') and (lExt <> '.pas') and (lExt <> '.inc') then
        Continue;
      if not TryStrToInt(lFields[1], lNumber) or (lNumber <= 0) then
        Continue;
      if IsSourceFile(lFields[0]) then
        aLines.Add(ExtractFileName(lFields[0]), lNumber);
      end;
  finally
    lFields.Free;
    lText.Free;
  end;
end;


procedure TLineCoverage.GetValgrindArguments(const aOutputFile: String; aArguments: TStrings);

begin
  aArguments.Add('--command-line-only=yes');
  aArguments.Add('--tool=callgrind');
  aArguments.Add('--compress-pos=no');
  aArguments.Add('--compress-strings=no');
  aArguments.Add('--callgrind-out-file=' + aOutputFile);
  aArguments.Add(FTestProgram);
  aArguments.AddStrings(FArguments);
end;


procedure TLineCoverage.CollectExecutedLines(aLines: TCoverageLineSet);

var
  lArguments: TStringList;
  lDir, lOutputFile: String;

begin
  lDir := FTempDir;
  if lDir = '' then
    lDir := GetTempDir(False);
  lOutputFile := GetTempFileName(lDir, 'callgrind.');
  lArguments := TStringList.Create;
  try
    GetValgrindArguments(lOutputFile, lArguments);
    RunProcess(FValgrindPath, lArguments, FTestOutput, FTestExitCode);
    if not FileExists(lOutputFile) then
      raise ECoverage.CreateFmt('%s wrote no callgrind output (exit code %d)', [FValgrindPath, FTestExitCode]);
    ParseCallgrindFile(lOutputFile, aLines);
  finally
    lArguments.Free;
    DeleteFile(lOutputFile);
  end;
end;


procedure TLineCoverage.ParseCallgrindFile(const aFileName: String; aLines: TCoverageLineSet);

var
  lFile: TextFile;
  lBuffer: array[0..65535] of Byte;
  lLine, lCurrent, lInside, lName: String;
  lEnd, lNumber: Integer;

begin
  lCurrent := '';
  lInside := '';
  AssignFile(lFile, aFileName);
  SetTextBuf(lFile, lBuffer, SizeOf(lBuffer));
  Reset(lFile);
  try
    while not EOF(lFile) do
      begin
      ReadLn(lFile, lLine);
      if lLine = '' then
        Continue;
      if (Copy(lLine, 1, 3) = 'fl=') or (Copy(lLine, 1, 3) = 'fi=') or (Copy(lLine, 1, 3) = 'fe=') then
        begin
        lInside := Copy(lLine, 4, Length(lLine) - 3);
        if lLine[2] = 'l' then
          lCurrent := lInside;
        end
      else if Copy(lLine, 1, 3) = 'fn=' then
        lInside := lCurrent
      else if lLine[1] in ['0'..'9'] then
        begin
        lEnd := 1;
        while (lEnd <= Length(lLine)) and (lLine[lEnd] in ['0'..'9']) do
          Inc(lEnd);
        lName := ExtractFileName(lInside);
        if TryStrToInt(Copy(lLine, 1, lEnd - 1), lNumber) and IsSourceFile(lName) then
          aLines.Add(lName, lNumber);
        end;
      end;
  finally
    CloseFile(lFile);
  end;
end;


procedure TLineCoverage.ComputeResults;

var
  lIndex, lLine, lCount: Integer;
  lName: String;
  lBits: TBits;
  lResult: TFileCoverage;

begin
  FResults := nil;
  FTotalLines := 0;
  FCoveredLines := 0;
  SetLength(FResults, FExecutable.FileCount);
  for lIndex := 0 to FExecutable.FileCount - 1 do
    begin
    lName := FExecutable.FileNames[lIndex];
    lBits := FExecutable.Lines[lIndex];
    lResult.FileName := lName;
    lResult.Total := 0;
    lResult.Covered := 0;
    lResult.Missing := nil;
    lCount := 0;
    for lLine := 0 to lBits.Size - 1 do
      if lBits.Bits[lLine] then
        begin
        Inc(lResult.Total);
        if FExecuted.Contains(lName, lLine) then
          Inc(lResult.Covered)
        else
          begin
          if lCount = Length(lResult.Missing) then
            SetLength(lResult.Missing, lCount * 2 + 16);
          lResult.Missing[lCount] := lLine;
          Inc(lCount);
          end;
        end;
    SetLength(lResult.Missing, lCount);
    FResults[lIndex] := lResult;
    Inc(FTotalLines, lResult.Total);
    Inc(FCoveredLines, lResult.Covered);
    end;
end;


function TLineCoverage.Execute: Boolean;

begin
  if FTestProgram = '' then
    raise ECoverage.Create('No test program');
  if not FileExists(FTestProgram) then
    raise ECoverage.CreateFmt('Test program %s not found', [FTestProgram]);
  FExecutable.Clear;
  FExecuted.Clear;
  FSourceFiles.Clear;
  FTestOutput := '';
  FTestExitCode := 0;
  CollectExecutableLines(FExecutable);
  CollectExecutedLines(FExecuted);
  ComputeResults;
  Result := (FCoveredLines = FTotalLines) and (FTestExitCode = 0);
end;


procedure TLineCoverage.WriteReport(aReport: TStrings);

var
  lSettings: TFormatSettings;
  lResult: TFileCoverage;
  lMissing: String;
  lIndex: Integer;
  lPercent: Double;

begin
  lSettings := DefaultFormatSettings;
  lSettings.DecimalSeparator := '.';
  for lResult in FResults do
    begin
    if lResult.Total > 0 then
      lPercent := 100.0 * lResult.Covered / lResult.Total
    else
      lPercent := 100.0;
    aReport.Add(Format('%-32s %6.2f%%  %d/%d', [lResult.FileName, lPercent, lResult.Covered, lResult.Total], lSettings));
    end;
  for lResult in FResults do
    if Length(lResult.Missing) > 0 then
      begin
      lMissing := '';
      for lIndex := 0 to Length(lResult.Missing) - 1 do
        lMissing := lMissing + ' ' + IntToStr(lResult.Missing[lIndex]);
      aReport.Add('  uncovered ' + lResult.FileName + ':' + lMissing);
      end;
  if FTotalLines > 0 then
    lPercent := 100.0 * FCoveredLines / FTotalLines
  else
    lPercent := 0.0;
  aReport.Add(Format('TOTAL %.2f%% (%d/%d)', [lPercent, FCoveredLines, FTotalLines], lSettings));
end;


end.
