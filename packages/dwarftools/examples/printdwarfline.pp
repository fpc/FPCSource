program printdwarflines;
{
  Dumps the DWARF line info (.debug_line) of an executable, per compilation unit.

    printdwarflines <exefile> [-u <unitname>]...

  With one or more -u, only the compilation units whose source file name matches
  one of the names are printed. Matching ignores case, directory and extension.
}

{$mode objfpc}{$H+}

uses
  SysUtils, dwarflinereader;

var
  ExeName: String;
  Wanted: array of String;  // names given with -u, without extension
  UnitCount: Integer;

procedure Usage(const AError: String);
begin
  if AError <> '' then
    WriteLn(StdErr, 'Error: ', AError);
  WriteLn(StdErr, 'Usage: ', ExtractFileName(ParamStr(0)), ' <exefile> [-u <unitname>]...');
  Halt(1);
end;

procedure ParseCommandLine;
var
  i: Integer;
  s: String;
begin
  ExeName := '';
  i := 1;
  while i <= ParamCount do
  begin
    s := ParamStr(i);
    if s = '-u' then
    begin
      inc(i);
      if (i > ParamCount) or (ParamStr(i) = '') then
        Usage('-u needs a unit name');
      SetLength(Wanted, Length(Wanted) + 1);
      Wanted[High(Wanted)] := StripSourceExtension(ParamStr(i));
    end
    else if (s <> '') and (s[1] = '-') then
      Usage('unknown option ' + s)
    else if ExeName = '' then
      ExeName := s
    else
      Usage('more than one exe file given');
    inc(i);
  end;
  if ExeName = '' then
    Usage('no exe file given');
end;

procedure PrintLine(AKind: TDwarfLineItem; const AText: String;
  AAddressSize: Byte; AAddress, ALine, AColumn, AFileId: QWord; const AFileName: String;
  AOpIndex, AIsa, ADiscriminator: QWord;
  AIsStmt, ABasicBlock, APrologueEnd, AEpilogueBegin, AEndSequence: Boolean);
begin
  case AKind of
    dliCompilationUnit:
      begin
        if UnitCount > 0 then
          WriteLn;
        inc(UnitCount);
        WriteLn('Compilation unit: ', AText);
      end;
    dliInfo:
      WriteLn(AText);
    dliRow:
      WriteLn(FormatDwarfLineRow(AAddressSize, AAddress, ALine, AColumn, AFileId, AFileName,
        AOpIndex, AIsa, ADiscriminator,
        AIsStmt, ABasicBlock, APrologueEnd, AEpilogueBegin, AEndSequence));
  end;
end;

var
  Stats: TDwarfLineStats;

begin
  ParseCommandLine;
  if not FileExists(ExeName) then
  begin
    WriteLn(StdErr, 'Error: file not found: ', ExeName);
    ExitCode := 2;
    exit;
  end;

  if not DumpDwarfLineInfo(@PrintLine, ExeName, Wanted, Stats) then
  begin
    WriteLn(StdErr, 'Error: no DWARF line info found in ', ExeName);
    ExitCode := 2;
    exit;
  end;

  if (Length(Wanted) > 0) and (Stats.Unreadable > 0) then
    WriteLn(StdErr, 'Warning: ', Stats.Unreadable,
      ' compilation unit(s) skipped, their name is not stored as a string that can be read');
  if (Length(Wanted) > 0) and (Stats.Matched = 0) then
    WriteLn(StdErr, 'No matching compilation unit found');
end.
