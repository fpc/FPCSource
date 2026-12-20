program printdwarfinfo;
{
  Dumps the DWARF info of an executable.

    dumpdwarf <exefile> [-u <unitname>]...

  With one or more -u, only the compilation units whose source file name matches
  one of the names are printed. Matching ignores case, directory and extension.
}

{$mode objfpc}{$H+}

uses
  SysUtils, Classes, dwarfdata, dwarfinforeader;

const
  { extensions which are removed from a -u argument. Anything else after a dot
    is part of the name, as in "System.SysUtils" }
  SourceExtensions: array[0..9] of String =
    ('.pas', '.pp', '.p', '.inc', '.lpr', '.dpr', '.c', '.cc', '.cpp', '.s');

var
  ExeName: String;
  Wanted: TStringList;     // names given with -u, without extension
  Pending: TStringList;    // start of a compilation unit, not yet decided
  Deciding: Boolean;       // collecting lines in Pending
  Printing: Boolean;       // the current compilation unit is wanted
  LineCount, MatchCount, UnreadableCount: Integer;

procedure Usage(const AError: String);
begin
  if AError <> '' then
    WriteLn(StdErr, 'Error: ', AError);
  WriteLn(StdErr, 'Usage: ', ExtractFileName(ParamStr(0)), ' <exefile> [-u <unitname>]...');
  Halt(1);
end;

function StripSourceExtension(const AName: String): String;
var
  Ext, Known: String;
begin
  Result := ExtractFileName(AName);
  Ext := ExtractFileExt(Result);
  for Known in SourceExtensions do
    if SameText(Ext, Known) then
      exit(ChangeFileExt(Result, ''));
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
      Wanted.Add(StripSourceExtension(ParamStr(i)));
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

function IsWanted(const AFileName: String): Boolean;
var
  BaseName, s: String;
begin
  BaseName := ChangeFileExt(ExtractFileName(AFileName), '');
  for s in Wanted do
    if SameText(BaseName, s) then
      exit(True);
  Result := False;
end;

procedure PrintLine(ANestLevel: longint; AnCuOffs, AGlobalOffs: Qword;
    IsTag: Boolean;
    ATagOrAttrName, AForm, AValue, AComment: AnsiString);
var
  Aline, s: String;
begin
  if IsTag then
    Aline := StringOfChar(' ', ANestLevel*2) +
        IntToHex(AnCuOffs, 4) + ' ' +
        ATagOrAttrName +
        ' ' + IntToHex(AGlobalOffs,8)+ '_R ' + // the ref-addr
        AComment
  else
    Aline := StringOfChar(' ', ANestLevel*2+4) +
          ATagOrAttrName + ' (' + AForm + '): ' + AValue;
  inc(LineCount);

  if Wanted.Count = 0 then
  begin
    WriteLn(ALine);
    exit;
  end;

  if ATagOrAttrName = 'DW_TAG_compile_unit' then
  begin
    Pending.Clear;
    Pending.Add(ALine);
    Deciding := True;
    Printing := False;
    exit;
  end;

  if Deciding then
  begin
    // the attributes of the compilation unit are indented by exactly 4 spaces
    if IsTag then
    begin
      Deciding := False;   // no name: skip this unit
      exit;
    end;
    Pending.Add(ALine);
    if ATagOrAttrName <> DwarfAttributeToString(DW_AT_name) then
      exit;

    Deciding := False;
    if AForm <> DwarfAttributeFormToString(DW_FORM_string) then
    begin
      inc(UnreadableCount);   // udwarfdump only gives the text of inline strings
      exit;
    end;
    if IsWanted(AValue) then
    begin
      Printing := True;
      inc(MatchCount);
      for s in Pending do
        WriteLn(s);
    end;
    exit;
  end;

  if Printing then
    WriteLn(ALine);
end;

begin
  Wanted := TStringList.Create;
  Pending := TStringList.Create;
  try
    ParseCommandLine;
    if not FileExists(ExeName) then
    begin
      WriteLn(StdErr, 'Error: file not found: ', ExeName);
      ExitCode := 2;
      exit;
    end;

    DumpDwarfInfo(@PrintLine, ExeName, '');

    if LineCount = 0 then
    begin
      WriteLn(StdErr, 'Error: no DWARF info found in ', ExeName);
      ExitCode := 2;
      exit;
    end;
    if UnreadableCount > 0 then
      WriteLn(StdErr, 'Warning: ', UnreadableCount,
        ' compilation unit(s) skipped, their name is not stored as an inline string');
    if (Wanted.Count > 0) and (MatchCount = 0) then
      WriteLn(StdErr, 'No matching compilation unit found');
  finally
    Pending.Free;
    Wanted.Free;
  end;
end.
