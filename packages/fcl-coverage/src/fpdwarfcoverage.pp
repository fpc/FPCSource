{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    Line coverage with executable lines read from the DWARF line table of the test program.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpDwarfCoverage;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, FpCoverage;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, FpCoverage;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Line coverage that reads the .debug_line section itself instead of running objdump.
  // Line tables of DWARF versions 2 to 4 are decoded; other versions are skipped.
  TDwarfLineCoverage = class(TLineCoverage)
  protected
    // Returns the .debug_line section of the test program, or of its separate debug file.
    function ReadLineSection: TBytes; virtual;
    // Adds the rows of line table section aData to aLines.
    procedure ParseLineSection(const aData: TBytes; aLines: TCoverageLineSet); virtual;
    // Reads the executable lines from the line table.
    procedure CollectExecutableLines(aLines: TCoverageLineSet); override;
  end;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.ExeInfo;
{$ELSE FPC_DOTTEDUNITS}
uses
  ExeInfo;
{$ENDIF FPC_DOTTEDUNITS}

const
  DW_LNS_copy = 1;
  DW_LNS_advance_pc = 2;
  DW_LNS_advance_line = 3;
  DW_LNS_set_file = 4;
  DW_LNS_set_column = 5;
  DW_LNS_fixed_advance_pc = 9;
  DW_LNS_set_isa = 12;
  DW_LNE_end_sequence = 1;
  DW_LNE_define_file = 3;

type
  // Bounded little-endian reader over a byte array.
  TDwarfReader = record
    Data: TBytes;
    Position: SizeInt;
    Limit: SizeInt;
    procedure Need(aCount: SizeInt);
    procedure Skip(aCount: QWord);
    function U8: Byte;
    function U16: Word;
    function U32: Cardinal;
    function U64: QWord;
    function ULEB: QWord;
    function SLEB: Int64;
    function Str: String;
  end;


// Raises the error for a malformed line table.
procedure Malformed;

begin
  raise ECoverage.Create('Malformed .debug_line section');
end;


procedure TDwarfReader.Need(aCount: SizeInt);

begin
  if (aCount < 0) or (aCount > Limit - Position) then
    Malformed;
end;


procedure TDwarfReader.Skip(aCount: QWord);

begin
  if aCount > QWord(Limit - Position) then
    Malformed;
  Inc(Position, SizeInt(aCount));
end;


function TDwarfReader.U8: Byte;

begin
  Need(1);
  Result := Data[Position];
  Inc(Position);
end;


function TDwarfReader.U16: Word;

begin
  Need(2);
  Result := Data[Position] or (Word(Data[Position + 1]) shl 8);
  Inc(Position, 2);
end;


function TDwarfReader.U32: Cardinal;

begin
  Result := U16;
  Result := Result or (Cardinal(U16) shl 16);
end;


function TDwarfReader.U64: QWord;

begin
  Result := U32;
  Result := Result or (QWord(U32) shl 32);
end;


function TDwarfReader.ULEB: QWord;

var
  lByte: Byte;
  lShift: Integer;

begin
  Result := 0;
  lShift := 0;
  repeat
    lByte := U8;
    if lShift < 64 then
      Result := Result or (QWord(lByte and $7F) shl lShift);
    Inc(lShift, 7);
  until lByte and $80 = 0;
end;


function TDwarfReader.SLEB: Int64;

var
  lByte: Byte;
  lShift: Integer;
  lValue: QWord;

begin
  lValue := 0;
  lShift := 0;
  repeat
    lByte := U8;
    if lShift < 64 then
      lValue := lValue or (QWord(lByte and $7F) shl lShift);
    Inc(lShift, 7);
  until lByte and $80 = 0;
  if (lShift < 64) and (lByte and $40 <> 0) then
    lValue := lValue or (not QWord(0) shl lShift);
  Result := Int64(lValue);
end;


function TDwarfReader.Str: String;

var
  lStart: SizeInt;

begin
  lStart := Position;
  while U8 <> 0 do
    ;
  SetLength(Result, Position - lStart - 1);
  if Length(Result) > 0 then
    Move(Data[lStart], Result[1], Length(Result));
end;


{ TDwarfLineCoverage }

function TDwarfLineCoverage.ReadLineSection: TBytes;

var
  lExe: TExeFile;
  lDebugFile: AnsiString;
  lOffset, lSize: LongInt;
  lRead: LongInt;

begin
  Result := nil;
  if not OpenExeFile(lExe, TestProgram) then
    raise ECoverage.CreateFmt('Cannot read executable %s', [TestProgram]);
  try
    lDebugFile := '';
    if ReadDebugLink(lExe, lDebugFile) then
      begin
      CloseExeFile(lExe);
      if not OpenExeFile(lExe, lDebugFile) then
        raise ECoverage.CreateFmt('Cannot read debug file %s', [lDebugFile]);
      end;
    if not FindExeSection(lExe, '.debug_line', lOffset, lSize) then
      raise ECoverage.CreateFmt('%s has no .debug_line section', [TestProgram]);
    SetLength(Result, lSize);
    if lSize > 0 then
      begin
      Seek(lExe.f, lOffset);
      BlockRead(lExe.f, Result[0], lSize, lRead);
      if lRead <> lSize then
        raise ECoverage.CreateFmt('Cannot read the .debug_line section of %s', [TestProgram]);
      end;
  finally
    CloseExeFile(lExe);
  end;
end;


procedure TDwarfLineCoverage.ParseLineSection(const aData: TBytes; aLines: TCoverageLineSet);

var
  lReader: TDwarfReader;
  lFiles: TStringList;

  // Adds the current row of the line number program to aLines.
  procedure AddRow(aFile: QWord; aLine: Int64);

  begin
    if (aLine > 0) and (aLine <= High(Integer)) and (aFile >= 1) and (aFile < QWord(lFiles.Count))
      and IsSourceFile(lFiles[Integer(aFile)]) then
      aLines.Add(ExtractFileName(lFiles[Integer(aFile)]), Integer(aLine));
  end;

  // Decodes the header and line number program of the unit that follows the version field.
  procedure ParseUnit(aVersion, aOffsetSize: Integer);

  var
    lHeaderLength: QWord;
    lProgram, lNext: SizeInt;
    lLineBase: ShortInt;
    lLineRange, lOpcodeBase, lOpcode: Byte;
    lOpcodeLengths: array of Byte;
    lIndex: Integer;
    lFile, lLength: QWord;
    lLine: Int64;
    lName: String;

  begin
    if aOffsetSize = 8 then
      lHeaderLength := lReader.U64
    else
      lHeaderLength := lReader.U32;
    if lHeaderLength > QWord(lReader.Limit - lReader.Position) then
      Malformed;
    lProgram := lReader.Position + SizeInt(lHeaderLength);
    lReader.U8;
    if aVersion >= 4 then
      lReader.U8;
    lReader.U8;
    lLineBase := ShortInt(lReader.U8);
    lLineRange := lReader.U8;
    lOpcodeBase := lReader.U8;
    if (lLineRange = 0) or (lOpcodeBase = 0) then
      Malformed;
    SetLength(lOpcodeLengths, lOpcodeBase);
    lOpcodeLengths[0] := 0;
    for lIndex := 1 to lOpcodeBase - 1 do
      lOpcodeLengths[lIndex] := lReader.U8;
    while lReader.Str <> '' do
      ;
    lFiles.Clear;
    lFiles.Add('');
    lName := lReader.Str;
    while lName <> '' do
      begin
      lReader.ULEB;
      lReader.ULEB;
      lReader.ULEB;
      lFiles.Add(lName);
      lName := lReader.Str;
      end;
    lReader.Position := lProgram;
    lFile := 1;
    lLine := 1;
    while lReader.Position < lReader.Limit do
      begin
      lOpcode := lReader.U8;
      if lOpcode >= lOpcodeBase then
        begin
        Inc(lLine, lLineBase + (lOpcode - lOpcodeBase) mod lLineRange);
        AddRow(lFile, lLine);
        end
      else
        case lOpcode of
          0:
            begin
            lLength := lReader.ULEB;
            if lLength > QWord(lReader.Limit - lReader.Position) then
              Malformed;
            lNext := lReader.Position + SizeInt(lLength);
            if lLength > 0 then
              case lReader.U8 of
                DW_LNE_end_sequence:
                  begin
                  lFile := 1;
                  lLine := 1;
                  end;
                DW_LNE_define_file:
                  lFiles.Add(lReader.Str);
              end;
            lReader.Position := lNext;
            end;
          DW_LNS_copy:
            AddRow(lFile, lLine);
          DW_LNS_advance_pc, DW_LNS_set_column, DW_LNS_set_isa:
            lReader.ULEB;
          DW_LNS_advance_line:
            Inc(lLine, lReader.SLEB);
          DW_LNS_set_file:
            lFile := lReader.ULEB;
          DW_LNS_fixed_advance_pc:
            lReader.U16;
        else
          for lIndex := 1 to lOpcodeLengths[lOpcode] do
            lReader.ULEB;
        end;
      end;
  end;

var
  lLength: QWord;
  lOffsetSize: Integer;
  lUnitEnd: SizeInt;
  lVersion: Word;

begin
  lReader.Data := aData;
  lReader.Position := 0;
  lFiles := TStringList.Create;
  try
    while lReader.Position < Length(aData) do
      begin
      lReader.Limit := Length(aData);
      lLength := lReader.U32;
      lOffsetSize := 4;
      if lLength = $FFFFFFFF then
        begin
        lLength := lReader.U64;
        lOffsetSize := 8;
        end
      else if lLength >= $FFFFFFF0 then
        Malformed;
      if lLength > QWord(lReader.Limit - lReader.Position) then
        Malformed;
      lUnitEnd := lReader.Position + SizeInt(lLength);
      lReader.Limit := lUnitEnd;
      lVersion := lReader.U16;
      if (lVersion >= 2) and (lVersion <= 4) then
        ParseUnit(lVersion, lOffsetSize);
      lReader.Position := lUnitEnd;
      end;
  finally
    lFiles.Free;
  end;
end;


procedure TDwarfLineCoverage.CollectExecutableLines(aLines: TCoverageLineSet);

begin
  ParseLineSection(ReadLineSection, aLines);
end;


end.
