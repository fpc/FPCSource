unit udwarflinehelper;
{$mode objfpc}{$H+}
{$modeswitch advancedrecords}
interface

uses
  dwarfinforeader, udwarfhelper, dwarflinereader, SysUtils, fgl;

type
  TLineNum = QWord;
  TLineNumArray = array of TLineNum;

procedure PrepareForUnit(AUnitName: string);
function GetAllLines: TLineNumArray;
function GetLinesForProc(AProcName: String): TLineNumArray;

implementation

type

  { TLineEntry }

  TLineEntry = record
    Addr: QWord;
    Line: TLineNum;
    Stmt, EndSeq: boolean;
    class operator = (a,b: TLineEntry): boolean;
  end;
  TLineEntryList = specialize TFPGList<TLineEntry>;

{ TLineEntry }

class operator TLineEntry. = (a, b: TLineEntry): boolean;
begin
  Result := a.Addr = b.Addr;
end;

var
  Lines: TLineEntryList = nil;

procedure Fail(t: string);
begin
  writeln('ERROR: ',t);
  {$IFDEF DWARF_LINE_VERBOSE}
  exit;
  {$ENDIF}
  halt(1);
end;

procedure PrintLine(AKind: TDwarfLineItem; const AText: String;
  AAddressSize: Byte; AAddress, ALine, AColumn, AFileId: QWord; const AFileName: String;
  AOpIndex, AIsa, ADiscriminator: QWord;
  AIsStmt, ABasicBlock, APrologueEnd, AEpilogueBegin, AEndSequence: Boolean);
var
  e: TLineEntry;
begin
  if AKind <> dliRow then
    exit;

  e.Addr   := AAddress;
  e.Line   := ALine;
  e.Stmt   := AIsStmt;
  e.EndSeq := AEndSequence;

  Lines.Add(e);
end;

procedure PrepareForUnit(AUnitName: string);
var
  Stats: TDwarfLineStats;
begin
  if Lines = nil then
    Lines := TLineEntryList.Create;
  Lines.Clear;

  DumpDwarfInfo(@ResProc, '', AUnitName);
  DumpDwarfLineInfo(@PrintLine, '', [AUnitName], Stats);
end;

function GetAllLines: TLineNumArray;
var
  nd: TDwarfTag;
  i, j: integer;
  e: TLineEntry;
begin
  SetLength(Result, Lines.Count);
  j := 0;
  i := -1;
  while i < Lines.Count - 1 do begin
    inc(i);
    e := Lines[i];
    if e.EndSeq then
      continue;
    Result[j] := e.Line;
    inc(j);
  end;

  SetLength(Result, j);
end;

function GetLinesForProc(AProcName: String): TLineNumArray;
var
  nd: TDwarfTag;
  i, j: integer;
  low,high,prev: Qword;
  e: TLineEntry;
begin
  nd := GetNodeByName('DW_TAG_subprogram', AProcName);
  low  := StrToQWord('$'+GetAttribFromNode(nd, 'DW_AT_low_pc'));
  high := StrToQWord('$'+GetAttribFromNode(nd, 'DW_AT_high_pc'));
  SetLength(Result, Lines.Count);
  prev:=0;
  j := 0;
  i := -1;

  // Find first entry
  while i < Lines.Count - 1 do begin
    inc(i);
    e := Lines[i];
    if (e.Addr = low) and not e.EndSeq then begin
      dec(i);
      break;
    end;
  end;
  if i < Lines.Count - 1 then begin
    if (i >= 0) then begin
      e := Lines[i];
      if not e.EndSeq then
        Fail('Line not at start of sequence for '+AProcName);
    end;
    e := Lines[i+1];
    if e.Addr <> low then
      Fail('Line at start of sequence not at entry addr for '+AProcName);
  end
  else begin
    Fail('Not line address for '+AProcName);
  end;

  while i < Lines.Count - 1 do begin
    inc(i);
    e := Lines[i];
    if e.EndSeq then begin
      // TODO: e.Addr <= high
      // but fpc does currently break this
      dec(i);
      break;
    end;

    if (e.Addr < low) or (e.Addr > high) then
      Fail('address outside proc for '+AProcName);
    if prev > e.Addr then
      Fail('Not all address are incremental for '+AProcName);
    prev := e.Addr;
    Result[j] := e.Line;
    inc(j);
  end;

  // TODO: FPC produces overlapping procedures // Using the external assembler may mitigate this
  (*
  while i < Lines.Count - 1 do begin
    inc(i);
    e := Lines[i];
    if (e.Addr >= low) and (e.Addr < high) then
      Fail('Not all lines where in one block for '+AProcName);
  end;
  //*)


  SetLength(Result, j);
end;


initialization
finalization
  Lines.Free
end.
