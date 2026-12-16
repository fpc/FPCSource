{$IFNDEF FPC_DOTTEDUNITS}
unit dwarflinereader;
{$ENDIF FPC_DOTTEDUNITS}
{
    This file is part of the Free Pascal run time library.
    This file is based on lnfodwrf.

    Dwarf LineInfo Dumper (.debug_line, DWARF versions 2 to 5)

    The compilation units of .debug_info are walked with the routines of
    dwarfinforeader. For every compilation unit the line program named by its
    DW_AT_stmt_list is dumped.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{
  This unit should not be compiled in objfpc mode, since this would make it
  dependent on objpas unit.
}

{$H+}
{$S-}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, Dwarf.Data;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, dwarfdata;
{$ENDIF FPC_DOTTEDUNITS}

type
  TDwarfLineItem = (
    dliCompilationUnit, { AText is the name of a compilation unit. Its items follow. }
    dliInfo,            { AText is a line of header, table or error text of the current unit }
    dliRow              { one row of the line table, in the row arguments }
  );

  { Only AText is set for dliCompilationUnit and dliInfo, the other arguments
    are 0, '' or False. For dliRow AText is empty.
    AAddressSize: size in bytes of an address (for formatting).
    AFileId/AFileName: file index of the row and its name, with directory. }
  TDwarfLineDumpProc = procedure(AKind: TDwarfLineItem; const AText: String;
    AAddressSize: Byte; AAddress, ALine, AColumn, AFileId: QWord; const AFileName: String;
    AOpIndex, AIsa, ADiscriminator: QWord;
    AIsStmt, ABasicBlock, APrologueEnd, AEpilogueBegin, AEndSequence: Boolean);

  TDwarfLineStats = record
    Units: Integer;      { compilation units found }
    Matched: Integer;    { compilation units that were dumped }
    Unreadable: Integer; { units whose name is not stored as a string that can be read }
  end;

{ Removes the directory and a known source extension (.pas .pp .p .inc .lpr
  .dpr .c .cc .cpp .s) from AName. Anything else after a dot is part of the
  name, as in "System.SysUtils". }
function StripSourceExtension(const AName: String): String;

{ Creates the text of a dliRow item, e.g.
    $0000000000401090  line 3  col 1  file 1 (hello.pp) is_stmt
  op_index, isa and discriminator are only shown when not 0. }
function FormatDwarfLineRow(AAddressSize: Byte; AAddress, ALine, AColumn, AFileId: QWord;
  const AFileName: String; AOpIndex, AIsa, ADiscriminator: QWord;
  AIsStmt, ABasicBlock, APrologueEnd, AEpilogueBegin, AEndSequence: Boolean): String;

{ Dumps the line info of AFileName (empty: the running program).
  Each compilation unit whose DW_AT_name matches one of AUnitNames is announced
  with one AResProc(dliCompilationUnit, name) call, followed by dliInfo calls
  for the header of its line program and one dliRow call per row. AUnitNames
  are compared without directory and extension, ignoring case. With no names,
  every compilation unit is dumped.
  Addresses are those stored in the file, without relocation.
  Returns False if the file cannot be opened or has no .debug_info,
  .debug_abbrev and .debug_line. }
function DumpDwarfLineInfo(AResProc: TDwarfLineDumpProc; const AFileName: String;
  const AUnitNames: array of String; var AStats: TDwarfLineStats): Boolean;

implementation

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.ExeInfo, Dwarf.Reader, Dwarf.InfoReader;
{$ELSE FPC_DOTTEDUNITS}
  exeinfo, readdwarf, dwarfinforeader;
{$ENDIF FPC_DOTTEDUNITS}

type
  TFileEntry = record
    Name : String;
    Dir : QWord;
  end;

  TSection = record
    Offset, Size : longint; { Size = 0: not present }
  end;

  TMachineState = record
    Address, Line, FileId, Column, Isa, Discriminator : QWord;
    OpIndex : QWord;
{$ifdef CPUI8086}
    Segment : Word;
{$endif CPUI8086}
    IsStmt, BasicBlock, EndSequence, PrologueEnd, EpilogueBegin : Boolean;
  end;

var
  { the file to read DWARF debug info from }
  e : TExeFile;
  InfoSection, AbbrevSection, LineSection : TSection;
  { string sections referenced by DWARF 5 line tables and by DW_FORM_strp }
  DebugStr, DebugLineStr : TSection;


function FormatDwarfLineRow(AAddressSize: Byte; AAddress, ALine, AColumn, AFileId: QWord;
  const AFileName: String; AOpIndex, AIsa, ADiscriminator: QWord;
  AIsStmt, ABasicBlock, APrologueEnd, AEpilogueBegin, AEndSequence: Boolean): String;
var
  s : String;
begin
  s := IntToStr(ALine);
  if AEndSequence then s := '-';
  s:='    $'+IntToHex(AAddress,AAddressSize*2)+
     '  line '+s+
     '  col '+IntToStr(AColumn)+
     '  file '+IntToStr(AFileId)+' ('+AFileName+')';
  if AOpIndex<>0 then s:=s+'  op_index '+IntToStr(AOpIndex);
  if AIsStmt then s:=s+' is_stmt';
  if ABasicBlock then s:=s+' basic_block';
  if APrologueEnd then s:=s+' prologue_end';
  if AEpilogueBegin then s:=s+' epilogue_begin';
  if AEndSequence then s:=s+' end_sequence';
  if AIsa<>0 then s:=s+' isa '+IntToStr(AIsa);
  if ADiscriminator<>0 then s:=s+' discriminator '+IntToStr(ADiscriminator);
  FormatDwarfLineRow:=s;
end;


procedure CallText(AResProc: TDwarfLineDumpProc; AKind: TDwarfLineItem; const AText: String);
begin
  AResProc(AKind,AText,0,0,0,0,0,'',0,0,0,false,false,false,false,false);
end;


function StripSourceExtension(const AName: String): String;
const
  Extensions : array[0..9] of String =
    ('.pas', '.pp', '.p', '.inc', '.lpr', '.dpr', '.c', '.cc', '.cpp', '.s');
var
  p, n, i : SizeInt;
  r : String;
begin
  p:=Length(AName);
  while (p>0) and not (AName[p] in ['/','\']) do
    dec(p);
  r:=Copy(AName,p+1,Length(AName));
  for i:=0 to High(Extensions) do
    begin
      n:=Length(Extensions[i]);
      if (Length(r)>n) and SameText(Copy(r,Length(r)-n+1,n),Extensions[i]) then
        begin
          SetLength(r,Length(r)-n);
          break;
        end;
    end;
  StripSourceExtension:=r;
end;


function OpenDwarf(AFileName: String) : boolean;

  procedure FindSection(const AName: String; var ASection: TSection);
  begin
    if not FindExeSection(e,AName,ASection.Offset,ASection.Size) then
      ASection.Size:=0;
  end;

begin
  OpenDwarf:=false;

  if AFileName = '' then
    AFileName := argv[0];
  if AFileName = '' then
    exit;

  if not OpenDwarfFile(e,AFileName) then
    exit;

  FindSection('.debug_info',InfoSection);
  FindSection('.debug_abbrev',AbbrevSection);
  FindSection('.debug_line',LineSection);
  if (InfoSection.Size=0) or (AbbrevSection.Size=0) or (LineSection.Size=0) then
    begin
      CloseDwarfFile(e);
      exit;
    end;

  FindSection('.debug_str',DebugStr);
  FindSection('.debug_line_str',DebugLineStr);
  OpenDwarf:=true;
end;


{ Reads an unsigned integer of ASize bytes, in the byte order of the host }
function ReadUInt(var er: TEReader; ASize: QWord): QWord;
var
  b : Byte;
  w : Word;
  d : DWord;
  q : QWord;
begin
  ReadUInt:=0;
  case ASize of
    1: begin b:=0; er.ReadNext(b,1); ReadUInt:=b; end;
    2: begin w:=0; er.ReadNext(w,2); ReadUInt:=w; end;
    4: begin d:=0; er.ReadNext(d,4); ReadUInt:=d; end;
    8: begin q:=0; er.ReadNext(q,8); ReadUInt:=q; end;
  else
    er.ReadNext(nil^,ASize);
  end;
end;


{ Reads the string at AOffset of a string section, then restores the reader }
function ReadSectionString(var er: TEReader; const ASection: TSection; AOffset: QWord): String;
var
  prev_base,prev_size,prev_pos : Int64;
  s : ShortString;
begin
  if AOffset >= QWord(ASection.Size) then
    begin
      ReadSectionString:='(bad string offset $'+IntToHex(AOffset,8)+')';
      exit;
    end;
  prev_base:=er.base;
  prev_size:=er.limit-er.base;
  prev_pos:=er.Pos;

  er.SetRange(ASection.Offset,ASection.Size);
  er.Seek(AOffset);
  er.ReadString(@s);

  er.SetRange(prev_base,prev_size);
  er.Seek(prev_pos);
  ReadSectionString:=s;
end;


{ Reads a DWARF 5 directory or file table. Returns false for an unknown form. }
function ReadEntryTable(var er: TEReader; AOffsetSize: Byte; var AList: array of TFileEntry;
  var ACount: SizeInt; const AFormats: array of QWord): Boolean;
var
  n, i : SizeInt;
  content, form, value : QWord;
  s : ShortString;
  str : String;
begin
  ReadEntryTable:=false;
  for n:=0 to ACount-1 do
    begin
      AList[n].Name:='';
      AList[n].Dir:=0;
      i:=0;
      while i<High(AFormats) do
        begin
          content:=AFormats[i];
          form:=AFormats[i+1];
          inc(i,2);
          value:=0;
          str:='';
          case form of
            DW_FORM_string:
              begin
                er.ReadString(@s);
                str:=s;
              end;
            DW_FORM_strp:
              str:=ReadSectionString(er,DebugStr,ReadUInt(er,AOffsetSize));
            DW_FORM_line_strp:
              str:=ReadSectionString(er,DebugLineStr,ReadUInt(er,AOffsetSize));
            DW_FORM_udata:  value:=er.ReadULEB128;
            DW_FORM_data1:  value:=ReadUInt(er,1);
            DW_FORM_data2:  value:=ReadUInt(er,2);
            DW_FORM_data4:  value:=ReadUInt(er,4);
            DW_FORM_data8:  value:=ReadUInt(er,8);
            DW_FORM_data16: er.ReadNext(nil^,16);
            DW_FORM_block:  er.ReadNext(nil^,er.ReadULEB128);
          else
            exit;
          end;
          case content of
            DW_LNCT_path:            AList[n].Name:=str;
            DW_LNCT_directory_index: AList[n].Dir:=value;
          end;
        end;
    end;
  ReadEntryTable:=true;
end;


{ Dumps the line program starting at file_offset. The reader must be positioned
  at file_offset, and its range must reach at least to the end of the program. }
procedure DumpLineProgram(var er: TEReader; const file_offset, section_end: QWord;
  AResProc: TDwarfLineDumpProc);
var
  { header }
  temp_length : DWord;
  unit_length, header_length, program_start : QWord;
  offset_size, address_size, segment_size : Byte;
  version : Word;
  min_inst_length, max_ops, default_is_stmt, line_range, opcode_base : Byte;
  line_base : ShortInt;
  opcode_lengths : array[1..255] of Byte;
  { tables; index 0 of DWARF 2-4 tables is unused }
  dirs, files : array of TFileEntry;
  dir_count, file_count, first_index : SizeInt;

  state : TMachineState;

  procedure Emit(const AText: String);
  begin
    CallText(AResProc,dliInfo,AText);
  end;

  procedure Error(const AMessage: String);
  begin
    Emit('  ERROR: '+AMessage);
  end;

  procedure AddEntry(var AList: array of TFileEntry; AIndex: SizeInt; const AName: String; ADir: QWord);
  begin
    AList[AIndex].Name:=AName;
    AList[AIndex].Dir:=ADir;
  end;

  procedure AppendOldEntry(var ACount: SizeInt; AIsFile: Boolean; const AName: String; ADir: QWord);
  begin
    if AIsFile then
      begin
        if ACount>=Length(files) then
          SetLength(files,ACount+16);
        AddEntry(files,ACount,AName,ADir);
      end
    else
      begin
        if ACount>=Length(dirs) then
          SetLength(dirs,ACount+16);
        AddEntry(dirs,ACount,AName,ADir);
      end;
    inc(ACount);
  end;

  { Reads the DWARF 2-4 tables, each of which ends with an empty name }
  procedure ReadOldTables;
  var
    s : ShortString;
    dir : QWord;
  begin
    dir_count:=0;
    AppendOldEntry(dir_count,false,'',0);
    while er.ReadString(@s)>0 do
      AppendOldEntry(dir_count,false,s,0);

    file_count:=0;
    AppendOldEntry(file_count,true,'',0);
    while er.ReadString(@s)>0 do
      begin
        dir:=er.ReadULEB128;
        er.SkipLEB128s(2); { modification time, length }
        AppendOldEntry(file_count,true,s,dir);
      end;
  end;

  function ReadNewTable(var ATable: SizeInt; AIsFile: Boolean): Boolean;
  var
    formats : array of QWord;
    format_count, i : SizeInt;
    count : QWord;
  begin
    ReadNewTable:=false;
    format_count:=ReadUInt(er,1);
    SetLength(formats,format_count*2);
    for i:=0 to High(formats) do
      formats[i]:=er.ReadULEB128;
    count:=er.ReadULEB128;
    { every entry takes at least one byte }
    if count>unit_length then
      exit;
    ATable:=count;
    if AIsFile then
      begin
        SetLength(files,count);
        ReadNewTable:=ReadEntryTable(er,offset_size,files,ATable,formats);
      end
    else
      begin
        SetLength(dirs,count);
        ReadNewTable:=ReadEntryTable(er,offset_size,dirs,ATable,formats);
      end;
  end;

  function FullName(AIndex: QWord): String;
  var
    d : String;
  begin
    if (AIndex<QWord(first_index)) or (AIndex>=QWord(file_count)) then
      begin
        FullName:='(unknown file)';
        exit;
      end;
    FullName:=files[AIndex].Name;
    if (FullName<>'') and (FullName[1] in ['/','\']) then
      exit;
    if (Length(FullName)>1) and (FullName[2]=':') then
      exit;
    if files[AIndex].Dir>=QWord(dir_count) then
      exit;
    d:=dirs[files[AIndex].Dir].Name;
    if d='' then
      exit;
    if not (d[Length(d)] in ['/','\']) then
      d:=d+'/';
    FullName:=d+FullName;
  end;

  procedure ResetState;
  begin
    FillChar(state,SizeOf(state),0);
    state.FileId:=1;
    state.Line:=1;
    state.IsStmt:=default_is_stmt<>0;
  end;

  procedure AdvanceAddress(AOperations: QWord);
  begin
    inc(state.Address,min_inst_length*((state.OpIndex+AOperations) div max_ops));
    state.OpIndex:=(state.OpIndex+AOperations) mod max_ops;
  end;

  procedure EmitRow;
  begin
    AResProc(dliRow,'',address_size,state.Address,state.Line,state.Column,
      state.FileId,FullName(state.FileId),state.OpIndex,state.Isa,state.Discriminator,
      state.IsStmt,state.BasicBlock,state.PrologueEnd,state.EpilogueBegin,state.EndSequence);

    { these registers only apply to a single row }
    state.BasicBlock:=false;
    state.PrologueEnd:=false;
    state.EpilogueBegin:=false;
    state.Discriminator:=0;
  end;

  procedure RunProgram;
  var
    opcode, extended_opcode, i : PtrInt;
    len : QWord;
    next_pos : Int64;
    s : ShortString;
    dir : QWord;
  begin
    ResetState;
    opcode:=er.ReadNext;
    while opcode<>-1 do
      begin
        if opcode>=opcode_base then
          begin
            { special opcode }
            AdvanceAddress((opcode-opcode_base) div line_range);
            state.Line:=state.Line+Int64(line_base+((opcode-opcode_base) mod line_range));
            EmitRow;
          end
        else
          case opcode of
            0:
              begin
                len:=er.ReadULEB128;
                if (len=0) or (len>unit_length) then
                  begin
                    Error('bad extended opcode length '+IntToStr(len));
                    exit;
                  end;
                next_pos:=er.Pos+Int64(len);
                extended_opcode:=er.ReadNext;
                case extended_opcode of
                  DW_LNE_end_sequence:
                    begin
                      state.EndSequence:=true;
                      EmitRow;
                      ResetState;
                    end;
                  DW_LNE_set_address:
                    begin
                      state.Address:=ReadUInt(er,len-1);
                      state.OpIndex:=0;
                    end;
                  DW_LNE_define_file:
                    begin
                      er.ReadString(@s);
                      dir:=er.ReadULEB128;
                      AppendOldEntry(file_count,true,s,dir);
                      Emit('    define_file '+IntToStr(file_count-1)+': '+s);
                    end;
{$ifdef CPUI8086}
                  DW_LNE_set_segment:
                    state.Segment:=er.ReadSegment;
{$else CPUI8086}
                  DW_LNE_set_discriminator:
                    state.Discriminator:=er.ReadULEB128;
{$endif CPUI8086}
                else
                  Emit('    unknown extended opcode '+IntToStr(extended_opcode)+', length '+IntToStr(len));
                end;
                er.Seek(next_pos);
              end;
            DW_LNS_copy:
              EmitRow;
            DW_LNS_advance_pc:
              AdvanceAddress(er.ReadULEB128);
            DW_LNS_advance_line:
              state.Line:=state.Line+er.ReadLEB128;
            DW_LNS_set_file:
              state.FileId:=er.ReadULEB128;
            DW_LNS_set_column:
              state.Column:=er.ReadULEB128;
            DW_LNS_negate_stmt:
              state.IsStmt:=not state.IsStmt;
            DW_LNS_set_basic_block:
              state.BasicBlock:=true;
            DW_LNS_const_add_pc:
              AdvanceAddress((255-opcode_base) div line_range);
            DW_LNS_fixed_advance_pc:
              begin
                inc(state.Address,er.ReadUHalf);
                state.OpIndex:=0;
              end;
            DW_LNS_set_prologue_end:
              state.PrologueEnd:=true;
            DW_LNS_set_epilogue_begin:
              state.EpilogueBegin:=true;
            DW_LNS_set_isa:
              state.Isa:=er.ReadULEB128;
          else
            begin
              Emit('    unknown standard opcode '+IntToStr(opcode));
              for i:=1 to opcode_lengths[opcode] do
                er.SkipLEB128s(1);
            end;
          end;
        opcode:=er.ReadNext;
      end;
  end;

var
  i : SizeInt;
  s : String;
  unit_offset : QWord;

begin
  unit_offset:=file_offset-QWord(LineSection.Offset);

  temp_length:=ReadUInt(er,4);
  if temp_length<>$ffffffff then
    begin
      offset_size:=4;
      unit_length:=QWord(temp_length)+4;
    end
  else
    begin
      offset_size:=8;
      unit_length:=ReadUInt(er,8)+12;
    end;

  if (unit_length<offset_size) or (unit_length>section_end-file_offset) then
    begin
      Error('bad unit length at offset $'+IntToHex(unit_offset,8));
      exit;
    end;

  er.SetRange(file_offset,unit_length);
  if offset_size=4 then
    er.Seek(4)
  else
    er.Seek(12);

  version:=ReadUInt(er,2);
  if (version<2) or (version>5) then
    begin
      Error('unsupported line info version '+IntToStr(version)+' at offset $'+IntToHex(unit_offset,8));
      exit;
    end;

  address_size:=SizeOf(CodePointer);
  segment_size:=0;
  if version>=5 then
    begin
      address_size:=ReadUInt(er,1);
      segment_size:=ReadUInt(er,1);
    end;
  header_length:=ReadUInt(er,offset_size);
  program_start:=er.Pos+header_length;
  min_inst_length:=ReadUInt(er,1);
  max_ops:=1;
  if version>=4 then
    max_ops:=ReadUInt(er,1);
  default_is_stmt:=ReadUInt(er,1);
  line_base:=ShortInt(ReadUInt(er,1));
  line_range:=ReadUInt(er,1);
  opcode_base:=ReadUInt(er,1);

  if (line_range=0) or (opcode_base=0) or (max_ops=0) or (program_start>unit_length) then
    begin
      Error('invalid line program header at offset $'+IntToHex(unit_offset,8));
      exit;
    end;

  FillChar(opcode_lengths,SizeOf(opcode_lengths),0);
  er.ReadNext(opcode_lengths,opcode_base-1);

  if version>=5 then
    begin
      first_index:=0;
      if not (ReadNewTable(dir_count,false) and ReadNewTable(file_count,true)) then
        begin
          Error('unsupported directory or file table at offset $'+IntToHex(unit_offset,8));
          exit;
        end;
    end
  else
    begin
      first_index:=1;
      ReadOldTables;
    end;

  s:='// '+IntToStr(offset_size*8)+'bit DWARF-'+IntToStr(version);
  if version>=5 then
    s:=s+' AddrSz: '+IntToStr(address_size)+' SegSz: '+IntToStr(segment_size);
  Emit('Line program at $'+IntToHex(unit_offset,8)+' '+s);
  Emit('  unit_length: '+IntToStr(unit_length)+'  header_length: '+IntToStr(header_length));
  Emit('  minimum_instruction_length: '+IntToStr(min_inst_length)+
       '  maximum_operations_per_instruction: '+IntToStr(max_ops));
  Emit('  default_is_stmt: '+IntToStr(default_is_stmt)+'  line_base: '+IntToStr(line_base)+
       '  line_range: '+IntToStr(line_range)+'  opcode_base: '+IntToStr(opcode_base));
  s:='';
  for i:=1 to opcode_base-1 do
    s:=s+' '+IntToStr(opcode_lengths[i]);
  Emit('  standard_opcode_lengths:'+s);

  Emit('  Directories:');
  for i:=first_index to dir_count-1 do
    Emit('    '+IntToStr(i)+': '+dirs[i].Name);
  Emit('  Files:');
  for i:=first_index to file_count-1 do
    Emit('    '+IntToStr(i)+': '+files[i].Name+'  (dir '+IntToStr(files[i].Dir)+')');

  Emit('  Lines:');
  er.Seek(program_start);
  RunProgram;
end;


function UnitWanted(const AName: String; const AUnitNames: array of String): Boolean;
var
  base : String;
  i : SizeInt;
begin
  UnitWanted:=true;
  if Length(AUnitNames)=0 then
    exit;
  base:=StripSourceExtension(AName);
  for i:=0 to High(AUnitNames) do
    if SameText(base,StripSourceExtension(AUnitNames[i])) then
      exit;
  UnitWanted:=false;
end;


{ Converts the hex text DumpAttrib gives for offset forms }
function HexToQWord(const AHex: String; var AValue: QWord): Boolean;
var
  err : longint;
begin
  AValue:=0;
  if AHex='' then
    exit(false);
  Val('$'+AHex,AValue,err);
  HexToQWord:=err=0;
end;


{ Reads the compilation unit at file_offset of .debug_info, and dumps its line
  program if its name is wanted. Returns the offset of the next unit. }
function DumpUnitLines(var er: TEReader; const file_offset: QWord;
  const AUnitNames: array of String; AResProc: TDwarfLineDumpProc;
  var AStats: TDwarfLineStats): QWord;
var
  header64 : TDebugInfoProgramHeader64;
  isdwarf64, have_name, have_stmt : Boolean;
  data : TAbbrevData;
  prev_base, prev_size, prev_pos, attrval : Int64;
  abbrev_offset, code, attr, form, number, stmt_list : QWord;
  i : SizeInt;
  s, name : String;
begin
  DumpUnitLines:=ReadHeader64(er,file_offset,isdwarf64,header64);
  { an unsupported unit leaves the header empty; it is skipped }
  if header64.version=0 then
    exit;
  abbrev_offset:=header64.debug_abbrev_offset;
  if abbrev_offset>=QWord(AbbrevSection.Size) then
    exit;

  { the abbreviations are read from another section: go there and come back }
  prev_base:=er.base;
  prev_size:=er.limit-er.base;
  prev_pos:=er.Pos;
  er.SetRange(AbbrevSection.Offset+abbrev_offset,AbbrevSection.Size-abbrev_offset);
  ReadAbbrevTable(er,data);
  er.SetRange(prev_base,prev_size);
  er.Seek(prev_pos);

  { only the first entry, the compilation unit itself, is of interest }
  code:=er.ReadULEB128;
  if (code=0) or (code>=QWord(Length(data.Abbrev_Tags))) or
     (data.Abbrev_Tags[code]<>DW_TAG_compile_unit) then
    exit;
  inc(AStats.Units);

  name:='';
  stmt_list:=0;
  have_name:=false;
  have_stmt:=false;
  for i:=0 to High(data.Abbrev_Attrs[code]) do
    begin
      attr:=data.Abbrev_Attrs[code][i].attr;
      form:=data.Abbrev_Attrs[code][i].form;
      s:=DumpAttrib(er,attr,form,attrval,isdwarf64,header64,
        data.Abbrev_Attrs[code][i].value);
      if attr=DW_AT_name then
        case form of
          DW_FORM_string:
            begin
              name:=s;
              have_name:=true;
            end;
          DW_FORM_strp:
            if HexToQWord(s,number) then
              begin
                name:=ReadSectionString(er,DebugStr,number);
                have_name:=true;
              end;
          DW_FORM_line_strp:
            if HexToQWord(s,number) then
              begin
                name:=ReadSectionString(er,DebugLineStr,number);
                have_name:=true;
              end;
        end
      else if attr=DW_AT_stmt_list then
        case form of
          DW_FORM_sec_offset:
            have_stmt:=HexToQWord(s,stmt_list);
          DW_FORM_data1,DW_FORM_data2,DW_FORM_data4,DW_FORM_data8,DW_FORM_udata,
          DW_FORM_implicit_const:
            if attrval>=0 then
              begin
                stmt_list:=attrval;
                have_stmt:=true;
              end;
        end;
      if have_name and have_stmt then
        break;
    end;

  if not have_name then
    begin
      inc(AStats.Unreadable);
      { a name that cannot be read cannot be matched }
      if Length(AUnitNames)>0 then
        exit;
      name:='(name not stored as a string that can be read)';
    end
  else if not UnitWanted(name,AUnitNames) then
    exit;

  inc(AStats.Matched);
  CallText(AResProc,dliCompilationUnit,name);

  if not have_stmt then
    CallText(AResProc,dliInfo,'  (no line info)')
  else if stmt_list>=QWord(LineSection.Size) then
    CallText(AResProc,dliInfo,'  ERROR: bad DW_AT_stmt_list $'+IntToHex(stmt_list,8))
  else
    begin
      er.SetRange(LineSection.Offset+stmt_list,LineSection.Size-stmt_list);
      DumpLineProgram(er,LineSection.Offset+stmt_list,
        QWord(LineSection.Offset)+QWord(LineSection.Size),AResProc);
    end;
end;


function DumpDwarfLineInfo(AResProc: TDwarfLineDumpProc; const AFileName: String;
  const AUnitNames: array of String; var AStats: TDwarfLineStats): Boolean;
var
  current_offset,
  end_offset : QWord;
  er : TEReader;
begin
  AStats:=Default(TDwarfLineStats);
  DumpDwarfLineInfo:=OpenDwarf(AFileName);
  if not DumpDwarfLineInfo then
    exit;

  current_offset:=InfoSection.Offset;
  end_offset:=QWord(InfoSection.Offset)+QWord(InfoSection.Size);

  er.Init(e);
  while current_offset<end_offset do
    begin
      er.SetRange(current_offset,end_offset-current_offset);
      current_offset:=DumpUnitLines(er,current_offset,AUnitNames,AResProc,AStats);
    end;

  CloseDwarfFile(e);
end;

end.
