{$IFNDEF FPC_DOTTEDUNITS}
unit dwarfinforeader;
{$ENDIF FPC_DOTTEDUNITS}
{
    This file is part of the Free Pascal run time library.

    This file is based on lnfodwarf.

    Copyright (c) 2006 by Thomas Schatzl, member of the FreePascal
    Development team
    Parts (c) 2000 Peter Vreman (adapted from original dwarfs line
    reader)
    Dwarf (Symbol) Info reader added by M. Friebe

    Dwarf (Symbol) Info Dumper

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
  System.ExeInfo, System.SysUtils, Dwarf.Data, Dwarf.Reader;
{$ELSE FPC_DOTTEDUNITS}
uses
  exeinfo, SysUtils, dwarfdata, readdwarf;
{$ENDIF FPC_DOTTEDUNITS}

type
  TDwarfDumpProc = procedure(ANestLevel: longint; AnCuOffs, AGlobalOffs: Qword;
    IsTag: Boolean;
    ATagOrAttrName, AForm, AValue, AComment: AnsiString
  );

  TAbbrevData = record
    Abbrev_Offsets : array of QWord;
    Abbrev_Tags : array of QWord;
    Abbrev_Children : array of Byte;
    Abbrev_Attrs : array of array of record attr,form : QWord; value : Int64; end; { value: DW_FORM_implicit_const }
  end;

procedure DumpDwarfInfo(AResProc: TDwarfDumpProc; AFileName:String; AnUnitName: String);
procedure ReadAbbrevTable(var er: TEReader; var data: TAbbrevData);
function ReadHeader64(var er: TEReader; const file_offset : QWord; var isdwarf64 : boolean; var header64 : TDebugInfoProgramHeader64) : QWord;
{ Reads the attribute value of form form and returns it as text. Val is the value of constant forms, or -1.
  AImplicitValue is the value kept in the abbreviation for DW_FORM_implicit_const.
  Offsets into other sections (strp, line_strp, strp_sup, sec_offset) are returned as hex,
  indexes (strx*, addrx*, loclistx, rnglistx) as decimal. }
function DumpAttrib(var er: TEReader; attr, form : QWord; var Val: int64; isdwarf64 : boolean; const header64 : TDebugInfoProgramHeader64; AImplicitValue: Int64): string;

implementation


{$MACRO ON}

{ $DEFINE DEBUG_DWARF_PARSER}
{$ifdef DEBUG_DWARF_PARSER}
  {$define DEBUG_WRITELN := WriteLn}
  {$define DEBUG_COMMENT :=  }
{$else}
  {$define DEBUG_WRITELN := //}
  {$define DEBUG_COMMENT := //}
{$endif}

{$WARNING This code is not thread-safe, and needs improvement}
var
  { the input file to read DWARF debug info from, i.e. paramstr(0) }
  e : TExeFile;
  { the offset and size of the DWARF debug_info section in the file }
  Dwarf_Debug_Info_Section_Offset,
  Dwarf_Debug_Info_Section_Size,
  { the offset and size of the DWARF debug_abbrev section in the file }
  Dwarf_Debug_Abbrev_Section_Offset,
  Dwarf_Debug_Abbrev_Section_Size : longint;


function OpenDwarf(AFileName: String) : boolean;
begin
  // False by default
  OpenDwarf:=false;

  if AFileName = '' then
    AFileName := argv[0];
  if AFileName = '' then
    exit;

  OpenDwarf:=OpenDwarfFile(e,AFileName);
  // Find debug data section
  if FindExeSection(e,'.debug_info',Dwarf_Debug_Info_Section_offset,dwarf_Debug_Info_Section_size) and
    FindExeSection(e,'.debug_abbrev',Dwarf_Debug_Abbrev_Section_offset,dwarf_Debug_Abbrev_Section_size) then
  begin
    OpenDwarf:=true;
  end
  else
    CloseExeFile(e);
end;

procedure ReadAbbrevTable(var er: TEReader; var data: TAbbrevData);
  var
   i : PtrInt;
   tag,
   nr,
   attr,
   form: int64;
  begin
    DEBUG_WRITELN('Starting to read abbrev. section at $',hexstr(Dwarf_Debug_Abbrev_Section_Offset+er.Pos,16));
    data := default(TAbbrevData);
    repeat
      nr:=er.ReadULEB128;
      if nr=0 then
        break;

      if nr>high(data.Abbrev_Offsets) then
        begin
          SetLength(data.Abbrev_Offsets,nr+1024);
          SetLength(data.Abbrev_Tags,nr+1024);
          SetLength(data.Abbrev_Attrs,nr+1024);
          SetLength(data.Abbrev_Children,nr+1024);
        end;

      data.Abbrev_Offsets[nr]:=er.Pos;

      { read tag }
      tag:=er.ReadULEB128;
      data.Abbrev_Tags[nr]:=tag;
      DEBUG_WRITELN('Abbrev ',nr,' at offset ',er.Pos,' has tag $',hexstr(tag,4));
      { read flag for children }
      data.Abbrev_Children[nr]:=er.ReadNext;
      i:=0;
      { ensure that length(data.Abbrev_Attrs)=0 if an entry is overwritten (not sure if this will ever happen) and
        the new entry has no attributes }
      data.Abbrev_Attrs[nr]:=nil;
      repeat
        attr:=er.ReadULEB128;
        form:=er.ReadULEB128;
        if attr<>0 then
          begin
            SetLength(data.Abbrev_Attrs[nr],i+1);
            data.Abbrev_Attrs[nr][i].attr:=attr;
            data.Abbrev_Attrs[nr][i].form:=form;
            data.Abbrev_Attrs[nr][i].value:=0;
            { the value is part of the abbreviation, not of the entries }
            if form=DW_FORM_implicit_const then
              data.Abbrev_Attrs[nr][i].value:=er.ReadLEB128;
          end;
        inc(i);
      until attr=0;
      DEBUG_WRITELN('Abbrev ',nr,' has ',Length(Abbrev_Attrs[nr]),' attributes');
    until false;
  end;

function DumpAttrib(var er: TEReader; attr, form: QWord; var Val: int64; isdwarf64: boolean;
  const header64: TDebugInfoProgramHeader64; AImplicitValue: Int64): string;
  function ToHex(p: pbyte; l : integer):String; inline;
  begin
    ToHex := '';
    while l > 0 do begin
      ToHex :=  IntToHex(p^,2) + ToHex;
      inc(p);
      dec(l);
    end;
  end;

  function ToHexCommaList(p: pbyte; l : integer):String;
  begin
    ToHexCommaList := '';
    while l > 0 do begin
      if ToHexCommaList <> ''
      then ToHexCommaList :=  ToHexCommaList + ', ' + '$'+IntToHex(p^,2)
      else ToHexCommaList :=  ToHexCommaList + '$'+IntToHex(p^,2);
      inc(p);
      dec(l);
    end;
  end;

  function DecodeLocation(AData: PByte; ASize: QWord): String;
    function MakeAddressString(AData: Pointer; Sz: integer): string;
    begin
      case sz of
        2: MakeAddressString := '$'+IntToHex(PWord(AData)^, 4);
        4: MakeAddressString := '$'+IntToHex(PLongWord(AData)^, 8);
        8: MakeAddressString := '$'+IntToHex(PQWord(AData)^, 16);
      end;
    end;
    function ULEB128toOrdinal(var p: PByte): QWord;
    var
      n: Byte;
      Stop: Boolean;
    begin
      ULEB128toOrdinal := 0;
      n := 0;
      repeat
        Stop := (p^ and $80) = 0;
        ULEB128toOrdinal := ULEB128toOrdinal + QWord(p^ and $7F) shl n;
        Inc(n, 7);
        Inc(p);
      until Stop or (n > 128);
    end;

    function SLEB128toOrdinal(var p: PByte): Int64;
    var
      n: Byte;
      Stop: Boolean;
    begin
      SLEB128toOrdinal := 0;
      n := 0;
      repeat
        Stop := (p^ and $80) = 0;
        SLEB128toOrdinal := SLEB128toOrdinal + Int64(p^ and $7F) shl n;
        Inc(n, 7);
        Inc(p);
      until Stop or (n > 128);

      // sign extend when msbit = 1
      if ((p[-1] and $40) <> 0) and (n < 64) // only supports 64 bit
      then SLEB128toOrdinal := SLEB128toOrdinal or (Int64(-1) shl n);
    end;
  var
    MaxData: PByte;
    v: Int64;
    u, u2: QWord;
    sz: integer;

    { limits a block length to the data that is left, starting at p }
    function ClipLen(p: PByte; n: QWord): QWord;
    begin
      if p > MaxData + 1 then
        ClipLen := 0
      else if n > QWord(MaxData - p + 1) then
        ClipLen := MaxData - p + 1
      else
        ClipLen := n;
    end;

  begin
    DecodeLocation:='';
    MaxData := AData + ASize - 1;
    while AData <= MaxData do
    begin
      if DecodeLocation <> '' then DecodeLocation := DecodeLocation + ', ';
      case AData^ of
        DW_OP_addr: begin
          DecodeLocation := DecodeLocation + 'DW_OP_addr, AddrB(' + MakeAddressString(@AData[1], header64.address_size) + ')';
          Inc(AData, header64.address_size);
        end;
        DW_OP_deref: begin
          DecodeLocation := DecodeLocation + 'DW_OP_deref';
        end;
        DW_OP_const1u: begin
          DecodeLocation := DecodeLocation + 'DW_OP_const1u, ' + IntToStr(AData[1]);
          Inc(AData, 1);
        end;
        DW_OP_const1s: begin
          DecodeLocation := DecodeLocation + 'DW_OP_const1s, ' + IntToStr(PShortInt(@AData[1])^);
          Inc(AData, 1);
        end;
        DW_OP_const2u: begin
          DecodeLocation := DecodeLocation + 'DW_OP_const2u, NumU(' + IntToStr(PWord(@AData[1])^) + ',2)';
          Inc(AData, 2);
        end;
        DW_OP_const2s: begin
          DecodeLocation := DecodeLocation + 'DW_OP_const2s, NumS(' + IntToStr(PSmallInt(@AData[1])^) + ',2)';
          Inc(AData, 2);
        end;
        DW_OP_const4u: begin
          DecodeLocation := DecodeLocation + 'DW_OP_const4u, NumU(' + IntToStr(PLongWord(@AData[1])^) + ',4)';
          Inc(AData, 4);
        end;
        DW_OP_const4s: begin
          DecodeLocation := DecodeLocation + 'DW_OP_const4s, NumS(' + IntToStr(PLongInt(@AData[1])^) + ',4)';
          Inc(AData, 4);
        end;
        DW_OP_const8u: begin
          DecodeLocation := DecodeLocation + 'DW_OP_const8u, NumU(' + IntToStr(PQWord(@AData[1])^) + ',8)';
          Inc(AData, 8);
        end;
        DW_OP_const8s: begin
          DecodeLocation := DecodeLocation + 'DW_OP_const8s, NumS(' + IntToStr(PInt64(@AData[1])^) + ',8)';
          Inc(AData, 8);
        end;
        DW_OP_constu: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_constu, ULEB(' + IntToStr(ULEB128toOrdinal(AData)) + ')';
          Dec(AData);
        end;
        DW_OP_consts: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_consts, SLEB(' + IntToStr(SLEB128toOrdinal(AData)) + ')';
          Dec(AData);
        end;
        DW_OP_dup: begin
          DecodeLocation := DecodeLocation + 'DW_OP_dup';
        end;
        DW_OP_drop: begin
          DecodeLocation := DecodeLocation + 'DW_OP_drop';
        end;
        DW_OP_over: begin
          DecodeLocation := DecodeLocation + 'DW_OP_over';
        end;
        DW_OP_pick: begin
          DecodeLocation := DecodeLocation + 'DW_OP_pick, ' + IntToStr(AData[1]);
          Inc(AData, 1);
        end;
        DW_OP_swap: begin
          DecodeLocation := DecodeLocation + 'DW_OP_swap';
        end;
        DW_OP_rot: begin
          DecodeLocation := DecodeLocation + 'DW_OP_rot';
        end;
        DW_OP_xderef: begin
          DecodeLocation := DecodeLocation + 'DW_OP_xderef';
        end;
        DW_OP_abs: begin
          DecodeLocation := DecodeLocation + 'DW_OP_abs';
        end;
        DW_OP_and: begin
          DecodeLocation := DecodeLocation + 'DW_OP_and';
        end;
        DW_OP_div: begin
          DecodeLocation := DecodeLocation + 'DW_OP_div';
        end;
        DW_OP_minus: begin
          DecodeLocation := DecodeLocation + 'DW_OP_minus';
        end;
        DW_OP_mod: begin
          DecodeLocation := DecodeLocation + 'DW_OP_mod';
        end;
        DW_OP_mul: begin
          DecodeLocation := DecodeLocation + 'DW_OP_mul';
        end;
        DW_OP_neg: begin
          DecodeLocation := DecodeLocation + 'DW_OP_neg';
        end;
        DW_OP_not: begin
          DecodeLocation := DecodeLocation + 'DW_OP_not';
        end;
        DW_OP_or: begin
          DecodeLocation := DecodeLocation + 'DW_OP_or';
        end;
        DW_OP_plus: begin
          DecodeLocation := DecodeLocation + 'DW_OP_plus';
        end;
        DW_OP_plus_uconst: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_plus_uconst, ULEB(' + IntToStr(ULEB128toOrdinal(AData))+')';
          Dec(AData);
        end;
        DW_OP_shl: begin
          DecodeLocation := DecodeLocation + 'DW_OP_shl';
        end;
        DW_OP_shr: begin
          DecodeLocation := DecodeLocation + 'DW_OP_shr';
        end;
        DW_OP_shra: begin
          DecodeLocation := DecodeLocation + 'DW_OP_shra';
        end;
        DW_OP_xor: begin
          DecodeLocation := DecodeLocation + 'DW_OP_xor';
        end;
        DW_OP_skip: begin
          DecodeLocation := DecodeLocation + 'DW_OP_skip, NumS(' + IntToStr(PSmallInt(@AData[1])^) + ',2)';
          Inc(AData, 2);
        end;
        DW_OP_bra: begin
          DecodeLocation := DecodeLocation + 'DW_OP_bra, NumS(' + IntToStr(PSmallInt(@AData[1])^) + ',2)';
          Inc(AData, 2);
        end;
        DW_OP_eq: begin
          DecodeLocation := DecodeLocation + 'DW_OP_eq';
        end;
        DW_OP_ge: begin
          DecodeLocation := DecodeLocation + 'DW_OP_ge';
        end;
        DW_OP_gt: begin
          DecodeLocation := DecodeLocation + 'DW_OP_gt';
        end;
        DW_OP_le: begin
          DecodeLocation := DecodeLocation + 'DW_OP_le';
        end;
        DW_OP_lt: begin
          DecodeLocation := DecodeLocation + 'DW_OP_lt';
        end;
        DW_OP_ne: begin
          DecodeLocation := DecodeLocation + 'DW_OP_ne';
        end;
        DW_OP_lit0..DW_OP_lit31: begin
          DecodeLocation := DecodeLocation + 'DW_OP_lit' + IntToStr(AData^ - DW_OP_lit0);
        end;
        DW_OP_reg0..DW_OP_reg31: begin
          DecodeLocation := DecodeLocation + 'DW_OP_reg' + IntToStr(AData^ - DW_OP_reg0);
        end;
        DW_OP_breg0..DW_OP_breg31: begin
          DecodeLocation := DecodeLocation + 'DW_OP_breg' + IntToStr(AData^ - DW_OP_breg0);
          Inc(AData);
          v := SLEB128toOrdinal(AData);
          Dec(AData);
          DecodeLocation := DecodeLocation + ', SLEB(';
          DecodeLocation := DecodeLocation + IntToStr(v) + ')';
        end;
        DW_OP_regx: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_regx, ULEB(' + IntToStr(ULEB128toOrdinal(AData)) + ')';
          Dec(AData);
        end;
        DW_OP_fbreg: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_fbreg, SLEB(' + IntToStr(SLEB128toOrdinal(AData)) + ')';
          Dec(AData);
        end;
        DW_OP_bregx: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_bregx, ULEB(' + IntToStr(ULEB128toOrdinal(AData)) + ')';
          v := SLEB128toOrdinal(AData);
          Dec(AData);
          DecodeLocation := DecodeLocation + ', SLEB(';
          DecodeLocation := DecodeLocation + IntToStr(v) + ')';
        end;
        DW_OP_piece: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_piece, ULEB(' + IntToStr(ULEB128toOrdinal(AData)) + ')';
          Dec(AData);
        end;
        DW_OP_deref_size: begin
          DecodeLocation := DecodeLocation + 'DW_OP_deref_size, ' + IntToStr(AData[1]);
          Inc(AData);
        end;
        DW_OP_xderef_size: begin
          DecodeLocation := DecodeLocation + 'DW_OP_xderef_size, ' + IntToStr(AData[1]);
          Inc(AData);
        end;
        DW_OP_nop: begin
          DecodeLocation := DecodeLocation + 'DW_OP_nop';
        end;
        DW_OP_push_object_address: begin
          DecodeLocation := DecodeLocation + 'DW_OP_push_object_address';
        end;
        DW_OP_call2: begin
          DecodeLocation := DecodeLocation + 'DW_OP_call2, ' + IntToStr(PWord(@AData[1])^);
          Inc(AData, 2);
        end;
        DW_OP_call4: begin
          DecodeLocation := DecodeLocation + 'DW_OP_call4, ' + IntToStr(PLongWord(@AData[1])^);
          Inc(AData, 4);
        end;
        DW_OP_call_ref: begin
          if isdwarf64 then
            DecodeLocation := DecodeLocation + 'DW_OP_call_ref, AddrB(' + MakeAddressString(@AData[1], 8) + ')'
          else
            DecodeLocation := DecodeLocation + 'DW_OP_call_ref, AddrB(' + MakeAddressString(@AData[1], 4) + ')';
          if isdwarf64 then
            Inc(AData, 8)
          else
            Inc(AData, 4);
        end;
        DW_OP_form_tls_address: begin
          DecodeLocation := DecodeLocation + 'DW_OP_form_tls_address';
        end;
        DW_OP_call_frame_cfa: begin
          DecodeLocation := DecodeLocation + 'DW_OP_call_frame_cfa';
        end;
        DW_OP_bit_piece: begin
          Inc(AData);
          u := ULEB128toOrdinal(AData);
          u2 := ULEB128toOrdinal(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_bit_piece, ULEB(' + IntToStr(u) + '), ULEB(' + IntToStr(u2) + ')';
          Dec(AData);
        end;
        DW_OP_bit_offset: begin
          DecodeLocation := DecodeLocation + 'DW_OP_bit_offset';
        end;
        DW_OP_offset: begin
          DecodeLocation := DecodeLocation + 'DW_OP_offset';
        end;
        DW_OP_implicit_value: begin
          Inc(AData);
          u := ULEB128toOrdinal(AData);
          u := ClipLen(AData, u);
          DecodeLocation := DecodeLocation + 'DW_OP_implicit_value, ULEB(' + IntToStr(u) + '), ' + ToHexCommaList(AData, u);
          Inc(AData, u);
          Dec(AData);
        end;
        DW_OP_stack_value: begin
          DecodeLocation := DecodeLocation + 'DW_OP_stack_value';
        end;
        DW_OP_implicit_pointer: begin
          sz := 4;
          if isdwarf64 then sz := 8;
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_implicit_pointer, AddrB(' + MakeAddressString(AData, sz) + ')';
          Inc(AData, sz);
          v := SLEB128toOrdinal(AData);
          Dec(AData);
          DecodeLocation := DecodeLocation + ', SLEB(' + IntToStr(v) + ')';
        end;
        DW_OP_addrx: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_addrx, ULEB(' + IntToStr(ULEB128toOrdinal(AData)) + ')';
          Dec(AData);
        end;
        DW_OP_constx: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_constx, ULEB(' + IntToStr(ULEB128toOrdinal(AData)) + ')';
          Dec(AData);
        end;
        DW_OP_entry_value: begin
          Inc(AData);
          u := ULEB128toOrdinal(AData);
          u := ClipLen(AData, u);
          DecodeLocation := DecodeLocation + 'DW_OP_entry_value, ULEB(' + IntToStr(u) + '), [' + DecodeLocation(AData, u) + ']';
          Inc(AData, u);
          Dec(AData);
        end;
        DW_OP_const_type: begin
          Inc(AData);
          u := ULEB128toOrdinal(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_const_type, ULEB(' + IntToStr(u) + ')';
          if AData <= MaxData then
            begin
              u2 := ClipLen(AData + 1, AData^);
              DecodeLocation := DecodeLocation + ', ' + ToHexCommaList(AData + 1, u2);
              Inc(AData, u2 + 1);
            end;
          Dec(AData);
        end;
        DW_OP_regval_type: begin
          Inc(AData);
          u := ULEB128toOrdinal(AData);
          u2 := ULEB128toOrdinal(AData);
          Dec(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_regval_type, ULEB(' + IntToStr(u) + '), ULEB(' + IntToStr(u2) + ')';
        end;
        DW_OP_deref_type: begin
          Inc(AData);
          u := AData^;
          Inc(AData);
          u2 := ULEB128toOrdinal(AData);
          Dec(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_deref_type, ' + IntToStr(u) + ', ULEB(' + IntToStr(u2) + ')';
        end;
        DW_OP_xderef_type: begin
          Inc(AData);
          u := AData^;
          Inc(AData);
          u2 := ULEB128toOrdinal(AData);
          Dec(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_xderef_type, ' + IntToStr(u) + ', ULEB(' + IntToStr(u2) + ')';
        end;
        DW_OP_convert: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_convert, ULEB(' + IntToStr(ULEB128toOrdinal(AData)) + ')';
          Dec(AData);
        end;
        DW_OP_reinterpret: begin
          Inc(AData);
          DecodeLocation := DecodeLocation + 'DW_OP_reinterpret, ULEB(' + IntToStr(ULEB128toOrdinal(AData)) + ')';
          Dec(AData);
        end;
        DW_OP_push_lane: begin
          DecodeLocation := DecodeLocation + 'DW_OP_push_lane';
        end;
        DW_OP_composite: begin
          DecodeLocation := DecodeLocation + 'DW_OP_composite';
        end;
        DW_OP_undefined: begin
          DecodeLocation := DecodeLocation + 'DW_OP_undefined';
        end;
        DW_OP_mod_floor: begin
          DecodeLocation := DecodeLocation + 'DW_OP_mod_floor';
        end;
        DW_OP_lo_user..DW_OP_hi_user: begin
          DecodeLocation := DecodeLocation + 'DW_OP_user, ' + IntToStr(AData^);
        end;
      else begin
        DecodeLocation := DecodeLocation + 'Unknown DW_OP_' + IntToStr(AData^);
        DecodeLocation := DecodeLocation + ' RemainCnt:' + IntToStr(MaxData - AData);
        break;
      end
      end;
      Inc(AData);
    end;
  end;

  var
    dummy : array[0..7] of byte;
    data : array of byte;
    bl : byte;
    wl : word;
    dl : dword;
    ql : qword;
    il : int64;
    i : PtrUInt;
    str : ShortString;

    procedure DumpFormBlock(sz: integer; LocExpr: Boolean);
    begin
      SetLength(Data, sz);
      er.ReadNext(data[0], sz);
      DumpAttrib := DumpAttrib + ToHexCommaList(@data[0], sz);
      if LocExpr then
        DumpAttrib := DumpAttrib + ' # ' + DecodeLocation(@data[0], sz);
    end;

  begin
    DumpAttrib := '';
    Val := -1;
    case form of
      DW_FORM_addr:
        begin
          er.ReadNext(dummy,header64.address_size);
          // TODO: big endian
          DumpAttrib := ToHex(@dummy[0], header64.address_size);
        end;
      DW_FORM_block,
      DW_FORM_exprloc:
        begin
          ql:=er.ReadULEB128;
          DumpFormBlock(ql, True);
        end;
      DW_FORM_block1:
        begin
          bl:=er.ReadNext;
          DumpFormBlock(bl, (attr=DW_AT_location) or (attr=DW_AT_data_bit_offset) or (attr=DW_AT_data_member_location));
        end;
      DW_FORM_block2:
        begin
          er.ReadNext(wl,SizeOf(wl));
          DumpFormBlock(wl, (attr=DW_AT_location) or (attr=DW_AT_data_bit_offset) or (attr=DW_AT_data_member_location));
        end;
      DW_FORM_block4:
        begin
          er.ReadNext(dl,SizeOf(dl));
          DumpFormBlock(dl, (attr=DW_AT_location) or (attr=DW_AT_data_bit_offset) or (attr=DW_AT_data_member_location));
        end;
      DW_FORM_flag,
      DW_FORM_data1:
        begin
          er.ReadNext(bl,1);
          Val := bl;
          DumpAttrib := IntToStr(bl);
        end;
      DW_FORM_data2:
        begin
          er.ReadNext(wl,2);
          Val := wl;
          DumpAttrib := IntToStr(wl);
        end;
      DW_FORM_data4:
        begin
          er.ReadNext(dl,4);
          Val := dl;
          DumpAttrib := IntToStr(dl);
        end;
      DW_FORM_data8:
        begin
          er.ReadNext(ql,8);
          Val := int64(ql);
          DumpAttrib := IntToStr(ql);
        end;
      DW_FORM_udata:
        begin
          ql := er.ReadULEB128;
          Val := int64(ql);
          DumpAttrib := IntToStr(ql);
        end;
      DW_FORM_sdata:
        begin
          il := er.ReadLEB128;
          Val := il;
          DumpAttrib := IntToStr(il);
        end;
      DW_FORM_ref1:
        begin
          er.ReadNext(dummy,1);
          DumpAttrib := ToHex(@dummy[0],1);
        end;
      DW_FORM_ref2:
        begin
          er.ReadNext(dummy,2);
          DumpAttrib := ToHex(@dummy[0],2);
        end;
      DW_FORM_ref4:
        begin
          er.ReadNext(dummy,4);
          DumpAttrib := ToHex(@dummy[0],4);
        end;
      DW_FORM_ref8:
        begin
          er.ReadNext(dummy,8);
          DumpAttrib := ToHex(@dummy[0],8);
        end;
      DW_FORM_ref_udata:
        begin
          ql := er.ReadULEB128;
          DumpAttrib := ToHex(PByte(@ql),8);
        end;
      DW_FORM_ref_addr:
        { the size of DW_FORM_ref_addr changed between DWAWRF2 and later versions:
          in DWARF2 it depends on the architecture address size, in later versions on the DWARF type (32 bit/64 bit)
        }
        begin
          i := 4;
          if header64.version>2 then
            begin
              if isdwarf64 then i := 8;
            end
          else
            begin
              { address size for DW_FORM_ref_addr must be at least 32 bits }
              { this is compatible with Open Watcom on i8086 }
              if header64.address_size >= 4 then i := header64.address_size;
            end;
          er.ReadNext(dummy,i);
          DumpAttrib := ToHex(@dummy[0],i) + '_R'; // mark as REF-ADDR
        end;
      DW_FORM_string:
        begin
          er.ReadString(@str);
          DumpAttrib := str;
        end;

      DW_FORM_strp,
      DW_FORM_sec_offset,
      DW_FORM_line_strp,
      DW_FORM_strp_sup:
        if isdwarf64 then begin
          er.ReadNext(dummy,8);
          DumpAttrib := ToHex(@dummy[0],8);
        end
        else begin
          er.ReadNext(dummy,4);
          DumpAttrib := ToHex(@dummy[0],4);
        end;
      DW_FORM_indirect:
        begin
          ql := er.ReadULEB128;
          il := 0;
          { with an indirect form the value of an implicit const is stored in the entry }
          if ql = DW_FORM_implicit_const then
            il := er.ReadLEB128;
          DumpAttrib := DwarfAttributeFormToString(ql) + ': ' + DumpAttrib(er, attr, ql, Val, isdwarf64, header64, il);
        end;
      DW_FORM_implicit_const:
        begin
          Val := AImplicitValue;
          DumpAttrib := IntToStr(AImplicitValue);
        end;
      DW_FORM_flag_present:
        begin
          DumpAttrib := 'TRUE';
          //Val := 1;
        end;
      DW_FORM_ref_sig8:
        begin
          er.ReadNext(dummy,8);
          DumpAttrib := ToHex(@dummy[0],8);
        end;

      DW_FORM_ref_sup4:
        begin
          er.ReadNext(dummy,4);
          DumpAttrib := ToHex(@dummy[0],4);
        end;
      DW_FORM_ref_sup8:
        begin
          er.ReadNext(dummy,8);
          DumpAttrib := ToHex(@dummy[0],8);
        end;
      DW_FORM_data16:
        begin
          SetLength(data, 16);
          er.ReadNext(data[0], 16);
          DumpAttrib := ToHex(@data[0],16);
        end;
      { indexes into a table, which is found by the base attribute of the unit
        (DW_AT_str_offsets_base, DW_AT_addr_base, ...): the index is returned }
      DW_FORM_strx,
      DW_FORM_addrx,
      DW_FORM_loclistx,
      DW_FORM_rnglistx:
        DumpAttrib := IntToStr(er.ReadULEB128);
      DW_FORM_strx1,
      DW_FORM_addrx1:
        begin
          ql := 0;
          er.ReadNext(ql, 1);
          DumpAttrib := IntToStr(ql);
        end;
      DW_FORM_strx2,
      DW_FORM_addrx2:
        begin
          ql := 0;
          er.ReadNext(ql, 2);
          DumpAttrib := IntToStr(ql);
        end;
      DW_FORM_strx3,
      DW_FORM_addrx3:
        begin
          ql := 0;
          er.ReadNext(ql, 3);
          DumpAttrib := IntToStr(ql);
        end;
      DW_FORM_strx4,
      DW_FORM_addrx4:
        begin
          ql := 0;
          er.ReadNext(ql, 4);
          DumpAttrib := IntToStr(ql);
        end;

      else
        begin
          writeln(stderr,'Internal error: unknown dwarf form: $',hexstr(form,2));
          er.ReadNext;
          exit;
        end;
    end;
  end;


function ReadHeader64(var er: TEReader; const file_offset: QWord; var isdwarf64: boolean;
  var header64: TDebugInfoProgramHeader64): QWord;
var
  { we need both headers on the stack, although we only use the 64 bit one internally }
  header32 : TDebugInfoProgramHeader32;
  header64_v5 : TDebugInfoProgramHeader64_v5 absolute header64;
  header32_v5 : TDebugInfoProgramHeader32_v5 absolute header32;
  temp_length : DWord;
  unit_length : QWord;
  i : PtrInt;
  o: DWord;
begin
  isdwarf64 := False;
  header64 := Default(TDebugInfoProgramHeader64);

  er.ReadNext(temp_length, sizeof(temp_length));
  if (temp_length <> $ffffffff) then begin
    unit_length := temp_length + sizeof(temp_length)
  end else begin
    er.ReadNext(unit_length, sizeof(unit_length));
    inc(unit_length, 12);
  end;

  ReadHeader64 := file_offset + unit_length;

  er.SetRange(file_offset, unit_length);

  DEBUG_WRITELN('Unit length: ', unit_length);
  if (temp_length <> $ffffffff) then begin
    DEBUG_WRITELN('32 bit DWARF detected');
    er.ReadNext(header32, sizeof(header32));
    { compilation unit versions 2 to 5 are supported }
    if (header32.version < 2) or (header32.version > 5) then
      exit;

    if header32.version >= 5 then begin
      if not (header32_v5.unit_type in [DW_UT_compile, DW_UT_type, DW_UT_partial,
                                         DW_UT_skeleton, DW_UT_split_compile, DW_UT_split_type]) then
        exit;

      er.ReadNext((PByte(@header32_v5)+SizeOf(header32))^, SizeOf(header32_v5)-SizeOf(header32));
      i := header32_v5.address_size;
      o := header32_v5.debug_abbrev_offset;
      case header32_v5.unit_type of
        DW_UT_skeleton, DW_UT_split_compile: er.ReadNext(nil^, 8);      { dwo_id }
        DW_UT_type, DW_UT_split_type:        er.ReadNext(nil^, 8 + 4);  { type_signature, type_offset }
      end;
      header32.address_size := i;
      header32.debug_abbrev_offset := o;
    end;

    header64.magic := $ffffffff;
    header64.unit_length := header32.unit_length;
    header64.version := header32.version;
    header64.debug_abbrev_offset := header32.debug_abbrev_offset;
    header64.address_size := header32.address_size;
    isdwarf64:=false;
  end else begin
    DEBUG_WRITELN('64 bit DWARF detected');
    er.ReadNext(header64, sizeof(header64));
    if (header64.version < 2) or (header64.version > 5) then
      exit;

    if header64.version >= 5 then begin
      if not (header64_v5.unit_type in [DW_UT_compile, DW_UT_type, DW_UT_partial,
                                         DW_UT_skeleton, DW_UT_split_compile, DW_UT_split_type]) then
        exit;

      er.ReadNext((PByte(@header64_v5)+SizeOf(header64))^, SizeOf(header64_v5)-SizeOf(header64));
      i := header64_v5.address_size;
      o := header64_v5.debug_abbrev_offset;
      case header64_v5.unit_type of
        DW_UT_skeleton, DW_UT_split_compile: er.ReadNext(nil^, 8);      { dwo_id }
        DW_UT_type, DW_UT_split_type:        er.ReadNext(nil^, 8 + 8);  { type_signature, type_offset }
      end;
      header64.address_size := i;
      header64.debug_abbrev_offset := o;
    end;
    isdwarf64:=true;
  end;

  DEBUG_WRITELN('debug_abbrev_offset: ',header64.debug_abbrev_offset);
  DEBUG_WRITELN('address_size: ',header64.address_size);
end;

function DumpCompilationUnitForFunctionName(var er: TEReader; const file_offset : QWord; AnUnitName: String; AResProc: TDwarfDumpProc) : QWord;
var
  { we need both headers on the stack, although we only use the 64 bit one internally }
  header64 : TDebugInfoProgramHeader64;
  isdwarf64 : boolean;
  abbrev,
  level : Integer;
  i : PtrInt;
  val, ref_addr_base: int64;
  prev_base,prev_size : TFilePos;
  prev_pos : TFilePos;
  s, hdinf: string;
  data: TAbbrevData;

begin
  DumpCompilationUnitForFunctionName := ReadHeader64(er, file_offset, isdwarf64, header64);
  if isdwarf64 then
    hdinf := '// 64bit DWARF-'
  else
    hdinf := '// 32bit DWARF-';
  hdinf := hdinf + IntToStr(header64.version);
  hdinf := hdinf + ' AddrSz: ' + IntToStr(header64.address_size);
  { an unsupported unit leaves the header empty: skip it }
  if header64.version = 0 then
    exit;

  { not nice, but we have to read the abbrev section after the start of the debug_info section has been read }
  prev_size:=er.limit-er.base;
  prev_base:=er.base;
  prev_pos:=er.Pos;
  er.SetRange(Dwarf_Debug_Abbrev_Section_Offset+header64.debug_abbrev_offset,Dwarf_Debug_Abbrev_Section_Size);
  ReadAbbrevTable(er, data);

  { restore previous reading state and position }
  er.SetRange(prev_base,prev_size);
  er.Seek(prev_pos);

  AnUnitName := UpperCase(AnUnitName);
  prev_pos:=er.Pos;
  ref_addr_base := file_offset - Dwarf_Debug_Info_Section_Offset;
  abbrev:=er.ReadULEB128;
  level:=0;
  while (abbrev <> 0) do
    begin
      if abbrev>=Length(data.Abbrev_Tags) then { Safeguard. }
      begin
        DEBUG_WRITELN('Bad abbreviation ID (', abbrev, ')!');
        exit;
      end;
      DEBUG_WRITELN('Next abbrev: ',abbrev);
      AResProc(level, prev_pos, prev_pos+ref_addr_base, True,
        DwarfTagToString(integer(data.Abbrev_Tags[abbrev])), '', '', '');
      hdinf := '';

      for i:=0 to high(data.Abbrev_Attrs[abbrev]) do begin
        s := DumpAttrib(er, data.Abbrev_Attrs[abbrev][i].attr, data.Abbrev_Attrs[abbrev][i].form, val, isdwarf64, header64,
          data.Abbrev_Attrs[abbrev][i].value);
        if (AnUnitName <> '') and (data.Abbrev_Attrs[abbrev][i].attr = DW_AT_name)
        then begin
          if (UpperCase(s) <> AnUnitName) and
             (copy(UpperCase(s), Length(s)-Length(AnUnitName), Length(AnUnitName)+1) <> '/'+AnUnitName) and
             (copy(UpperCase(s), Length(s)-Length(AnUnitName), Length(AnUnitName)+1) <> '\'+AnUnitName)
          then
            exit;
        end;
        if val >= 0 then begin
          case data.Abbrev_Attrs[abbrev][i].attr of
            DW_AT_language:      s := s + ' ' + DwarfLanguageToString(val);
            DW_AT_encoding:      s := s + ' ' + DwarfBaseTypeEncodingToString(val);
            DW_AT_accessibility: s := s + ' ' + DwarfAccessibilityToString(val);
          end;
        end;
        AResProc(level, 0, 0, False,
          DwarfAttributeToString(integer(data.Abbrev_Attrs[abbrev][i].attr)),
          DwarfAttributeFormToString(integer(data.Abbrev_Attrs[abbrev][i].form)),
          s, ''
          );
      end;

      if data.Abbrev_Children[abbrev]<>0 then
        inc(level);

      prev_pos:=er.Pos;
      abbrev:=er.ReadULEB128;
      { skip entries signaling that no more child entries are following }
      while (level>0) and (abbrev=0) do
        begin
          dec(level);
          prev_pos:=er.Pos;
          abbrev:=er.ReadULEB128;
        end;
      AnUnitName := '';
    end;
end;



procedure DumpDwarfInfo(AResProc: TDwarfDumpProc; AFileName: String; AnUnitName: String);
var
  current_offset,
  end_offset: QWord;
  er: TEReader;

begin
  if not OpenDwarf(AFileName) then
    exit;

  current_offset := Dwarf_Debug_Info_Section_Offset;
  end_offset := Dwarf_Debug_Info_Section_Offset + Dwarf_Debug_Info_Section_Size;

  er.Init(e);
  while (current_offset < end_offset) do begin
    DEBUG_WRITELN('Reading .debug_info at section offset $',hexStr(current_offset-Dwarf_Debug_Info_Section_Offset,16));

    er.SetRange(current_offset, end_offset - current_offset);
    current_offset := DumpCompilationUnitForFunctionName(er, current_offset, AnUnitName, AResProc);
  end;

  CloseDwarfFile(e);
end;

end.

