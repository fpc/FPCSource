{
    This file is part of the Free Pascal run time library.

    This file is based on lnfodwarf.

    Copyright (c) 2006 by Thomas Schatzl, member of the FreePascal
    Development team
    Parts (c) 2000 Peter Vreman (adapted from original dwarfs line
    reader)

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
{$IFNDEF FPC_DOTTEDUNITS}
unit readdwarf;
{$ENDIF FPC_DOTTEDUNITS}

interface

{$S-}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.ExeInfo;
{$ELSE FPC_DOTTEDUNITS}
uses
  exeinfo;
{$ENDIF FPC_DOTTEDUNITS}

type

  TDebugInfoProgramHeader64 = packed record
    magic : DWord;
    unit_length : QWord;
    version : Word;
    debug_abbrev_offset : QWord;
    address_size : Byte;
  end;
  PDebugInfoProgramHeader64 = ^TDebugInfoProgramHeader64;

  TDebugInfoProgramHeader64_v5 = packed record // DWARF 5
    magic : DWord;
    unit_length : QWord;
    version : Word;
    unit_type: byte;
    address_size : Byte;
    debug_abbrev_offset : QWord;
  end;

  TDebugInfoProgramHeader32= packed record
    unit_length : DWord;
    version : Word;
    debug_abbrev_offset : DWord;
    address_size : Byte;
  end;
  PDebugInfoProgramHeader32 = ^TDebugInfoProgramHeader32;

  TDebugInfoProgramHeader32_v5= packed record // Dwarf 5
    unit_length : DWord;
    version : Word;
    unit_type: byte;
    address_size : Byte;
    debug_abbrev_offset : DWord;
  end;

{$ifdef cpui8086}
  TFilePos = LongInt;
{$else cpui8086}
  TFilePos = SizeInt;
{$endif cpui8086}

  PExeFile = ^TExeFile;

  TEReader = object
    bufstart, base, limit: Int64; { All of these are absolute. }
    bufp, bufe: pByte; { bufp = pointer into buf, bufe - bufp = available bytes. }
    buf: array[0 .. 1023] of byte;
    exe: PExeFile; { The file being read. }
    procedure Init(var aExe: TExeFile);
    procedure SetRange(aBase, aSize : Int64);
    function Pos : TFilePos; { Relative to base. }
    procedure Seek(newIndex : Int64); { Relative to base. }
    function ReadNext : longint; inline;
    function ReadNext(var dest; size : SizeInt) : Boolean;
    function ReadULEB128 : QWord;
    function ReadLEB128 : Int64;
    procedure SkipLEB128s(count : longint);
    function ReadAddress(addr_size: smallint) : PtrUInt;
  {$ifdef CPUI8086}
    function ReadSegment() : Word;
  {$endif CPUI8086}
    function ReadString(sp: PShortstring) : SizeInt;
    function ReadUHalf : Word;
  private
    function ReadNextBuffer : longint;
  end;

{ Opens AFileName, or the file its debug link names, and locates .debug_info and
  .debug_abbrev. e.processaddress keeps the value read from AFileName.
  Returns False, with the file closed, on failure. }
function OpenDwarfFile(var e: TExeFile; const AFileName: ansistring): boolean;
procedure CloseDwarfFile(var e: TExeFile);

implementation

{$MACRO ON}

{ $DEFINE DEBUG_DWARF_PARSER}
{$ifdef DEBUG_DWARF_PARSER}
  {$define DEBUG_WRITELN := WriteLn}
{$else}
  {$define DEBUG_WRITELN := //}
{$endif}

procedure CloseDwarfFile(var e: TExeFile);
begin
  if e.isopen then
    CloseExeFile(e);
end;


function OpenDwarfFile(var e: TExeFile; const AFileName: ansistring): boolean;
var
  oldprocessaddress: TExeProcessAddress;
  dbgfn : shortstring;
begin
  OpenDwarfFile:=false;

  // Close previously opened file
  CloseDwarfFile(e);

  // Open exe file or debug link
  if not OpenExeFile(e,AFileName) then
    exit;
  if ReadDebugLink(e,dbgfn) then
    begin
      oldprocessaddress:=e.processaddress;
      CloseExeFile(e);
      if not OpenExeFile(e,dbgfn) then
        exit;
      e.processaddress:=oldprocessaddress;
    end;

  OpenDwarfFile:=true;
end;


procedure TEReader.Init(var aExe: TExeFile);
begin
  exe := @aExe;
  bufstart := 0;
  base := 0;
  limit := 0;
  bufp := pByte(buf);
  bufe := bufp;
end;

procedure TEReader.SetRange(aBase, aSize : Int64);
begin
  { an invalid range is read as empty }
  if (aBase < 0) or (aSize < 0) or (aSize > High(Int64) - aBase) then
    begin
      if aBase < 0 then
        aBase := 0;
      aSize := 0;
    end;
  base := aBase;
  limit := base + aSize;
  Seek(0);
  if limit < bufstart + (bufe - pByte(buf)) then
    begin
      bufe := pByte(buf) + (limit - bufstart); { Respect the limit if the buffer was reused. Probably unreachable, but just in case... }
      System.Seek(exe^.f, limit);
    end;
end;


function TEReader.Pos() : TFilePos;
begin
  Pos := (bufstart - base) + (bufp - pByte(buf));
end;


procedure TEReader.Seek(newIndex : Int64);
var
  gpos : Int64;
begin
  { a position outside the range is read as end of data }
  if (newIndex < 0) or (newIndex > limit - base) then
    gpos := limit
  else
    gpos := base + newIndex;
  if (gpos >= bufstart) and (gpos <= bufstart + (bufe - pByte(buf))) then
    bufp := pByte(buf) + (gpos - bufstart) { Reuse the buffer. }
  else
    begin
      bufstart := gpos;
      System.Seek(exe^.f, gpos);
      bufp := pByte(buf);
      bufe := bufp;
    end;
end;


{ Returns the next Byte from the input stream, or -1 if there has been
  an error }
function TEReader.ReadNext() : Longint;
begin
  if (bufp = bufe) and (ReadNextBuffer <= 0) then
    exit(-1);
  ReadNext := bufp^;
  inc(bufp);
end;

{ Reads the next size bytes into dest. Returns true if successful,
  false otherwise. Note that dest may be partially overwritten after
  returning false. dest = nil^ - skip size bytes. }
function TEReader.ReadNext(var dest; size : SizeInt) : Boolean;
var
  bytesread : SizeInt;
  d: PByte;
begin
  d := @dest;
  while (size > 0) and ((bufp < bufe) or (ReadNextBuffer > 0)) do
    begin
      bytesread := bufe - bufp;
      if bytesread > size then bytesread := size;
      if Assigned(d) then
        begin
          Move(bufp^, d^, bytesread);
          inc(d, bytesread);
        end;
      inc(bufp, bytesread);
      dec(size, bytesread);
    end;
  ReadNext := size = 0;
end;


{ Reads an unsigned LEB encoded number from the input stream }
function TEReader.ReadULEB128() : QWord;
var
  shift : cardinal;
begin
  shift := 0;
  ReadULEB128 := 0;
  repeat
    if (bufp = bufe) and (ReadNextBuffer <= 0) then break;
    ReadULEB128 := ReadULEB128 or (QWord(bufp^ and $7f) shl shift);
    inc(bufp);
    inc(shift, 7);
  until ((bufp[-1] and $80) = 0);
end;

{ Reads a signed LEB encoded number from the input stream }
function TEReader.ReadLEB128() : Int64;
var
  shift : cardinal;
begin
  shift := 0;
  ReadLEB128 := 0;
  repeat
    if (bufp = bufe) and (ReadNextBuffer <= 0) then break;
    ReadLEB128 := ReadLEB128 or (Int64(bufp^ and $7f) shl shift);
    inc(bufp);
    inc(shift, 7);
  until ((bufp[-1] and $80) = 0);
  { extend sign. }
  ReadLEB128 := ReadLEB128 or -(ReadLEB128 and (Int64(1) shl (shift-1)));
end;


procedure TEReader.SkipLEB128s(count : longint);
{$ifdef DEBUG_DWARF_PARSER}
var temp : QWord;
{$endif DEBUG_DWARF_PARSER}
begin
  while count > 0 do
  begin
{$ifdef DEBUG_DWARF_PARSER}
    temp := ReadLEB128();
    DEBUG_WRITELN('Skipping LEB128 : ', temp);
{$else DEBUG_DWARF_PARSER}
    repeat
      if (bufp = bufe) and (ReadNextBuffer <= 0) then exit;
      inc(bufp);
    until bufp[-1] and $80 = 0;
{$endif DEBUG_DWARF_PARSER}
    dec(count);
  end;
end;


{ Reads an address from the current input stream }
function TEReader.ReadAddress(addr_size: smallint) : PtrUInt;
begin
  ReadAddress := 0;
{$ifdef CPUI8086}
  if (addr_size = 4) or (addr_size = 2) then
{$endif}
    ReadNext(ReadAddress, sizeof(ReadAddress));
end;

{$ifdef CPUI8086}
{ Reads a segment from the current input stream }
function TEReader.ReadSegment() : Word;
begin
  ReadSegment := 0;
  ReadNext(ReadSegment, sizeof(ReadSegment));
end;
{$endif CPUI8086}


{ Reads a zero-terminated string from the current input stream. If the
  string is larger than 255 chars (maximum allowed number of elements in
  a ShortString, excess characters will be chopped off.
  sp can be nil if not required. Returns the length of the string
  (even when sp is nil; also can return >255 if it was past the shortstring limit). }
function TEReader.ReadString(sp: PShortstring) : SizeInt;
var
  nbufpart,zp,nmove : SizeInt;
begin
  if Assigned(sp) then
    sp^[0] := #0;
  ReadString := 0;
  repeat
    if (bufp = bufe) and (ReadNextBuffer <= 0) then
    begin
      if Assigned(sp) then
        sp^ := '';
      exit(0); { unexpected end of file occurred }
    end;
    nbufpart := bufe - bufp;
    zp := IndexByte(bufp^, nbufpart, 0); { Search #0 in the available buffer. }
    if zp >= 0 then nbufpart := zp; { #0 found, copy up to it (otherwise copy the entire available buffer, and don't end). }
    if Assigned(sp) then
    begin
      nmove := 255 - length(sp^);
      if nmove > nbufpart then nmove := nbufpart;
      Move(bufp^, sp^[1 + length(sp^)], nmove);
      inc(byte(sp^[0]), nmove);
    end;
    inc(ReadString, nbufpart);
    inc(bufp, nbufpart);
  until zp >= 0;
  inc(bufp); { Null terminator. }
end;


{ Reads an unsigned Half from the current input stream }
function TEReader.ReadUHalf() : Word;
begin
  ReadUHalf := 0;
  ReadNext(ReadUHalf, sizeof(ReadUHalf));
end;

function TEReader.ReadNextBuffer : longint;
begin
  inc(bufstart, bufp - pByte(buf));
  ReadNextBuffer := limit - bufstart;
  if ReadNextBuffer > 0 then begin
    if ReadNextBuffer > length(buf) then ReadNextBuffer := length(buf);
    BlockRead(exe^.f, buf, ReadNextBuffer, ReadNextBuffer);
  end;
  bufp := pByte(buf);
  bufe := pByte(buf) + ReadNextBuffer;
end;

end.
