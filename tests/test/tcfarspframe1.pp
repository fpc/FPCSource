{ %cpu=x86_64 }
{ %target=linux }
{ %opt=-O2 -gw2 }
{ The call frame information of a routine without a frame pointer that pushes
  the registers it saves: after each push the CFA is one slot further and the
  register lies just below the return address, before and after the locals are
  allocated; in the epilogue the CFA moves back one slot with each pop. Read
  from the program's own .debug_frame. }
program tcfarspframe1;

{$mode objfpc}

uses
  sysutils, classes;

const
  DW_CFA_advance_loc = $40;
  DW_CFA_offset = $80;
  DW_CFA_restore = $c0;
  DW_CFA_nop = $00;
  DW_CFA_advance_loc1 = $02;
  DW_CFA_advance_loc2 = $03;
  DW_CFA_advance_loc4 = $04;
  DW_CFA_offset_extended = $05;
  DW_CFA_restore_extended = $06;
  DW_CFA_undefined = $07;
  DW_CFA_def_cfa = $0c;
  DW_CFA_def_cfa_register = $0d;
  DW_CFA_def_cfa_offset = $0e;
  RegRSP = 7;
  RegCount = 17;

type
  TRow = record
    Loc: QWord;
    CfaReg: longint;
    CfaOfs: int64;
    { offset of a saved register from the CFA, 0 if not saved }
    Saved: array[0..RegCount-1] of int64;
  end;
  TRows = array of TRow;

var
  Data: TBytes;
  FrameOfs, FrameEnd: QWord;
  Failures: longint = 0;
  WorkPC, KeepPC: codepointer;
  Sink: PtrInt;

function Other(i: PtrInt): PtrInt; noinline;
begin
  Result:=i*3+1;
end;

{ pushes registers it keeps across its calls and has locals }
function Work(a, b: PtrInt): PtrInt; noinline;
var
  buf: array[0..15] of PtrInt;
  i: PtrInt;
begin
  for i:=0 to 15 do
    buf[i]:=a*i+b;
  Result:=0;
  for i:=0 to 15 do
    Result:=Result+buf[i]*Other(i);
  WorkPC:=get_pc_addr;
end;

{ pushes registers it keeps across its calls }
function Keep(a, b, c: PtrInt): PtrInt; noinline;
begin
  Result:=Other(a)+b;
  Result:=Result+Other(b)*c;
  Result:=Result+Other(c)*a;
  KeepPC:=get_pc_addr;
end;

procedure Fail(const aMsg: string);
begin
  writeln('FAIL: ',aMsg);
  inc(Failures);
end;

function U8(aPos: QWord): byte;
begin
  Result:=Data[aPos];
end;

function U16(aPos: QWord): word;
begin
  Result:=Data[aPos] or (word(Data[aPos+1]) shl 8);
end;

function U32(aPos: QWord): longword;
begin
  Result:=U16(aPos) or (longword(U16(aPos+2)) shl 16);
end;

function U64(aPos: QWord): QWord;
begin
  Result:=U32(aPos) or (QWord(U32(aPos+4)) shl 32);
end;

function ULEB(var aPos: QWord): QWord;
var
  b: byte;
  s: longint;
begin
  Result:=0;
  s:=0;
  repeat
    b:=Data[aPos];
    inc(aPos);
    Result:=Result or (QWord(b and $7f) shl s);
    inc(s,7);
  until (b and $80)=0;
end;

function SLEB(var aPos: QWord): int64;
var
  b: byte;
  s: longint;
begin
  Result:=0;
  s:=0;
  repeat
    b:=Data[aPos];
    inc(aPos);
    Result:=Result or (int64(b and $7f) shl s);
    inc(s,7);
  until (b and $80)=0;
  if (s<64) and ((b and $40)<>0) then
    Result:=Result or (int64(-1) shl s);
end;

function FindDebugFrame: boolean;
var
  f: TFileStream;
  shoff, i, sh, strtab: QWord;
  shentsize, shnum, shstrndx: word;
  name: string;
  p: QWord;
begin
  Result:=false;
  f:=TFileStream.Create(ParamStr(0),fmOpenRead or fmShareDenyNone);
  try
    SetLength(Data,f.Size);
    f.ReadBuffer(Data[0],f.Size);
  finally
    f.Free;
  end;
  if (Length(Data)<64) or (Data[0]<>$7f) or (Data[1]<>ord('E')) or (Data[2]<>ord('L')) or (Data[3]<>ord('F')) or
     (Data[4]<>2) then
    exit;
  shoff:=U64($28);
  shentsize:=U16($3a);
  shnum:=U16($3c);
  shstrndx:=U16($3e);
  strtab:=U64(shoff+QWord(shstrndx)*shentsize+$18);
  for i:=0 to shnum-1 do
    begin
      sh:=shoff+i*shentsize;
      p:=strtab+U32(sh);
      name:='';
      while Data[p]<>0 do
        begin
          name:=name+chr(Data[p]);
          inc(p);
        end;
      if name='.debug_frame' then
        begin
          FrameOfs:=U64(sh+$18);
          FrameEnd:=FrameOfs+U64(sh+$20);
          exit(true);
        end;
    end;
end;

{ runs call frame instructions from aPos to aEnd, appending a row each time
  the location advances; caf / daf: the CIE's alignment factors }
procedure Interpret(aPos, aEnd: QWord; caf: QWord; daf: int64; var aRow: TRow; var aRows: TRows);
var
  op: byte;
  r: QWord;

  procedure Advance(aDelta: QWord);
  begin
    SetLength(aRows,Length(aRows)+1);
    aRows[High(aRows)]:=aRow;
    inc(aRow.Loc,aDelta*caf);
  end;

  procedure SetSaved(aReg: QWord; aOfs: int64);
  begin
    if aReg<RegCount then
      aRow.Saved[aReg]:=aOfs;
  end;

begin
  while aPos<aEnd do
    begin
      op:=U8(aPos);
      inc(aPos);
      case op and $c0 of
        DW_CFA_advance_loc:
          Advance(op and $3f);
        DW_CFA_offset:
          SetSaved(op and $3f,int64(ULEB(aPos))*daf);
        DW_CFA_restore:
          SetSaved(op and $3f,0);
        else
          case op of
            DW_CFA_nop:
              ;
            DW_CFA_advance_loc1:
              begin
                Advance(U8(aPos));
                inc(aPos);
              end;
            DW_CFA_advance_loc2:
              begin
                Advance(U16(aPos));
                inc(aPos,2);
              end;
            DW_CFA_advance_loc4:
              begin
                Advance(U32(aPos));
                inc(aPos,4);
              end;
            DW_CFA_offset_extended:
              begin
                r:=ULEB(aPos);
                SetSaved(r,int64(ULEB(aPos))*daf);
              end;
            DW_CFA_restore_extended:
              SetSaved(ULEB(aPos),0);
            DW_CFA_undefined:
              ULEB(aPos);
            DW_CFA_def_cfa:
              begin
                aRow.CfaReg:=ULEB(aPos);
                aRow.CfaOfs:=ULEB(aPos);
              end;
            DW_CFA_def_cfa_register:
              aRow.CfaReg:=ULEB(aPos);
            DW_CFA_def_cfa_offset:
              aRow.CfaOfs:=ULEB(aPos);
            else
              begin
                Fail('call frame instruction $'+IntToHex(op,2)+' not read by this test');
                exit;
              end;
          end;
      end;
    end;
  SetLength(aRows,Length(aRows)+1);
  aRows[High(aRows)]:=aRow;
end;

{ the rows of the FDE that covers aPC }
function RowsAt(aPC: QWord; out aRows: TRows): boolean;
var
  p, len, id, initloc, range, cie, cielen, q, caf: QWord;
  daf: int64;
  row: TRow;
begin
  Result:=false;
  aRows:=nil;
  p:=FrameOfs;
  while p+8<=FrameEnd do
    begin
      len:=U32(p);
      { a terminator another object left }
      if len=0 then
        begin
          inc(p,4);
          continue;
        end;
      if len=$ffffffff then
        begin
          Fail('64-bit DWARF frame entry not read by this test');
          exit;
        end;
      id:=U32(p+4);
      if id<>$ffffffff then
        begin
          initloc:=U64(p+8);
          range:=U64(p+16);
          if (aPC>=initloc) and (aPC<initloc+range) then
            begin
              cie:=FrameOfs+id;
              cielen:=U32(cie);
              { version 1, empty augmentation }
              if (U8(cie+8)<>1) or (U8(cie+9)<>0) then
                begin
                  Fail('CIE version or augmentation not read by this test');
                  exit;
                end;
              q:=cie+10;
              caf:=ULEB(q);
              daf:=SLEB(q);
              inc(q);
              FillChar(row,SizeOf(row),0);
              row.Loc:=initloc;
              Interpret(q,cie+4+cielen,caf,daf,row,aRows);
              aRows:=nil;
              row.Loc:=initloc;
              Interpret(p+24,p+4+len,caf,daf,row,aRows);
              exit(true);
            end;
        end;
      inc(p,4+len);
    end;
end;

procedure Dump(const aRows: TRows);
var
  i, r: longint;
  s: string;
begin
  for i:=0 to High(aRows) do
    begin
      s:='  +'+IntToStr(aRows[i].Loc-aRows[0].Loc)+' cfa r'+IntToStr(aRows[i].CfaReg)+'+'+IntToStr(aRows[i].CfaOfs);
      for r:=0 to RegCount-2 do
        if aRows[i].Saved[r]<>0 then
          s:=s+' r'+IntToStr(r)+'@'+IntToStr(aRows[i].Saved[r]);
      writeln(s);
    end;
end;

procedure Check(const aName: string; aPC: codepointer);
var
  rows: TRows;
  i, b, n, k, r, before: longint;
  ofs: int64;
  found: boolean;
begin
  if not RowsAt(QWord(aPC),rows) then
    begin
      Fail(aName+': no FDE covers its body');
      exit;
    end;
  before:=Failures;
  b:=-1;
  for i:=0 to High(rows) do
    begin
      if rows[i].CfaReg<>RegRSP then
        Fail(aName+': row '+IntToStr(i)+' has its CFA on register '+IntToStr(rows[i].CfaReg)+', not on the stack pointer');
      if rows[i].Loc<=QWord(aPC) then
        b:=i;
    end;
  if b<0 then
    begin
      Fail(aName+': no row before its body');
      exit;
    end;
  { the registers saved in the body }
  n:=0;
  for r:=0 to RegCount-2 do
    if rows[b].Saved[r]<>0 then
      inc(n);
  if n=0 then
    Fail(aName+': saves no register in its body, so it does not have the shape this test needs');
  { each saved register lies just below the return address: CFA-16, -24, ... }
  for k:=1 to n do
    begin
      ofs:=-(8+8*k);
      found:=false;
      for r:=0 to RegCount-2 do
        if rows[b].Saved[r]=ofs then
          found:=true;
      if not found then
        Fail(aName+': in the body no saved register at CFA'+IntToStr(ofs));
    end;
  { the prologue: one row per push }
  if rows[0].CfaOfs<>8 then
    Fail(aName+': its first row has CFA offset '+IntToStr(rows[0].CfaOfs)+', expected 8');
  for k:=1 to n do
    if (k>High(rows)) or (rows[k].CfaOfs<>8+8*k) then
      Fail(aName+': after push '+IntToStr(k)+' the CFA offset is not '+IntToStr(8+8*k));
  { the epilogue: a row where the locals are released, then from 8+8n back to
    8, one slot per pop }
  i:=b+1;
  if rows[b].CfaOfs<>8+8*n then
    begin
      if (i>High(rows)) or (rows[i].CfaOfs<>8+8*n) then
        Fail(aName+': no row with the CFA offset '+IntToStr(8+8*n)+' after the locals are released')
      else
        inc(i);
    end;
  for k:=n-1 downto 0 do
    begin
      if (i>High(rows)) or (rows[i].CfaOfs<>8+8*k) then
        Fail(aName+': in the epilogue the CFA offset does not reach '+IntToStr(8+8*k)+' one slot at a time')
      else if k=0 then
        begin
          for r:=0 to RegCount-2 do
            if rows[i].Saved[r]<>0 then
              Fail(aName+': register '+IntToStr(r)+' is still described as saved after the last pop');
        end;
      inc(i);
    end;
  if Failures<>before then
    Dump(rows);
end;

begin
  Sink:=Work(3,5)+Keep(1,2,3);
  if not FindDebugFrame then
    begin
      writeln('FAIL: no .debug_frame section in ',ParamStr(0));
      halt(1);
    end;
  Check('Work',WorkPC);
  Check('Keep',KeepPC);
  if Failures<>0 then
    halt(1);
  writeln('ok');
end.
