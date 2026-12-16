{ An AnsiChar converted to a UnicodeChar (fpc_Char_To_UChar)
  using Ansi2UnicodeBufProc.
  Actually, the test works only by chance because fpc_Char_To_UChar caches the result;
  changing DefaultSystemCodePage makes it reset the cache. }
program tcharuchar1;

{$mode objfpc}{$h+}

uses
{$ifdef unix}
  cwstring,
{$endif}
  SysUtils;

const
  cBuiltinCodePages: array[0..41] of TSystemCodePage = (
    437, 737, 775, 850, 852, 855, 857, 858, 860, 861, 862, 863, 865, 866, 869, 874,
    932, 936, 949, 950, 1250, 1251, 1252, 1253, 1254, 1255, 1256, 1257, 1258,
    20127, 20866, 21866, 28591, 28592, 28593, 28594, 28595, 28596, 28597, 28598,
    28599, CP_UTF8);
  cOtherBuiltinCodePages: array[100..101] of TSystemCodePage = (28603, 28605);
  cMarker = UnicodeChar($2603);
  cArabicPercent = UnicodeChar($066A);

var
  gOldMM: TMemoryManager;
  gAllocs, gMoves: longint;
  gMoveSource: AnsiChar;
  gMoveCodePage: TSystemCodePage;
  gMoveLen: SizeInt;
  skip_CodePage : array[0..41] of boolean;
  skip_OtherCodePage : array[100..101] of boolean;

function CountGetMem(size: ptruint): pointer;
begin
  inc(gAllocs);
  CountGetMem:=gOldMM.GetMem(size);
end;

function CountAllocMem(size: ptruint): pointer;
begin
  inc(gAllocs);
  CountAllocMem:=gOldMM.AllocMem(size);
end;

function CountReAllocMem(var p: pointer; size: ptruint): pointer;
begin
  inc(gAllocs);
  CountReAllocMem:=gOldMM.ReAllocMem(p,size);
end;

procedure StartCounting;
var
  mm: TMemoryManager;
begin
  GetMemoryManager(gOldMM);
  mm:=gOldMM;
  mm.GetMem:=@CountGetMem;
  mm.AllocMem:=@CountAllocMem;
  mm.ReAllocMem:=@CountReAllocMem;
  gAllocs:=0;
  SetMemoryManager(mm);
end;

{ the number of memory manager allocations one conversion of c makes }
function ConversionAllocs(c: AnsiChar; out u: UnicodeChar): longint;
begin
  StartCounting;
  try
    u:=UnicodeChar(c);
  finally
    SetMemoryManager(gOldMM);
  end;
  ConversionAllocs:=gAllocs;
end;

{ the control: a string made while counting is counted }
function StringAllocs: longint;
var
  s: UnicodeString;
begin
  StartCounting;
  try
    SetLength(s,10);
  finally
    SetMemoryManager(gOldMM);
  end;
  StringAllocs:=gAllocs;
end;

procedure RecordMove(source: PAnsiChar; cp: TSystemCodePage; len: SizeInt);
begin
  inc(gMoves);
  gMoveSource:=source^;
  gMoveCodePage:=cp;
  gMoveLen:=len;
end;

{ every byte to cMarker }
function MarkerMove(Source: PAnsiChar; SourceLen: SizeInt; CodePage: TSystemCodePage; Flags: Cardinal;
  Dest: PUnicodeChar; DestLen: SizeInt): SizeInt;
var
  i: SizeInt;
begin
  RecordMove(source,CodePage,SourceLen);
  result:=SourceLen;
  if result<DestLen then result:=DestLen;
  for i:=0 to result-1 do
    dest[i]:=cMarker;
end;

{ every byte widened, except $25 to the Arabic percent sign, as in code page 864 }
function Cp864Move(Source: PAnsiChar; SourceLen: SizeInt; CodePage: TSystemCodePage; Flags: Cardinal;
  Dest: PUnicodeChar; DestLen: SizeInt): SizeInt;
var
  i: SizeInt;
begin
  RecordMove(source,CodePage,SourceLen);
  result:=SourceLen;
  if result<DestLen then result:=DestLen;
  for i:=0 to result-1 do
    if source[i]='%' then
      dest[i]:=cArabicPercent
    else
      dest[i]:=UnicodeChar(ord(source[i]));
end;

const
  last_error : longint = 0;
  fail_count : longint = 0;

procedure Fail(const aMsg: string; aCode: longint);
begin
  writeln(aMsg);
  inc(fail_count);
  last_error:=aCode;
end;

procedure CheckMoved(c: AnsiChar; aWanted: UnicodeChar; aCode: longint);
var
  u: UnicodeChar;
begin
  gMoves:=0;
  u:=UnicodeChar(c);
  if (u<>aWanted) or (gMoves<>1) or (gMoveSource<>c) or (gMoveCodePage<>DefaultSystemCodePage) or (gMoveLen<>1) then
    Fail('code page '+IntToStr(DefaultSystemCodePage)+' byte $'+hexstr(ord(c),2)+': U+'+hexstr(ord(u),4)+', '+
      IntToStr(gMoves)+' calls, with byte $'+hexstr(ord(gMoveSource),2)+', code page '+IntToStr(gMoveCodePage)+
      ', length '+IntToStr(gMoveLen)+'; wanted U+'+hexstr(ord(aWanted),4)+', 1 call with that byte, code page '+
      IntToStr(DefaultSystemCodePage)+', length 1',aCode);
end;

{ under the manager the program started with, bytes 0..127 convert as the manager converts them }
procedure CheckAgainstManager(aCodePage: TSystemCodePage; aCode, index: longint);
var
  b: longint;
  c: AnsiChar;
  u: UnicodeChar;
  w: UnicodeString;
begin
  DefaultSystemCodePage:=aCodePage;
  for b:=0 to 127 do
    begin
      c:=AnsiChar(b);
      w:='';
      widestringmanager.Ansi2UnicodeMoveProc(@c,aCodePage,w,1);
      if length(w)<>1 then
        begin
          writeln('code page ',aCodePage,' is not available to the widestring manager, skipped: c="',c,'", w="',w,'"');
	  if (index>=low(skip_CodePage)) and (index<=high(skip_CodePage)) then
            skip_CodePage[index]:=true
          else if (index>=low(skip_OtherCodePage)) and (index<=high(skip_OtherCodePage)) then
            skip_OtherCodePage[index]:=true;
          exit;
        end;
      u:=c;
      if u<>w[1] then
        Fail('code page '+IntToStr(aCodePage)+' byte $'+hexstr(b,2)+': U+'+hexstr(ord(u),4)+
          ', the manager converts it to U+'+hexstr(ord(w[1]),4),aCode);
    end;
end;

var
  i, b, n: longint;
  saved: TSystemCodePage;
  manager, marked: TUnicodeStringManager;
  c: AnsiChar;
  u: UnicodeChar;
begin
  saved:=DefaultSystemCodePage;
  n:=StringAllocs;
  if n<1 then
    Fail('the counter saw '+IntToStr(n)+' allocations for a new string',1);

  for i:=low(cBuiltinCodePages) to high(cBuiltinCodePages) do
    CheckAgainstManager(cBuiltinCodePages[i],3,i);
  for i:=low(cOtherBuiltinCodePages) to high(cOtherBuiltinCodePages) do
    CheckAgainstManager(cOtherBuiltinCodePages[i],3,i);
  CheckAgainstManager(864,3,-1);
  c:='%';
  u:=c;
  writeln('code page 864 under the widestring manager: byte $25 converts to U+',hexstr(ord(u),4));

  for i:=low(cBuiltinCodePages) to high(cBuiltinCodePages) do
    begin
      if Skip_CodePage[i] then
        continue;
      DefaultSystemCodePage:=cBuiltinCodePages[i];
      for b:=0 to 127 do
        begin
          c:=AnsiChar(b);
          n:=ConversionAllocs(c,u);
          if (u<>UnicodeChar(b)) or (n<>0) then
            Fail('code page '+IntToStr(cBuiltinCodePages[i])+' byte $'+hexstr(b,2)+': U+'+hexstr(ord(u),4)+
              ', '+IntToStr(n)+' allocations; wanted U+'+hexstr(b,4)+', 0 allocations',4);
        end;
    end;

  GetUnicodeStringManager(manager);
  marked:=manager;
  try
    marked.Ansi2UnicodeBufProc:=@MarkerMove;
    SetUnicodeStringManager(marked);
    DefaultSystemCodePage:=1251;
    CheckMoved('A',cMarker,5);
    CheckMoved(#$80,cMarker,5);
    CheckMoved(#$C0,cMarker,5);
    CheckMoved(#$FF,cMarker,5);

    marked.Ansi2UnicodeBufProc:=@Cp864Move;
    SetUnicodeStringManager(marked);
    DefaultSystemCodePage:=864;
    CheckMoved('%',cArabicPercent,7);
    CheckMoved('A',UnicodeChar('A'),7);
    CheckMoved(#$7F,UnicodeChar($7F),7);
  finally
    SetUnicodeStringManager(manager);
  end;

  DefaultSystemCodePage:=saved;
  if fail_count=0 then
    writeln('ok')
  else
    begin
      writeln('test generated ',fail_count,' errors');
      if last_error<>0 then
        halt(last_error)
      else
        halt(fail_count);
    end;
end.
