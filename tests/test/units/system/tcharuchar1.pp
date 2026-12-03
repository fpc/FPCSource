{ An AnsiChar converted to a UnicodeChar (fpc_Char_To_UChar): under a code page
  of the ASCII compatible list, bytes 0..127 are widened without an allocation
  or a call of the widestring manager; otherwise, and above 127, the manager's
  move procedure converts the byte with the system code page and a length of 1.
  AddAsciiCompatibleCodePage and RemoveAsciiCompatibleCodePage change the list. }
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
  cOtherBuiltinCodePages: array[0..1] of TSystemCodePage = (28603, 28605);
  cUnlistedCodePages: array[0..4] of TSystemCodePage = (864, 20105, 37, 65000, 50220);
  cMarker = UnicodeChar($2603);
  cArabicPercent = UnicodeChar($066A);
  cOverrideBase = 40000;

var
  gOldMM: TMemoryManager;
  gAllocs, gMoves: longint;
  gMoveSource: AnsiChar;
  gMoveCodePage: TSystemCodePage;
  gMoveLen: SizeInt;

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
procedure MarkerMove(source: PAnsiChar; cp: TSystemCodePage; var dest: UnicodeString; len: SizeInt);
var
  i: SizeInt;
begin
  RecordMove(source,cp,len);
  SetLength(dest,len);
  for i:=1 to len do
    dest[i]:=cMarker;
end;

{ every byte widened, except $25 to the Arabic percent sign, as in code page 864 }
procedure Cp864Move(source: PAnsiChar; cp: TSystemCodePage; var dest: UnicodeString; len: SizeInt);
var
  i: SizeInt;
begin
  RecordMove(source,cp,len);
  SetLength(dest,len);
  for i:=1 to len do
    if source[i-1]='%' then
      dest[i]:=cArabicPercent
    else
      dest[i]:=UnicodeChar(ord(source[i-1]));
end;

procedure Fail(const aMsg: string; aCode: longint);
begin
  writeln(aMsg);
  halt(aCode);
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

procedure CheckWidened(c: AnsiChar; aCode: longint);
var
  u: UnicodeChar;
begin
  gMoves:=0;
  u:=UnicodeChar(c);
  if (u<>UnicodeChar(ord(c))) or (gMoves<>0) then
    Fail('code page '+IntToStr(DefaultSystemCodePage)+' byte $'+hexstr(ord(c),2)+': U+'+hexstr(ord(u),4)+', '+
      IntToStr(gMoves)+' calls of the move procedure; wanted U+'+hexstr(ord(c),4)+', 0 calls',aCode);
end;

{ under the manager the program started with, bytes 0..127 convert as the manager converts them }
procedure CheckAgainstManager(aCodePage: TSystemCodePage; aCode: longint);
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
          writeln('code page ',aCodePage,' is not available to the widestring manager, skipped');
          exit;
        end;
      u:=c;
      if u<>w[1] then
        Fail('code page '+IntToStr(aCodePage)+' byte $'+hexstr(b,2)+': U+'+hexstr(ord(u),4)+
          ', the manager converts it to U+'+hexstr(ord(w[1]),4),aCode);
    end;
end;

procedure CheckListed(aCodePage: TSystemCodePage; aListed: boolean; aCode: longint);
begin
  if IsAsciiCompatibleCodePage(aCodePage)<>aListed then
    Fail('IsAsciiCompatibleCodePage('+IntToStr(aCodePage)+') is '+BoolToStr(not aListed,true)+
      ', wanted '+BoolToStr(aListed,true),aCode);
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
    CheckListed(cBuiltinCodePages[i],true,2);
  for i:=low(cOtherBuiltinCodePages) to high(cOtherBuiltinCodePages) do
    CheckListed(cOtherBuiltinCodePages[i],true,2);
  for i:=low(cUnlistedCodePages) to high(cUnlistedCodePages) do
    CheckListed(cUnlistedCodePages[i],false,2);

  for i:=low(cBuiltinCodePages) to high(cBuiltinCodePages) do
    CheckAgainstManager(cBuiltinCodePages[i],3);
  for i:=low(cOtherBuiltinCodePages) to high(cOtherBuiltinCodePages) do
    CheckAgainstManager(cOtherBuiltinCodePages[i],3);
  CheckAgainstManager(864,3);
  c:='%';
  u:=c;
  writeln('code page 864 under the widestring manager: byte $25 converts to U+',hexstr(ord(u),4));

  for i:=low(cBuiltinCodePages) to high(cBuiltinCodePages) do
    begin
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
    marked.Ansi2UnicodeMoveProc:=@MarkerMove;
    SetUnicodeStringManager(marked);
    DefaultSystemCodePage:=1251;
    for b:=0 to 127 do
      CheckWidened(AnsiChar(b),5);
    CheckMoved(#$80,cMarker,5);
    CheckMoved(#$C0,cMarker,5);
    CheckMoved(#$FF,cMarker,5);

    if not RemoveAsciiCompatibleCodePage(1251) then
      Fail('RemoveAsciiCompatibleCodePage(1251) returned False',6);
    CheckListed(1251,false,6);
    CheckMoved('A',cMarker,6);
    CheckMoved(#0,cMarker,6);
    CheckListed(1252,true,6);
    if not AddAsciiCompatibleCodePage(1251) then
      Fail('AddAsciiCompatibleCodePage(1251) returned False',6);
    CheckListed(1251,true,6);
    CheckWidened('A',6);

    marked.Ansi2UnicodeMoveProc:=@Cp864Move;
    SetUnicodeStringManager(marked);
    DefaultSystemCodePage:=864;
    CheckMoved('%',cArabicPercent,7);
    CheckMoved('A',UnicodeChar('A'),7);
    CheckMoved(#$7F,UnicodeChar($7F),7);
    if not AddAsciiCompatibleCodePage(864) then
      Fail('AddAsciiCompatibleCodePage(864) returned False',8);
    CheckListed(864,true,8);
    CheckWidened('%',8);
    if not RemoveAsciiCompatibleCodePage(864) then
      Fail('RemoveAsciiCompatibleCodePage(864) returned False',8);
    CheckListed(864,false,8);
    CheckMoved('%',cArabicPercent,8);
  finally
    SetUnicodeStringManager(manager);
  end;

  i:=0;
  while AddAsciiCompatibleCodePage(cOverrideBase+i) do
    begin
      inc(i);
      if i>1000 then
        Fail('AddAsciiCompatibleCodePage accepted more than 1000 code pages',9);
    end;
  if i<16 then
    Fail('AddAsciiCompatibleCodePage accepted '+IntToStr(i)+' code pages, wanted at least 16',9);
  CheckListed(cOverrideBase,true,9);
  CheckListed(cOverrideBase+i-1,true,9);
  CheckListed(cOverrideBase+i,false,9);
  if not AddAsciiCompatibleCodePage(cOverrideBase) then
    Fail('AddAsciiCompatibleCodePage of a code page already added returned False with a full table',9);
  if not AddAsciiCompatibleCodePage(1252) then
    Fail('AddAsciiCompatibleCodePage of a built-in code page returned False with a full table',9);
  if RemoveAsciiCompatibleCodePage(1252) then
    Fail('RemoveAsciiCompatibleCodePage(1252) returned True with a full table',9);
  CheckListed(1252,true,9);
  for b:=0 to i-1 do
    if not RemoveAsciiCompatibleCodePage(cOverrideBase+b) then
      Fail('RemoveAsciiCompatibleCodePage('+IntToStr(cOverrideBase+b)+') returned False',10);
  CheckListed(cOverrideBase,false,10);
  if not RemoveAsciiCompatibleCodePage(1252) then
    Fail('RemoveAsciiCompatibleCodePage(1252) returned False with an empty table',10);
  CheckListed(1252,false,10);
  if not AddAsciiCompatibleCodePage(1252) then
    Fail('AddAsciiCompatibleCodePage(1252) returned False',10);
  CheckListed(1252,true,10);

  DefaultSystemCodePage:=saved;
  writeln('ok');
end.
