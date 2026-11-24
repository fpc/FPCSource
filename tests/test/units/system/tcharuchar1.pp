{ An ASCII AnsiChar converted to a UnicodeChar (fpc_Char_To_UChar) is that
  character, under several system code pages, without an allocation through
  the memory manager and without calling the widestring manager; a character
  above 127 is converted by the manager's move procedure, with the character,
  the system code page and a length of 1. }
program tcharuchar1;

{$mode objfpc}{$h+}

uses
{$ifdef unix}
  cwstring,
{$endif}
  SysUtils;

const
  cCodePages: array[0..3] of TSystemCodePage = (1252, 1251, 932, CP_UTF8);
  cMarker = UnicodeChar($2603);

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

procedure MarkerMove(source: PAnsiChar; cp: TSystemCodePage; var dest: UnicodeString; len: SizeInt);
begin
  inc(gMoves);
  gMoveSource:=source^;
  gMoveCodePage:=cp;
  gMoveLen:=len;
  dest:=cMarker;
end;

procedure CheckMoved(c: AnsiChar; aCode: longint);
var
  u: UnicodeChar;
begin
  gMoves:=0;
  u:=UnicodeChar(c);
  if (u<>cMarker) or (gMoves<>1) or (gMoveSource<>c) or (gMoveCodePage<>DefaultSystemCodePage) or (gMoveLen<>1) then
    begin
      writeln('byte $',hexstr(ord(c),2),' with a move procedure installed: U+',hexstr(ord(u),4),', ',gMoves,
        ' calls, with byte $',hexstr(ord(gMoveSource),2),', code page ',gMoveCodePage,', length ',gMoveLen,
        '; wanted U+2603, 1 call with that byte, code page ',DefaultSystemCodePage,', length 1');
      halt(aCode);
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
    begin
      writeln('the counter saw ',n,' allocations for a new string');
      halt(6);
    end;
  for i:=low(cCodePages) to high(cCodePages) do
    begin
      DefaultSystemCodePage:=cCodePages[i];
      for b:=0 to 127 do
        begin
          c:=AnsiChar(b);
          n:=ConversionAllocs(c,u);
          if u<>UnicodeChar(b) then
            begin
              writeln('code page ',cCodePages[i],' byte $',hexstr(b,2),': U+',hexstr(ord(u),4));
              halt(1);
            end;
          if n<>0 then
            begin
              writeln('code page ',cCodePages[i],' byte $',hexstr(b,2),': ',n,' allocations, wanted 0');
              halt(2);
            end;
        end;
    end;

  { with a move procedure a program installs: not called up to 127, called above }
  DefaultSystemCodePage:=1251;
  GetUnicodeStringManager(manager);
  marked:=manager;
  marked.Ansi2UnicodeMoveProc:=@MarkerMove;
  SetUnicodeStringManager(marked);
  try
    gMoves:=0;
    for b:=0 to 127 do
      begin
        c:=AnsiChar(b);
        u:=c;
        if (u<>UnicodeChar(b)) or (gMoves<>0) then
          begin
            writeln('byte $',hexstr(b,2),' with a move procedure installed: U+',hexstr(ord(u),4),', ',gMoves,
              ' calls; wanted U+',hexstr(b,4),', 0 calls');
            halt(4);
          end;
      end;
    CheckMoved(#$80,5);
    CheckMoved(#$C0,5);
    CheckMoved(#$FF,5);
  finally
    SetUnicodeStringManager(manager);
  end;
  DefaultSystemCodePage:=saved;
  writeln('ok');
end.
