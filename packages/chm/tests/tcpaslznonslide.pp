{ %norun }
{ Tests for the LZ compressor of unit paslznonslide }
unit TCPasLZNonSlide;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, fpcunit, testregistry, paslznonslide;

type

  { TTestLZNonSlide }

  TTestLZNonSlide = class(TTestCase)
  private
    procedure CheckGuard(aBuf: Pointer; aSize: Integer; const aName: String);
  published
    // Compresses a full block; lz_compress writes only inside lentab and prevtab.
    procedure TestCompressStaysInTables;
  end;

implementation

const
  cWindowSize = 1024;
  cGuardByte = $A5;

var
  Data: array of Byte;
  DataPos: Integer;


// Copy the next aCount bytes of Data to aBuf
function GetChars(aLzi: plz_info; aCount: LongInt; aBuf: pu_char): LongInt; cdecl;

begin
  Result:=Length(Data)-DataPos;
  if Result>aCount then
    Result:=aCount;
  if Result>0 then
    Move(Data[DataPos],aBuf^,Result);
  Inc(DataPos,Result);
end;


// Accept every match
function OutputMatch(aLzi: plz_info; aPos: LongInt; aLen: LongInt): LongInt; cdecl;

begin
  Result:=0;
end;


// Ignore literals
procedure OutputLiteral(aLzi: plz_info; aCh: u_char); cdecl;

begin
end;


// Allocate aSize bytes followed by aSize guard bytes
function AllocGuarded(aSize: Integer): Pointer;

begin
  Result:=GetMem(2*aSize);
  FillChar(Result^,aSize,0);
  FillChar(PByte(Result)[aSize],aSize,cGuardByte);
end;


procedure TTestLZNonSlide.CheckGuard(aBuf: Pointer; aSize: Integer; const aName: String);

var
  lI: Integer;

begin
  for lI:=aSize to 2*aSize-1 do
    if PByte(aBuf)[lI]<>cGuardByte then
      Fail(Format('%s written past its end at offset %d',[aName,lI-aSize]));
end;


procedure TTestLZNonSlide.TestCompressStaysInTables;

var
  lLzi: lz_info;
  lLenSize, lPrevSize, lI: Integer;

begin
  lz_init(@lLzi,cWindowSize,cWindowSize,253,3,0,@GetChars,@OutputMatch,@OutputLiteral,nil);
  try
    SetLength(Data,lLzi.block_buf_size);
    RandSeed:=41941;
    for lI:=0 to High(Data) do
      Data[lI]:=Ord('a')+Random(4);
    DataPos:=0;
    lLenSize:=SizeOf(LongInt)*lLzi.block_buf_size;
    lPrevSize:=SizeOf(pu_char)*lLzi.block_buf_size;
    FreeMem(lLzi.lentab);
    FreeMem(lLzi.prevtab);
    lLzi.lentab:=AllocGuarded(lLenSize);
    lLzi.prevtab:=AllocGuarded(lPrevSize);
    lz_compress(@lLzi,2*lLzi.block_buf_size);
    AssertEquals('Bytes read',Length(Data),DataPos);
    CheckGuard(lLzi.lentab,lLenSize,'lentab');
    CheckGuard(lLzi.prevtab,lPrevSize,'prevtab');
  finally
    lz_release(@lLzi);
    Data:=nil;
  end;
end;


initialization
  RegisterTest(TTestLZNonSlide);
end.
