unit utcLZW;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, punit, lzwstream;

Procedure RegisterTests;

implementation

{ TTestLZW }

{$i filec.inc}
{$i filed.inc}


function TestFileC : TTestString;

Var
  Z : TLZWDecompressionStream;
  C,D : TBytesStream;
  B : TBytes;
  I,R : Integer;

begin
  result:='';
  D:=Nil;
  Z:=Nil;
  C:=TBytesStream.Create([]);
  try
    C.WriteBuffer(filec,sizeof(filec));
    C.Position:=0;
    D:=TBytesStream.Create;
    D.WriteBuffer(filed,sizeof(filed));
    D.Position:=0;
    Z:=TLZWDecompressionStream.Create(C,[zoTIFFCodes]);
    Z.SourceOwner:=False;
    SetLength(B,D.Size);
    R:=Z.Read(B[0],D.Size);
    AssertEquals('Correct length read',D.Size,R);
    For I:=0 to Length(B)-1 do
      AssertEquals('Byte '+IntToStr(I),PByte(D.Memory)[i],B[i]);
  finally
    C.Free;
    D.Free;
    Z.Free;
  end;

end;

// Bytes that follow the end code are not decoded.
function TestEndCode : TTestString;

const
  cClearCode = 256;
  cEndCode = 257;

  // aCount times the character A, the end code, and other bytes.
  procedure Check(aCount : Integer; aBigEndian : Boolean; aBehind : Byte);

  var
    Z : TLZWDecompressionStream;
    C : TMemoryStream;
    B : TBytes;
    Bits : Cardinal;
    BitCount,I : Integer;

    procedure PutCode(aCode : Cardinal);

    begin
      if aBigEndian then
        Bits:=(Bits shl 9) or aCode
      else
        Bits:=Bits or (aCode shl BitCount);
      Inc(BitCount,9);
      While BitCount>=8 do
        begin
        Dec(BitCount,8);
        if aBigEndian then
          C.WriteByte((Bits shr BitCount) and $FF)
        else
          begin
          C.WriteByte(Bits and $FF);
          Bits:=Bits shr 8;
          end;
        end;
      if aBigEndian then
        Bits:=Bits and $FF;
    end;

  Var
    Name : String;

  begin
    Name:=Format('%d bytes, big endian %s, %d behind',[aCount,BoolToStr(aBigEndian,True),aBehind]);
    Bits:=0;
    BitCount:=0;
    Z:=Nil;
    C:=TMemoryStream.Create;
    try
      For I:=1 to aCount do
        begin
        // Codes stay 9 bits long.
        PutCode(cClearCode);
        PutCode(Ord('A'));
        end;
      if aCount=0 then
        PutCode(cClearCode);
      PutCode(cEndCode);
      if BitCount>0 then
        if aBigEndian then
          C.WriteByte((Bits shl (8-BitCount)) and $FF)
        else
          C.WriteByte(Bits and $FF);
      For I:=1 to 10 do
        C.WriteByte(aBehind);
      C.Position:=0;
      Z:=TLZWDecompressionStream.Create(C,[zoTIFFCodes]);
      B:=Nil;
      SetLength(B,aCount+100);
      AssertEquals(Name+', first read',aCount,Z.Read(B[0],Length(B)));
      For I:=0 to aCount-1 do
        AssertEquals(Name+', byte '+IntToStr(I),Ord('A'),B[I]);
      AssertEquals(Name+', second read',0,Z.Read(B[0],Length(B)));
    finally
      Z.Free;
      C.Free;
    end;
  end;

begin
  Result:='';
  Check(1000,True,$48);
  Check(1000,True,0);
  Check(1000,False,$48);
  Check(0,True,$48);
  // The decoder stops filling its buffer just before the end code.
  Check(LZWDefaultBufSize-8,True,$48);
end;

// The stream can seek forward only.
function TestSeek : TTestString;

const
  // The clear code, A, B, C, and the end code, in 9 bits each.
  cData : Array[0..5] of Byte = ($80,$10,$48,$44,$38,$08);

var
  Z : TLZWDecompressionStream;
  C : TMemoryStream;

  procedure CheckRefused(aName : String; aOffset : Int64; aOrigin : TSeekOrigin; aPosition : Int64);

  var
    Raised : Boolean;

  begin
    Raised:=False;
    try
      Z.Seek(aOffset,aOrigin);
    except
      on EStreamError do
        Raised:=True;
    end;
    AssertTrue(aName+' raises EStreamError',Raised);
    AssertEquals(aName+', position',aPosition,Z.Position);
  end;

begin
  Result:='';
  Z:=Nil;
  C:=TMemoryStream.Create;
  try
    C.WriteBuffer(cData,SizeOf(cData));
    C.Position:=0;
    Z:=TLZWDecompressionStream.Create(C,[zoTIFFCodes]);
    Z.Position:=0;
    AssertEquals('First byte',Ord('A'),Z.ReadByte);
    Z.Position:=2;
    AssertEquals('Position after a seek forward',2,Z.Position);
    AssertEquals('Seek to the current position',2,Z.Seek(0,soCurrent));
    CheckRefused('Back to the start',0,soBeginning,2);
    CheckRefused('One byte back',-1,soCurrent,2);
    CheckRefused('The end',0,soEnd,2);
    AssertEquals('Byte after a seek forward',Ord('C'),Z.ReadByte);
    AssertEquals('Seek to the last position',3,Z.Seek(3,soBeginning));
    CheckRefused('Behind the last position',1,soCurrent,3);
  finally
    Z.Free;
    C.Free;
  end;
end;

procedure RegisterTests;

begin
  AddSuite('TTestLZW');
  AddTest('TestFileC', @TestFileC, 'TTestLZW');
  AddTest('TestEndCode', @TestEndCode, 'TTestLZW');
  AddTest('TestSeek', @TestSeek, 'TTestLZW');
end;

end.

