unit utestchacha20poly1305;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, fptlskdf, fpchacha20poly1305;

type

  { TTestChaCha20Poly1305 }

  TTestChaCha20Poly1305 = class(TTestCase)
  published
    procedure TestChaCha20Block;
    procedure TestChaCha20Encryption;
    procedure TestPoly1305;
    procedure TestPoly1305EdgeCases;
    procedure TestPoly1305Incremental;
    procedure TestPoly1305KeyGeneration;
    procedure TestAEAD;
    procedure TestLongMessage;
    procedure TestTampered;
    procedure TestShortInput;
    procedure TestInPlace;
    procedure TestInvalidArguments;
    procedure TestCounterLimit;
    procedure TestSizeLimit;
  end;

implementation

const
  Sunscreen = 'Ladies and Gentlemen of the class of ''99: If I could offer you only one tip for the future, '
             +'sunscreen would be it.';
  SunscreenCipher = '6e2e359a2568f98041ba0728dd0d6981e97e7aec1d4360c20a27afccfd9fae0bf91b65c5524733ab8f593dabcd62b357'
                   +'1639d624e65152ab8f530c359f0861d807ca0dbf500d6a6156a38e088a22b65e52bc514d16ccf806818ce91ab7793736'
                   +'5af90bbf74a35be6b40b8eedf2785e42874d';
  AEADKey = '808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f';
  AEADNonce = '070000004041424344454647';
  AEADAD = '50515253c0c1c2c3c4c5c6c7';
  AEADSealed = 'd31a8d34648e60db7b86afbc53ef7ec2a4aded51296e08fea9e2b5a736ee62d63dbea45e8ca9671282fafb69da92728b'
              +'1a71de0a9e060b2905d6a5b67ecd3b3692ddbd7f2d778b8c9803aee328091b58fab324e4fad675945585808b4831d7bc'
              +'3ff4def08e4b7a9de576d26586cec64b6116'+'1ae10b594f09e26a7e902ecbd0600691';


// Lower case hex of aBytes
function Hex(const aBytes: TBytes): String;

begin
  Result:=LowerCase(BytesToHexStr(aBytes));
end;


// Bytes of the AnsiString aText
function TextBytes(const aText: AnsiString): TBytes;

begin
  Result:=TEncoding.ASCII.GetBytes(String(aText));
end;


// 32 bytes 0, 1, ..., 31
function CountingKey: TChaCha20Key;

var
  I: Integer;

begin
  for I:=0 to ChaCha20KeySize-1 do
    Result[I]:=I;
end;


// Nonce from 24 hex digits
function NonceFromHex(const aHex: String): TChaCha20Nonce;

begin
  BytesToVar(HexStrToBytes(aHex),Result,SizeOf(Result));
end;


// Poly1305 tag of the hex message aMsgHex with the hex key aKeyHex
function PolyTag(const aKeyHex, aMsgHex: String): String;

var
  lKey: TPoly1305Key;
  lMsg: TBytes;
  lTag: TPoly1305Tag;

begin
  BytesToVar(HexStrToBytes(aKeyHex),lKey,SizeOf(lKey));
  lMsg:=HexStrToBytes(aMsgHex);
  TPoly1305.Mac(lKey,PByte(lMsg),Length(lMsg),lTag);
  Result:=Hex(BytesFromVar(@lTag,SizeOf(lTag)));
end;


procedure TTestChaCha20Poly1305.TestChaCha20Block;

var
  lBlock: TChaCha20Block;

begin
  TChaCha20.Block(CountingKey,1,NonceFromHex('000000090000004a00000000'),lBlock);
  AssertEquals('RFC 8439 section 2.3.2',
    '10f1e7e4d13b5915500fdd1fa32071c4c7d1f4c733c068030422aa9ac3d46c4ed2826446079faa0914c2d705d98b02a2'
    +'b5129cd1de164eb9cbd083e8a2503c4e',Hex(BytesFromVar(@lBlock,SizeOf(lBlock))));
end;


procedure TTestChaCha20Poly1305.TestChaCha20Encryption;

var
  lData: TBytes;

begin
  lData:=TextBytes(Sunscreen);
  TChaCha20.Crypt(CountingKey,1,NonceFromHex('000000000000004a00000000'),PByte(lData),PByte(lData),Length(lData));
  AssertEquals('RFC 8439 section 2.4.2',SunscreenCipher,Hex(lData));
end;


procedure TTestChaCha20Poly1305.TestPoly1305;

begin
  AssertEquals('RFC 8439 section 2.5.2','a8061dc1305136c6c22b8baf0c0127a9',
    PolyTag('85d6be7857556d337f4452fe42d506a80103808afb0db2fd4abff6af4149f51b',
            Hex(TextBytes('Cryptographic Forum Research Group'))));
end;


procedure TTestChaCha20Poly1305.TestPoly1305EdgeCases;

const
  Zero31 = '00000000000000000000000000000000000000000000000000000000000000';
  Ones16 = 'ffffffffffffffffffffffffffffffff';

begin
  AssertEquals('All-ones key and message','900fe32bc15fa8d7bca8efe4c7e37eb1',PolyTag(Ones16+Ones16,Ones16+Ones16+Ones16+Ones16));
  AssertEquals('h reaches p (RFC 8439 A.3 #5)','03000000000000000000000000000000',PolyTag('02'+Zero31,Ones16));
  AssertEquals('h+s wraps at 2^128 (RFC 8439 A.3 #6)','03000000000000000000000000000000',
    PolyTag('02000000000000000000000000000000'+Ones16,'02000000000000000000000000000000'));
  AssertEquals('RFC 8439 A.3 #7','05000000000000000000000000000000',
    PolyTag('01'+Zero31,Ones16+'f0ffffffffffffffffffffffffffffff'+'11000000000000000000000000000000'));
  AssertEquals('RFC 8439 A.3 #8','00000000000000000000000000000000',
    PolyTag('01'+Zero31,Ones16+'fbfefefefefefefefefefefefefefefe'+'01010101010101010101010101010101'));
  AssertEquals('h just below p (RFC 8439 A.3 #9)','faffffffffffffffffffffffffffffff',PolyTag('02'+Zero31,'fd'+Copy(Ones16,3,30)));
  AssertEquals('Partial block','ffffffffffffffffffffffffffffff01',PolyTag('01'+Zero31,Copy(Ones16,1,30)));
  AssertEquals('Empty message gives s',Ones16,PolyTag(Ones16+Ones16,''));
end;


procedure TTestChaCha20Poly1305.TestPoly1305Incremental;

var
  I, lPos, lStep: Integer;
  lKey: TPoly1305Key;
  lMsg: TBytes;
  lPoly: TPoly1305;
  lWhole, lPieces: TPoly1305Tag;

begin
  for I:=0 to Poly1305KeySize-1 do
    lKey[I]:=Byte(I*13+1);
  lMsg:=[];
  SetLength(lMsg,200);
  for I:=0 to Length(lMsg)-1 do
    lMsg[I]:=Byte(I*7);
  TPoly1305.Mac(lKey,PByte(lMsg),Length(lMsg),lWhole);
  for lStep:=1 to 33 do
    begin
    lPoly.Init(lKey);
    lPos:=0;
    while lPos<Length(lMsg) do
      begin
      I:=lStep;
      if lPos+I>Length(lMsg) then
        I:=Length(lMsg)-lPos;
      lPoly.Update(@lMsg[lPos],I);
      Inc(lPos,I);
      end;
    lPoly.Final(lPieces);
    AssertTrue('Same tag with pieces of '+IntToStr(lStep)+' bytes',CompareMem(@lWhole,@lPieces,SizeOf(lWhole)));
    end;
end;


procedure TTestChaCha20Poly1305.TestPoly1305KeyGeneration;

var
  lKey: TChaCha20Key;
  lBlock: TChaCha20Block;

begin
  BytesToVar(HexStrToBytes(AEADKey),lKey,SizeOf(lKey));
  TChaCha20.Block(lKey,0,NonceFromHex('000000000001020304050607'),lBlock);
  AssertEquals('RFC 8439 section 2.6.2','8ad5a08b905f81cc815040274ab29471a833b637e3fd0da508dbb8e2fdd1a646',
    Hex(BytesFromVar(@lBlock,Poly1305KeySize)));
end;


procedure TTestChaCha20Poly1305.TestAEAD;

var
  lAEAD: TChaCha20Poly1305;
  lSealed, lPlain: TBytes;

begin
  lAEAD.Init(HexStrToBytes(AEADKey));
  lSealed:=lAEAD.Seal(HexStrToBytes(AEADNonce),HexStrToBytes(AEADAD),TextBytes(Sunscreen));
  AssertEquals('RFC 8439 section 2.8.2',AEADSealed,Hex(lSealed));
  AssertTrue('Opens',lAEAD.Open(HexStrToBytes(AEADNonce),HexStrToBytes(AEADAD),lSealed,lPlain));
  AssertEquals('Plaintext after open',Hex(TextBytes(Sunscreen)),Hex(lPlain));
  lAEAD.Clear;
end;


procedure TTestChaCha20Poly1305.TestLongMessage;

var
  I: Integer;
  lAEAD: TChaCha20Poly1305;
  lKey, lNonce, lPlain, lSealed, lOpened: TBytes;

begin
  lKey:=[];
  SetLength(lKey,32);
  for I:=0 to 31 do
    lKey[I]:=I;
  lNonce:=[];
  SetLength(lNonce,12);
  for I:=0 to 11 do
    lNonce[I]:=I;
  lPlain:=[];
  SetLength(lPlain,1000);
  for I:=0 to Length(lPlain)-1 do
    lPlain[I]:=Byte(I*7);
  lAEAD.Init(lKey);
  lSealed:=lAEAD.Seal(lNonce,TextBytes('header'),lPlain);
  AssertEquals('SHA-256 of 1000 sealed bytes, computed with OpenSSL',
    'c62844459396f116f5512b1a25fe3445446b4347b5474e7fcd2bd0f696ada114',Hex(TTLS.Hash(thaSHA256,lSealed)));
  AssertTrue('Long message opens',lAEAD.Open(lNonce,TextBytes('header'),lSealed,lOpened));
  AssertTrue('Long message round trip',(Length(lOpened)=1000) and CompareMem(@lOpened[0],@lPlain[0],1000));
end;


procedure TTestChaCha20Poly1305.TestTampered;

var
  lAEAD: TChaCha20Poly1305;
  lSealed, lPlain: TBytes;

begin
  lAEAD.Init(HexStrToBytes(AEADKey));
  lSealed:=HexStrToBytes(AEADSealed);
  lSealed[High(lSealed)]:=lSealed[High(lSealed)] xor 1;
  AssertFalse('Changed tag is rejected',lAEAD.Open(HexStrToBytes(AEADNonce),HexStrToBytes(AEADAD),lSealed,lPlain));
  AssertEquals('No plaintext after rejection',0,Length(lPlain));
  lSealed:=HexStrToBytes(AEADSealed);
  lSealed[0]:=lSealed[0] xor $80;
  AssertFalse('Changed ciphertext is rejected',lAEAD.Open(HexStrToBytes(AEADNonce),HexStrToBytes(AEADAD),lSealed,lPlain));
  AssertFalse('Changed additional data is rejected',lAEAD.Open(HexStrToBytes(AEADNonce),
    HexStrToBytes('50515253c0c1c2c3c4c5c6c8'),HexStrToBytes(AEADSealed),lPlain));
  AssertFalse('Other nonce is rejected',lAEAD.Open(HexStrToBytes('070000004041424344454648'),
    HexStrToBytes(AEADAD),HexStrToBytes(AEADSealed),lPlain));
end;


procedure TTestChaCha20Poly1305.TestShortInput;

var
  lAEAD: TChaCha20Poly1305;
  lPlain: TBytes;

begin
  lAEAD.Init(HexStrToBytes(AEADKey));
  AssertFalse('Input shorter than the tag is rejected',lAEAD.Open(HexStrToBytes(AEADNonce),nil,
    HexStrToBytes('1ae10b594f09e26a7e902ecbd06006'),lPlain));
  AssertFalse('Empty input is rejected',lAEAD.Open(HexStrToBytes(AEADNonce),nil,nil,lPlain));
end;


procedure TTestChaCha20Poly1305.TestInPlace;

var
  lAEAD: TChaCha20Poly1305;
  lNonce, lAD, lBuffer: TBytes;
  lLen: Integer;

begin
  lAEAD.Init(HexStrToBytes(AEADKey));
  lNonce:=HexStrToBytes(AEADNonce);
  lAD:=HexStrToBytes(AEADAD);
  lBuffer:=TextBytes(Sunscreen);
  lLen:=Length(lBuffer);
  SetLength(lBuffer,lLen+Poly1305TagSize);
  lAEAD.Seal(PByte(lNonce),Length(lNonce),PByte(lAD),Length(lAD),PByte(lBuffer),lLen,PByte(lBuffer));
  AssertEquals('Sealed in place',AEADSealed,Hex(lBuffer));
  AssertTrue('Opens in place',lAEAD.Open(PByte(lNonce),Length(lNonce),PByte(lAD),Length(lAD),PByte(lBuffer),
    Length(lBuffer),PByte(lBuffer)));
  AssertEquals('Opened in place',Hex(TextBytes(Sunscreen)),Hex(Copy(lBuffer,0,lLen)));
  lBuffer:=HexStrToBytes(AEADSealed);
  lBuffer[5]:=lBuffer[5] xor 1;
  AssertFalse('Changed ciphertext is rejected in place',lAEAD.Open(PByte(lNonce),Length(lNonce),PByte(lAD),
    Length(lAD),PByte(lBuffer),Length(lBuffer),PByte(lBuffer)));
  AssertEquals('Output is zeroed after rejection',StringOfChar('0',2*lLen),Hex(Copy(lBuffer,0,lLen)));
end;


procedure TTestChaCha20Poly1305.TestInvalidArguments;

var
  lAEAD: TChaCha20Poly1305;

  // True when sealing with nonce aNonce raises EChaCha20Poly1305
  function SealRaises(const aNonce: TBytes): Boolean;
  begin
    Result:=False;
    try
      lAEAD.Seal(aNonce,nil,TextBytes('x'));
    except
      on EChaCha20Poly1305 do
        Result:=True;
    end;
  end;

var
  lKey: TBytes;

begin
  lKey:=[];
  SetLength(lKey,31);
  try
    lAEAD.Init(lKey);
    Fail('31-byte key raises EChaCha20Poly1305');
  except
    on EChaCha20Poly1305 do ;
  end;
  AssertTrue('Sealing without a key raises EChaCha20Poly1305',SealRaises(HexStrToBytes(AEADNonce)));
  lAEAD.Init(HexStrToBytes(AEADKey));
  AssertTrue('8-byte nonce raises EChaCha20Poly1305',SealRaises(HexStrToBytes('0700000040414243')));
  AssertTrue('Empty nonce raises EChaCha20Poly1305',SealRaises(nil));
  AssertFalse('12-byte nonce accepted',SealRaises(HexStrToBytes(AEADNonce)));
  lAEAD.Clear;
  AssertTrue('Sealing after Clear raises EChaCha20Poly1305',SealRaises(HexStrToBytes(AEADNonce)));
end;


procedure TTestChaCha20Poly1305.TestCounterLimit;

var
  lData: TChaCha20Block;
  lNonce: TChaCha20Nonce;

  // True when Crypt of aLen bytes from block aCounter raises EChaCha20Poly1305
  function CryptRaises(aCounter: DWord; aLen: SizeInt): Boolean;
  begin
    Result:=False;
    try
      TChaCha20.Crypt(CountingKey,aCounter,lNonce,@lData,@lData,aLen);
    except
      on EChaCha20Poly1305 do
        Result:=True;
    end;
  end;

begin
  FillChar(lData,SizeOf(lData),0);
  FillChar(lNonce,SizeOf(lNonce),0);
  AssertFalse('Last block of the counter range accepted',CryptRaises(High(DWord),ChaCha20BlockSize));
  AssertTrue('Block after counter 2^32-1 raises EChaCha20Poly1305',CryptRaises(High(DWord),ChaCha20BlockSize+1));
  AssertTrue('Negative length raises EChaCha20Poly1305',CryptRaises(1,-1));
end;


procedure TTestChaCha20Poly1305.TestSizeLimit;

{$IFDEF CPU64}
var
  lAEAD: TChaCha20Poly1305;
  lNonce: TBytes;
  lBuffer: array[0..15] of Byte;
  lRaised: Boolean;
{$ENDIF}

begin
{$IFDEF CPU64}
  lAEAD.Init(HexStrToBytes(AEADKey));
  lNonce:=HexStrToBytes(AEADNonce);
  lRaised:=False;
  try
    lAEAD.Seal(PByte(lNonce),Length(lNonce),nil,0,@lBuffer,ChaCha20Poly1305MaxData+1,@lBuffer);
  except
    on EChaCha20Poly1305 do
      lRaised:=True;
  end;
  AssertTrue('Plaintext over ChaCha20Poly1305MaxData raises EChaCha20Poly1305',lRaised);
  lRaised:=False;
  try
    lAEAD.Open(PByte(lNonce),Length(lNonce),nil,0,@lBuffer,ChaCha20Poly1305MaxData+Poly1305TagSize+1,@lBuffer);
  except
    on EChaCha20Poly1305 do
      lRaised:=True;
  end;
  AssertTrue('Ciphertext over ChaCha20Poly1305MaxData raises EChaCha20Poly1305',lRaised);
{$ELSE}
  AssertTrue('Limit beyond the range of SizeInt',High(SizeInt)<ChaCha20Poly1305MaxData);
{$ENDIF}
end;


initialization
  RegisterTest(TTestChaCha20Poly1305);
end.
