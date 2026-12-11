unit utestaes;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, fptlskdf, fpaes, fpaesgcm;

type

  { TTestAES }

  TTestAES = class(TTestCase)
  protected
    // Encrypt the hex block aPlain with the hex key aKey and return the lower case hex result
    function EncryptHex(const aKey, aPlain: String): String;
  published
    procedure TestFIPS197AppendixB;
    procedure TestFIPS197AES128;
    procedure TestFIPS197AES192;
    procedure TestFIPS197AES256;
    procedure TestRounds;
    procedure TestMultipleBlocks;
    procedure TestInPlace;
    procedure TestInvalidKeySize;
    procedure TestNotInitialized;
    procedure TestCounter;
    procedure TestCounterWrap;
    procedure TestHardwareSelection;
    procedure TestDecryptFIPS197;
    procedure TestDecryptRoundTrip;
    procedure TestDecryptCBC;
    procedure TestDecryptCBCLength;
  end;

  { TTestAESPortable }

  TTestAESPortable = class(TTestAES)
  private
    FSaved: Boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  end;

  { TTestAESGCM }

  TTestAESGCM = class(TTestCase)
  protected
    // Seal with hex arguments, check the hex result aExpected, then open it again
    procedure CheckCase(const aName, aKey, aNonce, aAD, aPlain, aExpected: String);
  published
    procedure TestCase1EmptyMessage;
    procedure TestCase2ZeroBlock;
    procedure TestCase3NoAD;
    procedure TestCase4PartialBlock;
    procedure TestCase5ShortNonce;
    procedure TestCase6LongNonce;
    procedure TestCase10AES192;
    procedure TestCase16AES256;
    procedure TestLongMessage;
    procedure TestTamperedTag;
    procedure TestTamperedCiphertext;
    procedure TestTamperedAD;
    procedure TestShortInput;
    procedure TestInPlace;
    procedure TestEmptyNonce;
    procedure TestSizeLimit;
    procedure TestHardwareMatchesPortable;
  end;

  { TTestAESGCMPortable }

  TTestAESGCMPortable = class(TTestAESGCM)
  private
    FSaved: Boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  end;

implementation

const
  FIPSPlain = '00112233445566778899aabbccddeeff';
  Key128 = '000102030405060708090a0b0c0d0e0f';
  Key192 = '000102030405060708090a0b0c0d0e0f1011121314151617';
  Key256 = '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f';
  GCMKey = 'feffe9928665731c6d6a8f9467308308';
  GCMNonce = 'cafebabefacedbaddecaf888';
  GCMAD = 'feedfacedeadbeeffeedfacedeadbeefabaddad2';
  GCMPlain = 'd9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a72'
    +'1c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b391aafd255';
  GCMPlain60 = 'd9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a72'
    +'1c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39';
  GCMCase4 = '42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e'
    +'21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e091'
    +'5bc94fbc3221a5db94fae95ae7121a47';


// Lower case hex of aBytes
function Hex(const aBytes: TBytes): String;

begin
  Result:=LowerCase(BytesToHexStr(aBytes));
end;


function TTestAES.EncryptHex(const aKey, aPlain: String): String;

var
  lAES: TAES;
  lData: TBytes;

begin
  lAES.Init(HexStrToBytes(aKey));
  lData:=HexStrToBytes(aPlain);
  lAES.EncryptBlocks(PByte(lData),PByte(lData),Length(lData) div AESBlockSize);
  lAES.Clear;
  Result:=Hex(lData);
end;


procedure TTestAES.TestFIPS197AppendixB;

begin
  AssertEquals('FIPS-197 appendix B','3925841d02dc09fbdc118597196a0b32',
    EncryptHex('2b7e151628aed2a6abf7158809cf4f3c','3243f6a8885a308d313198a2e0370734'));
end;


procedure TTestAES.TestFIPS197AES128;

begin
  AssertEquals('FIPS-197 appendix C.1','69c4e0d86a7b0430d8cdb78070b4c55a',EncryptHex(Key128,FIPSPlain));
end;


procedure TTestAES.TestFIPS197AES192;

begin
  AssertEquals('FIPS-197 appendix C.2','dda97ca4864cdfe06eaf70a0ec0d7191',EncryptHex(Key192,FIPSPlain));
end;


procedure TTestAES.TestFIPS197AES256;

begin
  AssertEquals('FIPS-197 appendix C.3','8ea2b7ca516745bfeafc49904b496089',EncryptHex(Key256,FIPSPlain));
end;


procedure TTestAES.TestRounds;

var
  lAES: TAES;

begin
  lAES:=Default(TAES);
  AssertEquals('No rounds before Init',0,lAES.Rounds);
  lAES.Init(HexStrToBytes(Key128));
  AssertEquals('AES-128 rounds',10,lAES.Rounds);
  lAES.Init(HexStrToBytes(Key192));
  AssertEquals('AES-192 rounds',12,lAES.Rounds);
  lAES.Init(HexStrToBytes(Key256));
  AssertEquals('AES-256 rounds',14,lAES.Rounds);
  lAES.Clear;
  AssertEquals('No rounds after Clear',0,lAES.Rounds);
end;


procedure TTestAES.TestMultipleBlocks;

var
  I: Integer;
  lPlain: TBytes;

begin
  lPlain:=[];
  SetLength(lPlain,7*AESBlockSize);
  for I:=0 to Length(lPlain)-1 do
    lPlain[I]:=I;
  AssertEquals('Seven blocks with AES-192, computed with OpenSSL',
    '0060bffe46834bb8da5cf9a61ff220ae93ae3b7f9fc2e8159d05a6a9f5e24f2d779fe44f29fffa2c25d3464fc3db3c49'
    +'6825f06f75185d483b2153786312819e27549e3127592d93f091608d27e966d4b8e995e46d584b742b7a77657bc41337'
    +'487b23423d1929187ac259d64525940a',
    EncryptHex(Key192,Hex(lPlain)));
end;


procedure TTestAES.TestInPlace;

var
  lAES: TAES;
  lIn, lOut: TAESBlock;
  lData: TBytes;

begin
  lAES.Init(HexStrToBytes(Key128));
  lData:=HexStrToBytes(FIPSPlain);
  Move(lData[0],lIn,AESBlockSize);
  lAES.EncryptBlock(lIn,lOut);
  AssertEquals('Separate output block','69c4e0d86a7b0430d8cdb78070b4c55a',Hex(BytesFromVar(@lOut,AESBlockSize)));
  lAES.EncryptBlock(lIn,lIn);
  AssertEquals('Output block is the input block','69c4e0d86a7b0430d8cdb78070b4c55a',Hex(BytesFromVar(@lIn,AESBlockSize)));
end;


procedure TTestAES.TestInvalidKeySize;

var
  lAES: TAES;
  lSize: Integer;
  lKey: TBytes;

begin
  for lSize in [0,15,17,31,33] do
    begin
    lKey:=[];
    SetLength(lKey,lSize);
    try
      lAES.Init(lKey);
      Fail(Format('Key of %d bytes raises EAES',[lSize]));
    except
      on E: EAES do ;
    end;
    AssertEquals('No rounds after a rejected key',0,lAES.Rounds);
    end;
end;


procedure TTestAES.TestNotInitialized;

var
  lAES: TAES;
  lBlock: TAESBlock;

begin
  lAES.Init(HexStrToBytes(Key128));
  lAES.Clear;
  FillChar(lBlock,SizeOf(lBlock),0);
  try
    lAES.EncryptBlock(lBlock,lBlock);
    Fail('Encryption after Clear raises EAES');
  except
    on E: EAES do ;
  end;
end;


// aCount counter blocks starting at aCounter, built one by one
function CounterBlocks(const aCounter: TAESBlock; aCount: Integer): TBytes;

var
  B: Integer;
  lValue: DWord;

begin
  Result:=[];
  SetLength(Result,aCount*AESBlockSize);
  lValue:=(DWord(aCounter[12]) shl 24) or (DWord(aCounter[13]) shl 16) or (DWord(aCounter[14]) shl 8) or aCounter[15];
  for B:=0 to aCount-1 do
    begin
    Move(aCounter,Result[B*AESBlockSize],12);
    Result[B*AESBlockSize+12]:=Byte(lValue shr 24);
    Result[B*AESBlockSize+13]:=Byte(lValue shr 16);
    Result[B*AESBlockSize+14]:=Byte(lValue shr 8);
    Result[B*AESBlockSize+15]:=Byte(lValue);
    {$push}{$Q-}{$R-}
    Inc(lValue);
    {$pop}
    end;
end;


procedure TTestAES.TestCounter;

var
  I, lCount: Integer;
  lAES: TAES;
  lCounter, lStart: TAESBlock;
  lData, lExpected, lStream: TBytes;

begin
  lAES.Init(HexStrToBytes(Key256));
  for I:=0 to AESBlockSize-1 do
    lStart[I]:=$A0+I;
  for lCount in [0,1,3,4,5,8,9,17] do
    begin
    lData:=[];
    SetLength(lData,lCount*AESBlockSize);
    for I:=0 to Length(lData)-1 do
      lData[I]:=Byte(I*13+lCount);
    lStream:=CounterBlocks(lStart,lCount+1);
    lAES.EncryptBlocks(PByte(lStream),PByte(lStream),lCount);
    lExpected:=Copy(lData);
    for I:=0 to Length(lExpected)-1 do
      lExpected[I]:=lExpected[I] xor lStream[I];
    lCounter:=lStart;
    lAES.EncryptCounter(lCounter,PByte(lData),PByte(lData),lCount);
    AssertEquals(Format('%d blocks in counter mode in place',[lCount]),Hex(lExpected),Hex(lData));
    AssertEquals(Format('Counter after %d blocks',[lCount]),Hex(Copy(lStream,lCount*AESBlockSize,AESBlockSize)),
      Hex(BytesFromVar(@lCounter,AESBlockSize)));
    end;
end;


procedure TTestAES.TestCounterWrap;

var
  I: Integer;
  lAES: TAES;
  lCounter, lStart: TAESBlock;
  lData, lExpected, lStream: TBytes;

begin
  lAES.Init(HexStrToBytes(Key128));
  FillChar(lStart,SizeOf(lStart),$11);
  lStart[12]:=$FF;
  lStart[13]:=$FF;
  lStart[14]:=$FF;
  lStart[15]:=$FE;
  lStream:=CounterBlocks(lStart,6);
  AssertEquals('Reference counter wraps to zero','11111111111111111111111100000000',
    Hex(Copy(lStream,2*AESBlockSize,AESBlockSize)));
  lAES.EncryptBlocks(PByte(lStream),PByte(lStream),5);
  lData:=[];
  SetLength(lData,5*AESBlockSize);
  for I:=0 to Length(lData)-1 do
    lData[I]:=Byte(I);
  lExpected:=Copy(lData);
  for I:=0 to Length(lExpected)-1 do
    lExpected[I]:=lExpected[I] xor lStream[I];
  lCounter:=lStart;
  lAES.EncryptCounter(lCounter,PByte(lData),PByte(lData),5);
  AssertEquals('Counter wraps modulo 2^32 without touching the first 12 bytes',Hex(lExpected),Hex(lData));
  AssertEquals('Counter after the wrap','11111111111111111111111100000003',Hex(BytesFromVar(@lCounter,AESBlockSize)));
end;


procedure TTestAES.TestHardwareSelection;

var
  lAES: TAES;

begin
  lAES.Init(HexStrToBytes(Key128));
  AssertEquals('Init selects AES-NI exactly when allowed and available',AESUseHardware and AESHardwareAvailable,
    lAES.Hardware);
  lAES.Clear;
  AssertFalse('No AES-NI after Clear',lAES.Hardware);
end;


// Decrypt the hex blocks aCipher with the hex key aKey and return the lower case hex result
function DecryptHex(const aKey, aCipher: String): String;

var
  lAES: TAES;
  lData: TBytes;

begin
  lAES.Init(HexStrToBytes(aKey));
  lData:=HexStrToBytes(aCipher);
  lAES.DecryptBlocks(PByte(lData),PByte(lData),Length(lData) div AESBlockSize);
  lAES.Clear;
  Result:=Hex(lData);
end;


procedure TTestAES.TestDecryptFIPS197;

begin
  AssertEquals('FIPS-197 appendix C.1 inverse',FIPSPlain,DecryptHex(Key128,'69c4e0d86a7b0430d8cdb78070b4c55a'));
  AssertEquals('FIPS-197 appendix C.2 inverse',FIPSPlain,DecryptHex(Key192,'dda97ca4864cdfe06eaf70a0ec0d7191'));
  AssertEquals('FIPS-197 appendix C.3 inverse',FIPSPlain,DecryptHex(Key256,'8ea2b7ca516745bfeafc49904b496089'));
end;


procedure TTestAES.TestDecryptRoundTrip;

var
  I: Integer;
  lAES: TAES;
  lPlain, lData: TBytes;

begin
  lPlain:=[];
  SetLength(lPlain,256*AESBlockSize);
  for I:=0 to Length(lPlain)-1 do
    lPlain[I]:=Byte(I*31+7);
  lAES.Init(HexStrToBytes(Key256));
  lData:=Copy(lPlain);
  lAES.EncryptBlocks(PByte(lData),PByte(lData),256);
  lAES.DecryptBlocks(PByte(lData),PByte(lData),256);
  AssertEquals('Decryption inverts encryption over 256 blocks',Hex(lPlain),Hex(lData));
end;


procedure TTestAES.TestDecryptCBC;

var
  lAES: TAES;
  lIV: TAESBlock;
  lIVBytes, lData: TBytes;

begin
  lAES.Init(HexStrToBytes('2b7e151628aed2a6abf7158809cf4f3c'));
  lIVBytes:=HexStrToBytes('000102030405060708090a0b0c0d0e0f');
  Move(lIVBytes[0],lIV,AESBlockSize);
  lData:=HexStrToBytes('7649abac8119b246cee98e9b12e9197d5086cb9b507219ee95db113a917678b2'
    +'73bed6b8e3c1743b7116e69e222295163ff1caa1681fac09120eca307586e1a7');
  lAES.DecryptCBC(lIV,PByte(lData),PByte(lData),Length(lData));
  AssertEquals('NIST SP 800-38A F.2.2 CBC-AES128 decryption',
    '6bc1bee22e409f96e93d7e117393172aae2d8a571e03ac9c9eb76fac45af8e51'
    +'30c81c46a35ce411e5fbc1191a0a52eff69f2445df4f9b17ad2b417be66c3710',Hex(lData));
end;


procedure TTestAES.TestDecryptCBCLength;

var
  lAES: TAES;
  lIV: TAESBlock;
  lData: array[0..16] of Byte;

begin
  lAES.Init(HexStrToBytes(Key128));
  FillChar(lIV,SizeOf(lIV),0);
  FillChar(lData,SizeOf(lData),0);
  try
    lAES.DecryptCBC(lIV,@lData,@lData,17);
    Fail('CBC data of 17 bytes raises EAES');
  except
    on E: EAES do ;
  end;
end;


procedure TTestAESPortable.SetUp;

begin
  inherited SetUp;
  FSaved:=AESUseHardware;
  AESUseHardware:=False;
end;


procedure TTestAESPortable.TearDown;

begin
  AESUseHardware:=FSaved;
  inherited TearDown;
end;


procedure TTestAESGCM.CheckCase(const aName, aKey, aNonce, aAD, aPlain, aExpected: String);

var
  lGCM: TAESGCM;
  lSealed, lPlain: TBytes;

begin
  lGCM.Init(HexStrToBytes(aKey));
  lSealed:=lGCM.Seal(HexStrToBytes(aNonce),HexStrToBytes(aAD),HexStrToBytes(aPlain));
  AssertEquals(aName+': ciphertext and tag',aExpected,Hex(lSealed));
  AssertTrue(aName+': opens',lGCM.Open(HexStrToBytes(aNonce),HexStrToBytes(aAD),lSealed,lPlain));
  AssertEquals(aName+': plaintext after open',aPlain,Hex(lPlain));
  lGCM.Clear;
end;


procedure TTestAESGCM.TestCase1EmptyMessage;

begin
  CheckCase('Test case 1','00000000000000000000000000000000','000000000000000000000000','','',
    '58e2fccefa7e3061367f1d57a4e7455a');
end;


procedure TTestAESGCM.TestCase2ZeroBlock;

begin
  CheckCase('Test case 2','00000000000000000000000000000000','000000000000000000000000','',
    '00000000000000000000000000000000','0388dace60b6a392f328c2b971b2fe78ab6e47d42cec13bdf53a67b21257bddf');
end;


procedure TTestAESGCM.TestCase3NoAD;

begin
  CheckCase('Test case 3',GCMKey,GCMNonce,'',GCMPlain,
    '42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e'
    +'21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e091473f5985'
    +'4d5c2af327cd64a62cf35abd2ba6fab4');
end;


procedure TTestAESGCM.TestCase4PartialBlock;

begin
  CheckCase('Test case 4',GCMKey,GCMNonce,GCMAD,GCMPlain60,GCMCase4);
end;


procedure TTestAESGCM.TestCase5ShortNonce;

begin
  CheckCase('Test case 5',GCMKey,'cafebabefacedbad',GCMAD,GCMPlain60,
    '61353b4c2806934a777ff51fa22a4755699b2a714fcdc6f83766e5f97b6c7423'
    +'73806900e49f24b22b097544d4896b424989b5e1ebac0f07c23f4598'
    +'3612d2e79e3b0785561be14aaca2fccb');
end;


procedure TTestAESGCM.TestCase6LongNonce;

begin
  CheckCase('Test case 6',GCMKey,
    '9313225df88406e555909c5aff5269aa6a7a9538534f7da1e4c303d2a318a728'
    +'c3c0c95156809539fcf0e2429a6b525416aedbf5a0de6a57a637b39b',GCMAD,GCMPlain60,
    '8ce24998625615b603a033aca13fb894be9112a5c3a211a8ba262a3cca7e2ca7'
    +'01e4a9a4fba43c90ccdcb281d48c7c6fd62875d2aca417034c34aee5'
    +'619cc5aefffe0bfa462af43c1699d050');
end;


procedure TTestAESGCM.TestCase10AES192;

begin
  CheckCase('Test case 10',GCMKey+'feffe9928665731c',GCMNonce,GCMAD,GCMPlain60,
    '3980ca0b3c00e841eb06fac4872a2757859e1ceaa6efd984628593b40ca1e19c'
    +'7d773d00c144c525ac619d18c84a3f4718e2448b2fe324d9ccda2710'
    +'2519498e80f1478f37ba55bd6d27618c');
end;


procedure TTestAESGCM.TestCase16AES256;

begin
  CheckCase('Test case 16',GCMKey+GCMKey,GCMNonce,GCMAD,GCMPlain60,
    '522dc1f099567d07f47f37a32a84427d643a8cdcbfe5c0c97598a2bd2555d1aa'
    +'8cb08e48590dbb3da7b08b1056828838c5f61e6393ba7a0abcc9f662'
    +'76fc6ece0f4e1768cddf8853bb2d551b');
end;


procedure TTestAESGCM.TestLongMessage;

var
  I: Integer;
  lGCM: TAESGCM;
  lKey, lNonce, lPlain, lSealed, lOpened: TBytes;

begin
  lKey:=HexStrToBytes(Key128);
  lNonce:=HexStrToBytes('000102030405060708090a0b');
  lPlain:=[];
  SetLength(lPlain,1000);
  for I:=0 to Length(lPlain)-1 do
    lPlain[I]:=Byte(I*7);
  lGCM.Init(lKey);
  lSealed:=lGCM.Seal(lNonce,TEncoding.ASCII.GetBytes('header'),lPlain);
  AssertEquals('SHA-256 of 1000 sealed bytes, computed with OpenSSL',
    '0532a31d479662a8381ae565c851bd7587a177be9f0620ca48b88d348d137d00',Hex(TTLS.Hash(thaSHA256,lSealed)));
  AssertTrue('Long message opens',lGCM.Open(lNonce,TEncoding.ASCII.GetBytes('header'),lSealed,lOpened));
  AssertTrue('Long message round trip',(Length(lOpened)=1000) and CompareMem(@lOpened[0],@lPlain[0],1000));
end;


procedure TTestAESGCM.TestTamperedTag;

var
  lGCM: TAESGCM;
  lSealed, lPlain: TBytes;

begin
  lGCM.Init(HexStrToBytes(GCMKey));
  lSealed:=HexStrToBytes(GCMCase4);
  lSealed[High(lSealed)]:=lSealed[High(lSealed)] xor 1;
  AssertFalse('Changed tag is rejected',lGCM.Open(HexStrToBytes(GCMNonce),HexStrToBytes(GCMAD),lSealed,lPlain));
  AssertEquals('No plaintext after rejection',0,Length(lPlain));
end;


procedure TTestAESGCM.TestTamperedCiphertext;

var
  lGCM: TAESGCM;
  lSealed, lPlain: TBytes;

begin
  lGCM.Init(HexStrToBytes(GCMKey));
  lSealed:=HexStrToBytes(GCMCase4);
  lSealed[0]:=lSealed[0] xor $80;
  AssertFalse('Changed ciphertext is rejected',lGCM.Open(HexStrToBytes(GCMNonce),HexStrToBytes(GCMAD),lSealed,lPlain));
end;


procedure TTestAESGCM.TestTamperedAD;

var
  lGCM: TAESGCM;
  lPlain: TBytes;

begin
  lGCM.Init(HexStrToBytes(GCMKey));
  AssertFalse('Changed additional data is rejected',lGCM.Open(HexStrToBytes(GCMNonce),
    HexStrToBytes('feedfacedeadbeeffeedfacedeadbeefabaddad3'),HexStrToBytes(GCMCase4),lPlain));
  AssertFalse('Missing additional data is rejected',lGCM.Open(HexStrToBytes(GCMNonce),nil,HexStrToBytes(GCMCase4),lPlain));
  AssertFalse('Other nonce is rejected',lGCM.Open(HexStrToBytes('cafebabefacedbaddecaf889'),
    HexStrToBytes(GCMAD),HexStrToBytes(GCMCase4),lPlain));
end;


procedure TTestAESGCM.TestShortInput;

var
  lGCM: TAESGCM;
  lPlain: TBytes;

begin
  lGCM.Init(HexStrToBytes(GCMKey));
  AssertFalse('Input shorter than the tag is rejected',lGCM.Open(HexStrToBytes(GCMNonce),nil,
    HexStrToBytes('58e2fccefa7e3061367f1d57a4e745'),lPlain));
  AssertFalse('Empty input is rejected',lGCM.Open(HexStrToBytes(GCMNonce),nil,nil,lPlain));
end;


procedure TTestAESGCM.TestInPlace;

var
  lGCM: TAESGCM;
  lNonce, lAD, lBuffer: TBytes;

begin
  lGCM.Init(HexStrToBytes(GCMKey));
  lNonce:=HexStrToBytes(GCMNonce);
  lAD:=HexStrToBytes(GCMAD);
  lBuffer:=HexStrToBytes(GCMPlain60);
  SetLength(lBuffer,Length(lBuffer)+AESGCMTagSize);
  lGCM.Seal(PByte(lNonce),Length(lNonce),PByte(lAD),Length(lAD),PByte(lBuffer),60,PByte(lBuffer));
  AssertEquals('Sealed in place',GCMCase4,Hex(lBuffer));
  AssertTrue('Opens in place',lGCM.Open(PByte(lNonce),Length(lNonce),PByte(lAD),Length(lAD),PByte(lBuffer),
    Length(lBuffer),PByte(lBuffer)));
  AssertEquals('Opened in place',GCMPlain60,Hex(Copy(lBuffer,0,60)));
  lBuffer:=HexStrToBytes(GCMCase4);
  lBuffer[5]:=lBuffer[5] xor 1;
  AssertFalse('Changed ciphertext is rejected in place',lGCM.Open(PByte(lNonce),Length(lNonce),PByte(lAD),
    Length(lAD),PByte(lBuffer),Length(lBuffer),PByte(lBuffer)));
  AssertEquals('Output is zeroed after rejection',StringOfChar('0',120),Hex(Copy(lBuffer,0,60)));
end;


procedure TTestAESGCM.TestEmptyNonce;

var
  lGCM: TAESGCM;

begin
  lGCM.Init(HexStrToBytes(GCMKey));
  try
    lGCM.Seal(nil,nil,HexStrToBytes(GCMPlain60));
    Fail('Empty nonce raises EAESGCM');
  except
    on E: EAESGCM do ;
  end;
end;


procedure TTestAESGCM.TestSizeLimit;

{$IFDEF CPU64}
var
  lGCM: TAESGCM;
  lNonce: TBytes;
  lBuffer: array[0..15] of Byte;

  // True when Seal with the given lengths raises EAESGCM
  function SealRaises(aNonceLen, aADLen, aDataLen: SizeInt): Boolean;
  begin
    Result:=False;
    try
      lGCM.Seal(PByte(lNonce),aNonceLen,@lBuffer,aADLen,@lBuffer,aDataLen,@lBuffer);
    except
      on EAESGCM do
        Result:=True;
    end;
  end;
{$ENDIF}

begin
{$IFDEF CPU64}
  lGCM.Init(HexStrToBytes(GCMKey));
  lNonce:=HexStrToBytes(GCMNonce);
  AssertTrue('Plaintext over AESGCMMaxData raises EAESGCM',SealRaises(Length(lNonce),0,AESGCMMaxData+1));
  AssertTrue('Additional data over AESGCMMaxAD raises EAESGCM',SealRaises(Length(lNonce),AESGCMMaxAD+1,0));
  AssertTrue('Nonce over AESGCMMaxAD raises EAESGCM',SealRaises(AESGCMMaxAD+1,0,0));
  try
    lGCM.Open(PByte(lNonce),Length(lNonce),nil,0,@lBuffer,AESGCMMaxData+AESGCMTagSize+1,@lBuffer);
    Fail('Ciphertext over AESGCMMaxData raises EAESGCM');
  except
    on EAESGCM do ;
  end;
{$ELSE}
  AssertTrue('Limit beyond the range of SizeInt',High(SizeInt)<AESGCMMaxData);
{$ENDIF}
end;


procedure TTestAESGCM.TestHardwareMatchesPortable;

var
  I, lADLen, lDataLen, lNonceLen: Integer;
  lSaved: Boolean;
  lPortable, lHardware: TAESGCM;
  lKey, lNonce, lAD, lData, lSealed, lExpected, lPlain: TBytes;

begin
  lSaved:=AESUseHardware;
  lKey:=HexStrToBytes(Key256);
  try
    AESUseHardware:=False;
    lPortable.Init(lKey);
    AESUseHardware:=True;
    lHardware.Init(lKey);
  finally
    AESUseHardware:=lSaved;
  end;
  for lNonceLen in [12,8,60] do
    for lADLen in [0,5,16,33,64,77] do
      for lDataLen in [0,1,15,16,17,31,48,63,64,65,100,128,255,1000] do
        begin
        lNonce:=[];
        SetLength(lNonce,lNonceLen);
        for I:=0 to lNonceLen-1 do
          lNonce[I]:=Byte(I*3+lDataLen);
        lAD:=[];
        SetLength(lAD,lADLen);
        for I:=0 to lADLen-1 do
          lAD[I]:=Byte(I*5+1);
        lData:=[];
        SetLength(lData,lDataLen);
        for I:=0 to lDataLen-1 do
          lData[I]:=Byte(I*7+lADLen);
        lExpected:=lPortable.Seal(lNonce,lAD,lData);
        lSealed:=lHardware.Seal(lNonce,lAD,lData);
        AssertEquals(Format('Nonce %d, AD %d, data %d: same output',[lNonceLen,lADLen,lDataLen]),Hex(lExpected),
          Hex(lSealed));
        AssertTrue(Format('Nonce %d, AD %d, data %d: opens',[lNonceLen,lADLen,lDataLen]),
          lHardware.Open(lNonce,lAD,lSealed,lPlain) and (Hex(lPlain)=Hex(lData)));
        end;
end;


procedure TTestAESGCMPortable.SetUp;

begin
  inherited SetUp;
  FSaved:=AESUseHardware;
  AESUseHardware:=False;
end;


procedure TTestAESGCMPortable.TearDown;

begin
  AESUseHardware:=FSaved;
  inherited TearDown;
end;


initialization
  RegisterTests([TTestAES,TTestAESPortable,TTestAESGCM,TTestAESGCMPortable]);
end.
