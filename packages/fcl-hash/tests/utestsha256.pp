unit utestsha256;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testutils, testregistry, fpecc, fpsha256, fphashutils;

type

  { TTestSHA256 }

  TTestSHA256 = class(TTestCase)
  Public
    Procedure TestHexString(Const aString,aDigest : String);
    Procedure TestBase64String(Const aString,aDigest : String);
    Procedure TestHMACString(Const aString,aKey,aDigest : String);
    Procedure TestPBKDF2String(Const aPassword,aSalt : AnsiString; aIterations,aLength : Integer; Const aDigest : String);
  published
    procedure TestEmpty;
    procedure TestSmallString;
    procedure TestEmptyBase64;
    procedure TestSmallBase64;
    procedure TestSmallHMAC;
    procedure TestHMACStream;
    procedure TestOver4GiB;
    procedure TestHKDF;
    procedure TestHKDFSHA224;
    procedure TestAllBlockLengths;
    procedure TestPBKDF2RFC7914;
    procedure TestPBKDF2RFC6070Inputs;
    procedure TestPBKDF2KeyLengths;
    procedure TestPBKDF2Invalid;
  end;

  { TTestECDSASHA256 }

  TTestECDSASHA256 = Class(TTestCase)
    // base64url encoded
    Const
    aInput =
      'eyJ0eXAiOiJKV1QiLCJhbGciOiJFUzI1NiJ9.' +
      'eyJpYXQiOjE1MTYyMzkwMjIsImV4cCI6MTUxNjI0OTAyMiwiaXNzIjoiRGVscGhpIEpPU0UgYW5kIEpXVCBMaWJyYXJ5In0';
    aOutput =
      '4QDMKAvHwb6pA5fN0oQjlzuKmPIlNpmIQ8vPH7zy4fjZdtcPVJMtfiVhztwQldQL9A5yzBKI8q2puVygm-2Adw';
    // Private key in PEM format
    Const APrivateKeyPem =
        '-----BEGIN EC PRIVATE KEY-----'+ #10+
        'MHcCAQEEIFzS3/5bCnrlpa4902/zkYzURF6E2D8pazgnJu4smhpQoAoGCCqGSM49'+ #10+
        'AwEHoUQDQgAEqTjyg2z65i+zbyUZW8BQ+K87DNsICRaEH7Fy7Rm3MseXy9ItSCQU'+ #10+
        'VeJbtO6kYUA00mx7bKoC1sx5sbtFExnYPQ=='+ #10+
        '-----END EC PRIVATE KEY-----';
   Published
     Procedure TestSignVerify;
     Procedure TestVerify;
     Procedure TestVerifyFromKey;
     Procedure TestSignInvalidKey;
     Procedure TestSignatureToDER;
     Procedure TestSignatureFromDER;
     Procedure TestSignatureFromDERInvalid;
     Procedure TestVerifyOpenSSLDERSignature;
     Procedure TestSignatureDERRoundTrip;
   end;

implementation

uses
   fppem, fpecdsa,  basenenc;

{ TTestECDSASHA256 }

// r||s signature from the hex of r and s, each left-padded with zeros to 32 bytes.
function RawSignature(const aRHex, aSHex: String): TEccSignature;

var
  lBytes: TBytes;

begin
  lBytes:=HexStrToBytes(StringOfChar('0',64-Length(aRHex))+aRHex+StringOfChar('0',64-Length(aSHex))+aSHex);
  Move(lBytes[0],Result,SizeOf(Result));
end;


procedure TTestECDSASHA256.TestSignatureToDER;

begin
  AssertEquals('Small values','3006020101020102',
    LowerCase(BytesToHexStr(TECDSA.SignatureToDER(RawSignature('01','02')))));
  AssertEquals('Zero values','3006020100020100',
    LowerCase(BytesToHexStr(TECDSA.SignatureToDER(RawSignature('','')))));
  AssertEquals('High bit set gets a zero sign byte','300702020080020101',
    LowerCase(BytesToHexStr(TECDSA.SignatureToDER(RawSignature('80','01')))));
  AssertEquals('Full length values',
    '3046022100'+StringOfChar('f',64)+'022100'+StringOfChar('8',64),
    LowerCase(BytesToHexStr(TECDSA.SignatureToDER(RawSignature(StringOfChar('f',64),StringOfChar('8',64))))));
  AssertEquals('Leading zero byte stripped before the sign byte check',
    '302502200080'+StringOfChar('8',60)+'020101',
    LowerCase(BytesToHexStr(TECDSA.SignatureToDER(RawSignature('0080'+StringOfChar('8',60),'01')))));
end;


procedure TTestECDSASHA256.TestSignatureFromDER;

var
  lSig, lExpected: TEccSignature;

begin
  AssertTrue('Small values parsed',TECDSA.SignatureFromDER(HexStrToBytes('3006020101020102'),lSig));
  lExpected:=RawSignature('01','02');
  AssertTrue('Small values',CompareMem(@lSig,@lExpected,SizeOf(lSig)));
  AssertTrue('Sign byte parsed',TECDSA.SignatureFromDER(HexStrToBytes('300702020080020101'),lSig));
  lExpected:=RawSignature('80','01');
  AssertTrue('Sign byte removed',CompareMem(@lSig,@lExpected,SizeOf(lSig)));
  AssertTrue('Full length parsed',TECDSA.SignatureFromDER(
    HexStrToBytes('3046022100'+StringOfChar('f',64)+'022100'+StringOfChar('8',64)),lSig));
  lExpected:=RawSignature(StringOfChar('f',64),StringOfChar('8',64));
  AssertTrue('Full length values',CompareMem(@lSig,@lExpected,SizeOf(lSig)));
end;


procedure TTestECDSASHA256.TestSignatureFromDERInvalid;

const
  Invalid: array[0..10] of String = (
    '',
    '3106020101020102',
    '3007020101020102',
    '300702010102010200',
    '3006020180020102',
    '300702020001020102',
    '30050200020102',
    '308106020101020102',
    '3003020101',
    '3006030101020102',
    '30060201010201'
  );

var
  I: Integer;
  lSig, lZero: TEccSignature;
  lTooLarge: String;

begin
  lZero:=Default(TEccSignature);
  for I:=Low(Invalid) to High(Invalid) do
    begin
    lSig[0]:=1;
    AssertFalse('Rejected: '+Invalid[I],TECDSA.SignatureFromDER(HexStrToBytes(Invalid[I]),lSig));
    AssertTrue('Zero signature after rejecting '+Invalid[I],CompareMem(@lSig,@lZero,SizeOf(lSig)));
    end;
  lTooLarge:='3026022101'+StringOfChar('0',64)+'020101';
  AssertFalse('Rejected: value of 33 bytes',TECDSA.SignatureFromDER(HexStrToBytes(lTooLarge),lSig));
end;


procedure TTestECDSASHA256.TestVerifyOpenSSLDERSignature;

const
  PublicKeyX963 = '0454a0ba898010437dbb9b6b9be305b871670d20cf3e24ae04c42fe2691fe09707'
                + 'f9f5b8c04bf7092b96ff8c535a2b8989c4c549d5fa457db22c08e13f7d297341';
  SignatureDER = '3045022100ac707c4cea434b359862f5f855396909ca52217aa0e0be923ff0b24707a0f53f'
               + '02201351cc44d09b5989583195657ed0e1ede3d5cc767caecdec836ec54cf88237d4';
  Message = 'TLS 1.3, server CertificateVerify';

var
  lKeyBytes: TBytes;
  lPublicKey: TEccPublicKey;
  lSig: TEccSignature;

begin
  lKeyBytes:=HexStrToBytes(PublicKeyX963);
  AssertTrue('Public key imported',EccImportX963(PByteBuffer(lKeyBytes),Length(lKeyBytes),lPublicKey));
  AssertTrue('OpenSSL signature parsed',TECDSA.SignatureFromDER(HexStrToBytes(SignatureDER),lSig));
  AssertTrue('OpenSSL signature verified',TECDSA.VerifySHA256(TEncoding.ASCII.GetBytes(Message),lPublicKey,lSig));
  AssertEquals('Re-encoded signature equals the OpenSSL encoding',SignatureDER,
    LowerCase(BytesToHexStr(TECDSA.SignatureToDER(lSig))));
end;


procedure TTestECDSASHA256.TestSignatureDERRoundTrip;

var
  lPrivateKey: TEccPrivateKey;
  lPublicKey: TEccPublicKey;
  lSig, lParsed: TEccSignature;
  I: Integer;

begin
  AssertTrue('Key generated',EccMakeKey(lPublicKey,lPrivateKey));
  for I:=1 to 20 do
    begin
    AssertTrue('Signed',TECDSA.SignSHA256('payload '+IntToStr(I),lPrivateKey,lSig));
    AssertTrue('Parsed',TECDSA.SignatureFromDER(TECDSA.SignatureToDER(lSig),lParsed));
    AssertTrue('Round trip keeps the signature',CompareMem(@lSig,@lParsed,SizeOf(lSig)));
    end;
end;


procedure TTestECDSASHA256.TestSignVerify;

var
  aPrivateKey : TEccPrivateKey;
  aPublicKey : TEccPublicKey;
  aSignature : TECCSignature;
  X,Y : Ansistring;
  S : TStringStream;

begin
  S:=TStringStream.Create(APrivateKeyPem);
  try
    AssertTrue('Loaded key',PemLoadECDSA(S,aPrivateKey,aPublicKey,X,Y));
    AssertTrue('Signed',TECDSA.SignSHA256(aInput,aPrivateKey,aSignature));
    AssertTrue('Verified with the public key from the PEM',TECDSA.VerifySHA256(aInput,aPublicKey,aSignature));
    EccPublicKeyFromPrivateKey(aPublicKey,aPrivateKey);
    AssertTrue('Verified with the public key from the private key',TECDSA.VerifySHA256(aInput,aPublicKey,aSignature));
    AssertTrue('Verified with the private key',TECDSA.VerifySHA256(aInput,aPrivateKey,aSignature));
    AssertFalse('Other payload not verified',TECDSA.VerifySHA256(aInput+'x',aPublicKey,aSignature));
    aSignature[0]:=aSignature[0] xor 1;
    AssertFalse('Changed signature not verified',TECDSA.VerifySHA256(aInput,aPublicKey,aSignature));
  finally
    S.Free;
  end;
end;

procedure TTestECDSASHA256.TestVerify;

var
  aPrivateKey : TEccPrivateKey;
  aPublicKey : TEccPublicKey;
  aSignature : TECCSignature;
  X,Y : Ansistring;
  S : TStringStream;

begin
  S:=TStringStream.Create(APrivateKeyPem);
  try
    AssertTrue('Loaded key',PemLoadECDSA(S,aPrivateKey,aPublicKey,X,Y));
    AssertTrue('Encrypted',TECDSA.SignSHA256(aInput,aPrivateKey,aSignature));
    // Now verify with result of someone else (random elements)
    BytesToVar(Base64URL.Decode(aOutput),aSignature,SizeOf(aSignature));
    AssertTrue('Verified other',TECDSA.VerifySHA256(aInput,aPrivateKey,aSignature));
  finally
    S.Free;
  end;

end;

procedure TTestECDSASHA256.TestVerifyFromKey;

Const
  // from JWT.IO
  aInput2 = 'eyJhbGciOiJFUzI1NiIsInR5cCI6IkpXVCJ9.eyJzdWIiOiIxMjM0NTY3ODkwIiwibmFtZSI6IkpvaG4gRG9lIiwiYWRtaW4iOnRydWUsImlhdCI6MTUxNjIzOTAyMn0';
  aOutput2 = 'tyh-VfuzIxCyGYDlkBA7DfyjrqmSHu6pQ2hoZuFqUSLPNY2N0mpHb3nk5K17HWP_3cYHBw7AhHale5wky6-sVA';

  aPrivateKey2: TEccPrivateKey = ($7a,$f6,$73,$2f,$58,$1d,$00,$5a,$fc,$f2,$16,$f6,$38,$5f,$f6,
                $37,$10,$29,$24,$2c,$c6,$08,$40,$dd,$7d,$2a,$7a,$55,$03,$b7,
                $d2,$1c);

var
  aSignature : TECCSignature;

begin
  BytesToVar(Base64URL.Decode(aOutput2),aSignature,SizeOf(aSignature));
  AssertTrue('Verified other',TECDSA.VerifySHA256(aInput2,aPrivateKey2,aSignature));
end;

{ TTestSHA256 }

Procedure TTestSHA256.TestHexString(Const aString,aDigest : String);

var
  Digest : AnsiString;
  S : TBytes;

begin
  S:=[];
  Digest:='';
  S:=TEncoding.UTF8.GetAnsiBytes(aString);
  TSHA256.DigestHexa(S, Digest);
  AssertEquals('Correct hex digest',aDigest, Digest);
end;

procedure TTestSHA256.TestBase64String(const aString, aDigest: String);
var
  Digest : AnsiString;
  S : TBytes;

begin
  S:=TEncoding.UTF8.GetAnsiBytes(aString);
  Digest:='';
  TSHA256.DigestBase64(S,False,Digest);
  AssertEquals('Correct base64 digest',aDigest, Digest);
end;

procedure TTestSHA256.TestHMACString(const aString, aKey, aDigest: String);
var
  Digest : AnsiString;
  S,K : TBytes;

begin
  S:=TEncoding.UTF8.GetAnsiBytes(aString);
  K:=TEncoding.UTF8.GetAnsiBytes(aKey);
  TSHA256.HMACHexa(K,S,Digest);
  AssertEquals('Correct digest',aDigest, Digest);
end;

procedure TTestSHA256.TestEmpty;


begin
  TestHexString('','E3B0C44298FC1C149AFBF4C8996FB92427AE41E4649B934CA495991B7852B855');
end;

procedure TTestSHA256.TestSmallString;

begin
  TestHexString('abc','BA7816BF8F01CFEA414140DE5DAE2223B00361A396177A9CB410FF61F20015AD');
end;

procedure TTestSHA256.TestEmptyBase64;
begin
  TestBase64String('','47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU');
end;

procedure TTestSHA256.TestSmallBase64;

begin
  TestBase64String('abc','ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0');
end;

procedure TTestSHA256.TestSmallHMAC;
begin
  TestHMACString('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ',
                 'Secret key' ,
                 '6AE3261635F57BF68B6E3DF9C06ED14D3FA793F1B7BE55BC3429895B09F52F77');
end;

procedure TTestSHA256.TestHMACStream;

Var
  S : TStringStream;

begin
  S:=TStringStream.Create('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ');
  try
    AssertEquals('Correct hash','3964294B664613798D1A477EB8AD02118B48D0C5738C427613202F2ED123B5F1',TSHA256.StreamHexa(S));
  finally
    S.Free;
  end;
end;

procedure TTestSHA256.TestOver4GiB;

var
  Data : TBytes;
  Digest : AnsiString;

begin
{$IFDEF CPU64}
  if GetEnvironmentVariable('FCLHASH_LARGE_TESTS')='' then
    Ignore('Set FCLHASH_LARGE_TESTS to hash 4 GiB + 3 bytes');
  try
    SetLength(Data,(Int64(1) shl 32)+3);
  except
    on EOutOfMemory do
      Ignore('Not enough memory for 4 GiB + 3 bytes');
  end;
  Digest:='';
  TSHA256.DigestHexa(Data,Digest);
  AssertEquals('Digest of 4 GiB + 3 zero bytes','930FA067940FF8D9F427E3A116B7598503C70CE7380D66FF65F8DE33D558F7F3',Digest);
{$ELSE}
  Ignore('Needs a 64-bit target');
{$ENDIF}
end;

procedure TTestSHA256.TestHKDF;

const
  // RFC 5869 A.1
  OKM = '3CB25F25FAACD57A90434F64D0362F2A2D2D0A90CF1A5A4C5DB02D56ECC4C5BF34007208D5B887185865';

var
  Salt, IKM, Info, Output : TBytes;
  I : Integer;

begin
  IKM:=[];
  SetLength(IKM,22);
  FillChar(IKM[0],22,$0B);
  Salt:=[];
  SetLength(Salt,13);
  for I:=0 to 12 do
    Salt[I]:=I;
  Info:=[];
  SetLength(Info,10);
  for I:=0 to 9 do
    Info[I]:=$F0+I;
  Output:=[];
  AssertTrue('Derived',TSHA256.HKDF(Salt,IKM,Info,Output,42));
  AssertEquals('RFC 5869 A.1',OKM,UpperCase(BytesToHexStr(Output)));
  SetLength(Output,42);
  FillChar(Output[0],42,$AA);
  AssertTrue('Derived with a prefilled output',TSHA256.HKDF(Salt,IKM,Info,Output,42));
  AssertEquals('Prefilled output of the requested length is replaced',OKM,UpperCase(BytesToHexStr(Output)));
  SetLength(Output,10);
  AssertTrue('Derived with a shorter prefilled output',TSHA256.HKDF(Salt,IKM,Info,Output,42));
  AssertEquals('Shorter prefilled output is replaced',OKM,UpperCase(BytesToHexStr(Output)));
  AssertTrue('255 blocks',TSHA256.HKDF(Salt,IKM,Info,Output,255*32));
  AssertEquals('255 blocks length',255*32,Length(Output));
  AssertFalse('More than 255 blocks',TSHA256.HKDF(Salt,IKM,Info,Output,255*32+1));
  AssertEquals('No output for more than 255 blocks',0,Length(Output));
  AssertFalse('Negative length',TSHA256.HKDF(Salt,IKM,Info,Output,-1));
end;

procedure TTestSHA256.TestHKDFSHA224;

var
  Salt, IKM, Info, Fresh, Output : TBytes;

begin
  Salt:=TBytes([1,2,3]);
  IKM:=TBytes([4,5,6,7]);
  Info:=TBytes([8,9]);
  Fresh:=[];
  AssertTrue('Derived',TSHA224.HKDF(Salt,IKM,Info,Fresh,60));
  Output:=[];
  SetLength(Output,60);
  FillChar(Output[0],60,$AA);
  AssertTrue('Derived with a prefilled output',TSHA224.HKDF(Salt,IKM,Info,Output,60));
  AssertEquals('Prefilled output is replaced',BytesToHexStr(Fresh),BytesToHexStr(Output));
  AssertTrue('255 blocks',TSHA224.HKDF(Salt,IKM,Info,Output,255*28));
  AssertFalse('More than 255 blocks',TSHA224.HKDF(Salt,IKM,Info,Output,255*28+1));
end;

procedure TTestECDSASHA256.TestSignInvalidKey;
var
  lPrivateKey: TEccPrivateKey;
  lSignature: TEccSignature;
  I: Integer;
  lZero: Boolean;
begin
  lPrivateKey:=Default(TEccPrivateKey);
  AssertFalse('Signing with private key 0 fails',TECDSA.SignSHA256(aInput,lPrivateKey,lSignature));
  lZero:=True;
  for I:=Low(lSignature) to High(lSignature) do
    lZero:=lZero and (lSignature[I]=0);
  AssertTrue('Signature cleared after a failed self-check',lZero);
end;


procedure TTestSHA256.TestAllBlockLengths;

var
  lData, lDigests, lDigest: TBytes;
  I, N: Integer;

begin
  lData:=[];
  lDigests:=[];
  for N:=0 to 300 do
    begin
    SetLength(lData,N);
    for I:=0 to N-1 do
      lData[I]:=Byte(I mod 251);
    TSHA256.DigestBytes(lData,lDigest);
    lDigests:=Concat(lDigests,lDigest);
    end;
  TSHA256.DigestBytes(lDigests,lDigest);
  AssertEquals('Digest of the digests of lengths 0 to 300','b90e35153500e9a471591550ee25a954527c6b4448afff95f7949a2ca93300ce',LowerCase(BytesToHexStr(lDigest)));
end;


procedure TTestSHA256.TestPBKDF2String(const aPassword, aSalt: AnsiString; aIterations, aLength: Integer; const aDigest: String);

var
  lPassword, lSalt, lOutput: TBytes;

begin
  lPassword:=TEncoding.UTF8.GetAnsiBytes(aPassword);
  lSalt:=TEncoding.UTF8.GetAnsiBytes(aSalt);
  lOutput:=[];
  AssertTrue('Derived '+IntToStr(aIterations)+' iterations',TSHA256.PBKDF2(lPassword,lSalt,aIterations,lOutput,aLength));
  AssertEquals('Derived key, '+IntToStr(aIterations)+' iterations, '+IntToStr(aLength)+' bytes',aDigest,LowerCase(BytesToHexStr(lOutput)));
end;


procedure TTestSHA256.TestPBKDF2RFC7914;

begin
  TestPBKDF2String('passwd','salt',1,64,
    '55ac046e56e3089fec1691c22544b605f94185216dde0465e68b9d57c20dacbc'+
    '49ca9cccf179b645991664b39d77ef317c71b845b1e30bd509112041d3a19783');
  TestPBKDF2String('Password','NaCl',80000,64,
    '4ddcd8f60b98be21830cee5ef22701f9641a4418d04c0414aeff08876b34ab56'+
    'a1d425a1225833549adb841b51c9b3176a272bdebba1d078478f62b397f33c8d');
end;


procedure TTestSHA256.TestPBKDF2RFC6070Inputs;

begin
  TestPBKDF2String('password','salt',1,32,'120fb6cffcf8b32c43e7225256c4f837a86548c92ccc35480805987cb70be17b');
  TestPBKDF2String('password','salt',2,32,'ae4d0c95af6b46d32d0adff928f06dd02a303f8ef3c251dfd6e2d85a95474c43');
  TestPBKDF2String('password','salt',4096,32,'c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a');
  TestPBKDF2String('passwordPASSWORDpassword','saltSALTsaltSALTsaltSALTsaltSALTsalt',4096,40,
    '348c89dbcbd32b2f32d814b8116e84cf2b17347ebc1800181c4e2a1fb8dd53e1c635518c7dac47e9');
  TestPBKDF2String('pass'#0'word','sa'#0'lt',4096,16,'89b69d0516f829893c696226650a8687');
end;


procedure TTestSHA256.TestPBKDF2KeyLengths;

begin
  TestPBKDF2String(StringOfChar('x',100),'salt',2,32,'d43a18cd77bafc1a4b0c6025dbbf29c7e6d67acce6ad02a736d4a3003b6a3c26');
  TestPBKDF2String('','salt',2,32,'62384466264daadc4144018c6bd864648272b34da8980d31521ffcce92ae003b');
  TestPBKDF2String('password','salt',1,0,'');
end;


procedure TTestSHA256.TestPBKDF2Invalid;

var
  lOutput: TBytes;

begin
  lOutput:=TBytes([1,2,3]);
  AssertFalse('Zero iterations refused',TSHA256.PBKDF2(TBytes([1]),TBytes([2]),0,lOutput,32));
  AssertEquals('No output for zero iterations',0,Length(lOutput));
  lOutput:=TBytes([1,2,3]);
  AssertFalse('Negative length refused',TSHA256.PBKDF2(TBytes([1]),TBytes([2]),1,lOutput,-1));
  AssertEquals('No output for a negative length',0,Length(lOutput));
end;


initialization
  RegisterTests([TTestSHA256,TTestECDSASHA256]);
end.

