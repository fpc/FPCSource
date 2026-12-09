{ %norun }
{ %TARGET=win32,win64 }
{ Tests the bcrypt unit: record layouts against bcrypt.h and calls into bcrypt.dll with known answers }
unit TCBCrypt;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Windows, BCrypt, fpcunit, testregistry;

type

  { TTestBCrypt }

  TTestBCrypt = class(TTestCase)
  private
    FLayoutErrors: String;
    procedure CheckLayout(const aName: String; aActual, aExpected: PtrUInt);
    procedure CheckStatus(aStatus: NTSTATUS; const aMessage: String);
    function GetULongProperty(aObject: BCRYPT_HANDLE; aName: LPCWSTR): ULONG;
    function Hash(aAlgId: PWideChar; const aKey, aData: TBytes): TBytes;
    function OpenProvider(aAlgId: PWideChar; aFlags: ULONG): BCRYPT_ALG_HANDLE;
    procedure SetChainingMode(aAlg: BCRYPT_ALG_HANDLE; aMode: PWideChar);
  published
    // Record sizes and field offsets match bcrypt.h.
    procedure TestLayout;
    // Two random buffers differ, also with the system preferred generator.
    procedure TestRandom;
    // SHA-256 and HMAC-SHA256 with the FIPS 180-2 and RFC 4231 vectors.
    procedure TestHash;
    // AES-128-CBC with the NIST SP 800-38A F.2.1 vector.
    procedure TestAESCBC;
    // AES-128-GCM with test case 2 of the GCM specification.
    procedure TestAESGCM;
    // PBKDF2-HMAC-SHA256 with password, salt and 1 iteration.
    procedure TestPBKDF2;
    // ECDSA P-256 key generation, export, signing and verification.
    procedure TestECDSA;
    // Algorithm enumeration, buffer release and the error and FIPS status functions.
    procedure TestEnumAndStatus;
  end;

implementation

// True when the program runs under Wine
function RunningOnWine: Boolean;

begin
  Result:=GetProcAddress(GetModuleHandle('ntdll.dll'),'wine_get_version')<>nil;
end;


// The bytes of hexadecimal string aHex
function HexBytes(const aHex: String): TBytes;

var
  lI: Integer;

begin
  Result:=nil;
  SetLength(Result,Length(aHex) div 2);
  for lI:=0 to Length(Result)-1 do
    Result[lI]:=StrToInt('$'+Copy(aHex,2*lI+1,2));
end;


// aBytes as lowercase hexadecimal
function BytesHex(const aBytes: TBytes): String;

var
  lI: Integer;

begin
  Result:='';
  for lI:=0 to Length(aBytes)-1 do
    Result:=Result+LowerCase(IntToHex(aBytes[lI],2));
end;


// The bytes of string aText
function TextBytes(const aText: AnsiString): TBytes;

begin
  Result:=nil;
  SetLength(Result,Length(aText));
  if Length(aText)>0 then
    Move(aText[1],Result[0],Length(aText));
end;


procedure TTestBCrypt.CheckLayout(const aName: String; aActual, aExpected: PtrUInt);

begin
  if aActual<>aExpected then
    FLayoutErrors:=FLayoutErrors+Format(' %s is %d, bcrypt.h has %d;',[aName,aActual,aExpected]);
end;


procedure TTestBCrypt.CheckStatus(aStatus: NTSTATUS; const aMessage: String);

begin
  AssertTrue(aMessage+' returned $'+IntToHex(LongWord(aStatus),8),aStatus=STATUS_SUCCESS);
end;


function TTestBCrypt.GetULongProperty(aObject: BCRYPT_HANDLE; aName: LPCWSTR): ULONG;

var
  lSize: ULONG;

begin
  Result:=0;
  lSize:=0;
  CheckStatus(BCryptGetProperty(aObject,aName,@Result,SizeOf(Result),@lSize,0),'BCryptGetProperty');
end;


function TTestBCrypt.OpenProvider(aAlgId: PWideChar; aFlags: ULONG): BCRYPT_ALG_HANDLE;

begin
  Result:=nil;
  CheckStatus(BCryptOpenAlgorithmProvider(@Result,aAlgId,nil,aFlags),'BCryptOpenAlgorithmProvider('+String(WideString(aAlgId))+')');
end;


procedure TTestBCrypt.SetChainingMode(aAlg: BCRYPT_ALG_HANDLE; aMode: PWideChar);

begin
  CheckStatus(BCryptSetProperty(aAlg,BCRYPT_CHAINING_MODE,PUCHAR(aMode),(StrLen(aMode)+1)*SizeOf(WideChar),0),
    'BCryptSetProperty(ChainingMode)');
end;


function TTestBCrypt.Hash(aAlgId: PWideChar; const aKey, aData: TBytes): TBytes;

var
  lAlg: BCRYPT_ALG_HANDLE;
  lHash: BCRYPT_HASH_HANDLE;
  lFlags: ULONG;
  lObject: TBytes;

begin
  Result:=nil;
  lFlags:=0;
  if Length(aKey)>0 then
    lFlags:=BCRYPT_ALG_HANDLE_HMAC_FLAG;
  lAlg:=OpenProvider(aAlgId,lFlags);
  try
    lObject:=nil;
    SetLength(lObject,GetULongProperty(lAlg,BCRYPT_OBJECT_LENGTH));
    SetLength(Result,GetULongProperty(lAlg,BCRYPT_HASH_LENGTH));
    lHash:=nil;
    CheckStatus(BCryptCreateHash(lAlg,@lHash,PUCHAR(lObject),Length(lObject),PUCHAR(aKey),Length(aKey),0),'BCryptCreateHash');
    try
      CheckStatus(BCryptHashData(lHash,PUCHAR(aData),Length(aData),0),'BCryptHashData');
      CheckStatus(BCryptFinishHash(lHash,PUCHAR(Result),Length(Result),0),'BCryptFinishHash');
    finally
      BCryptDestroyHash(lHash);
    end;
  finally
    BCryptCloseAlgorithmProvider(lAlg,0);
  end;
end;


procedure TTestBCrypt.TestLayout;

begin
  FLayoutErrors:='';
  {$i tbcryptlayout.inc}
  AssertEquals('Record sizes and field offsets that differ from bcrypt.h','',FLayoutErrors);
end;


procedure TTestBCrypt.TestRandom;

var
  lAlg: BCRYPT_ALG_HANDLE;
  lA, lB: array[0..31] of Byte;

begin
  lAlg:=OpenProvider(BCRYPT_RNG_ALGORITHM,0);
  try
    FillChar(lA,SizeOf(lA),0);
    FillChar(lB,SizeOf(lB),0);
    CheckStatus(BCryptGenRandom(lAlg,@lA[0],SizeOf(lA),0),'BCryptGenRandom');
    CheckStatus(BCryptGenRandom(lAlg,@lB[0],SizeOf(lB),0),'BCryptGenRandom');
    AssertFalse('Two random buffers differ',CompareMem(@lA[0],@lB[0],SizeOf(lA)));
  finally
    BCryptCloseAlgorithmProvider(lAlg,0);
  end;
  FillChar(lA,SizeOf(lA),0);
  AssertTrue('BCryptGenRandom with the system preferred RNG',
    BCRYPT_SUCCESS(BCryptGenRandom(nil,@lA[0],SizeOf(lA),BCRYPT_USE_SYSTEM_PREFERRED_RNG)));
  AssertFalse('System preferred RNG gives other bytes',CompareMem(@lA[0],@lB[0],SizeOf(lA)));
end;


procedure TTestBCrypt.TestHash;

begin
  AssertEquals('SHA-256 of abc','ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad',
    BytesHex(Hash(BCRYPT_SHA256_ALGORITHM,nil,TextBytes('abc'))));
  AssertEquals('HMAC-SHA256 RFC 4231 test case 2','5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843',
    BytesHex(Hash(BCRYPT_SHA256_ALGORITHM,TextBytes('Jefe'),TextBytes('what do ya want for nothing?'))));
end;


procedure TTestBCrypt.TestAESCBC;

var
  lAlg: BCRYPT_ALG_HANDLE;
  lKey: BCRYPT_KEY_HANDLE;
  lKeyObject, lSecret, lIV, lPlain, lCipher, lBack: TBytes;
  lSize: ULONG;

begin
  lAlg:=OpenProvider(BCRYPT_AES_ALGORITHM,0);
  try
    SetChainingMode(lAlg,BCRYPT_CHAIN_MODE_CBC);
    AssertEquals('AES block length',16,GetULongProperty(lAlg,BCRYPT_BLOCK_LENGTH));
    lKeyObject:=nil;
    SetLength(lKeyObject,GetULongProperty(lAlg,BCRYPT_OBJECT_LENGTH));
    lSecret:=HexBytes('2b7e151628aed2a6abf7158809cf4f3c');
    lKey:=nil;
    CheckStatus(BCryptGenerateSymmetricKey(lAlg,@lKey,PUCHAR(lKeyObject),Length(lKeyObject),
      PUCHAR(lSecret),Length(lSecret),0),'BCryptGenerateSymmetricKey');
    try
      lPlain:=HexBytes('6bc1bee22e409f96e93d7e117393172a');
      lIV:=HexBytes('000102030405060708090a0b0c0d0e0f');
      lCipher:=nil;
      SetLength(lCipher,16);
      lSize:=0;
      CheckStatus(BCryptEncrypt(lKey,PUCHAR(lPlain),Length(lPlain),nil,PUCHAR(lIV),Length(lIV),
        PUCHAR(lCipher),Length(lCipher),@lSize,0),'BCryptEncrypt CBC');
      AssertEquals('AES-128-CBC ciphertext','7649abac8119b246cee98e9b12e9197d',BytesHex(lCipher));
      lIV:=HexBytes('000102030405060708090a0b0c0d0e0f');
      lBack:=nil;
      SetLength(lBack,16);
      CheckStatus(BCryptDecrypt(lKey,PUCHAR(lCipher),Length(lCipher),nil,PUCHAR(lIV),Length(lIV),
        PUCHAR(lBack),Length(lBack),@lSize,0),'BCryptDecrypt CBC');
      AssertEquals('AES-128-CBC decrypts to the plaintext',BytesHex(lPlain),BytesHex(lBack));
    finally
      BCryptDestroyKey(lKey);
    end;
  finally
    BCryptCloseAlgorithmProvider(lAlg,0);
  end;
end;


procedure TTestBCrypt.TestAESGCM;

var
  lAlg: BCRYPT_ALG_HANDLE;
  lKey: BCRYPT_KEY_HANDLE;
  lInfo: BCRYPT_AUTHENTICATED_CIPHER_MODE_INFO;
  lSecret, lNonce, lTag, lPlain, lCipher, lBack: TBytes;
  lSize: ULONG;

begin
  lAlg:=OpenProvider(BCRYPT_AES_ALGORITHM,0);
  try
    SetChainingMode(lAlg,BCRYPT_CHAIN_MODE_GCM);
    lSecret:=HexBytes('00000000000000000000000000000000');
    lKey:=nil;
    CheckStatus(BCryptGenerateSymmetricKey(lAlg,@lKey,nil,0,PUCHAR(lSecret),Length(lSecret),0),
      'BCryptGenerateSymmetricKey GCM');
    try
      lNonce:=HexBytes('000000000000000000000000');
      lPlain:=HexBytes('00000000000000000000000000000000');
      lTag:=nil;
      SetLength(lTag,16);
      lCipher:=nil;
      SetLength(lCipher,16);
      BCRYPT_INIT_AUTH_MODE_INFO(lInfo);
      AssertEquals('BCRYPT_INIT_AUTH_MODE_INFO sets cbSize',SizeOf(BCRYPT_AUTHENTICATED_CIPHER_MODE_INFO),lInfo.cbSize);
      lInfo.pbNonce:=PUCHAR(lNonce);
      lInfo.cbNonce:=Length(lNonce);
      lInfo.pbTag:=PUCHAR(lTag);
      lInfo.cbTag:=Length(lTag);
      lSize:=0;
      CheckStatus(BCryptEncrypt(lKey,PUCHAR(lPlain),Length(lPlain),@lInfo,nil,0,
        PUCHAR(lCipher),Length(lCipher),@lSize,0),'BCryptEncrypt GCM');
      AssertEquals('AES-128-GCM ciphertext','0388dace60b6a392f328c2b971b2fe78',BytesHex(lCipher));
      AssertEquals('AES-128-GCM tag','ab6e47d42cec13bdf53a67b21257bddf',BytesHex(lTag));
      lTag[0]:=lTag[0] xor 1;
      lBack:=nil;
      SetLength(lBack,16);
      AssertTrue('Changed GCM tag gives STATUS_AUTH_TAG_MISMATCH',
        BCryptDecrypt(lKey,PUCHAR(lCipher),Length(lCipher),@lInfo,nil,0,PUCHAR(lBack),Length(lBack),@lSize,0)
          =STATUS_AUTH_TAG_MISMATCH);
    finally
      BCryptDestroyKey(lKey);
    end;
  finally
    BCryptCloseAlgorithmProvider(lAlg,0);
  end;
end;


procedure TTestBCrypt.TestPBKDF2;

var
  lAlg: BCRYPT_ALG_HANDLE;
  lPassword, lSalt, lKey: TBytes;

begin
  lAlg:=OpenProvider(BCRYPT_SHA256_ALGORITHM,BCRYPT_ALG_HANDLE_HMAC_FLAG);
  try
    lPassword:=TextBytes('password');
    lSalt:=TextBytes('salt');
    lKey:=nil;
    SetLength(lKey,32);
    CheckStatus(BCryptDeriveKeyPBKDF2(lAlg,PUCHAR(lPassword),Length(lPassword),PUCHAR(lSalt),Length(lSalt),1,
      PUCHAR(lKey),Length(lKey),0),'BCryptDeriveKeyPBKDF2');
    AssertEquals('PBKDF2-HMAC-SHA256 key','120fb6cffcf8b32c43e7225256c4f837a86548c92ccc35480805987cb70be17b',BytesHex(lKey));
  finally
    BCryptCloseAlgorithmProvider(lAlg,0);
  end;
end;


procedure TTestBCrypt.TestECDSA;

var
  lAlg: BCRYPT_ALG_HANDLE;
  lKey: BCRYPT_KEY_HANDLE;
  lHash, lSig, lBlob: TBytes;
  lSize: ULONG;

begin
  lAlg:=OpenProvider(BCRYPT_ECDSA_P256_ALGORITHM,0);
  try
    lKey:=nil;
    CheckStatus(BCryptGenerateKeyPair(lAlg,@lKey,256,0),'BCryptGenerateKeyPair');
    try
      CheckStatus(BCryptFinalizeKeyPair(lKey,0),'BCryptFinalizeKeyPair');
      lSize:=0;
      CheckStatus(BCryptExportKey(lKey,nil,BCRYPT_ECCPUBLIC_BLOB,nil,0,@lSize,0),'BCryptExportKey size');
      AssertEquals('ECC public blob size',SizeOf(BCRYPT_ECCKEY_BLOB)+64,lSize);
      lBlob:=nil;
      SetLength(lBlob,lSize);
      CheckStatus(BCryptExportKey(lKey,nil,BCRYPT_ECCPUBLIC_BLOB,PUCHAR(lBlob),Length(lBlob),@lSize,0),'BCryptExportKey');
      AssertEquals('ECC public blob magic',BCRYPT_ECDSA_PUBLIC_P256_MAGIC,PBCRYPT_ECCKEY_BLOB(lBlob)^.dwMagic);
      AssertEquals('ECC public blob key size',32,PBCRYPT_ECCKEY_BLOB(lBlob)^.cbKey);
      lHash:=Hash(BCRYPT_SHA256_ALGORITHM,nil,TextBytes('abc'));
      lSig:=nil;
      SetLength(lSig,64);
      CheckStatus(BCryptSignHash(lKey,nil,PUCHAR(lHash),Length(lHash),PUCHAR(lSig),Length(lSig),@lSize,0),'BCryptSignHash');
      AssertEquals('ECDSA P-256 signature size',64,lSize);
      AssertTrue('Signature verifies',
        BCryptVerifySignature(lKey,nil,PUCHAR(lHash),Length(lHash),PUCHAR(lSig),Length(lSig),0)=STATUS_SUCCESS);
      lSig[10]:=lSig[10] xor $FF;
      AssertTrue('Changed signature gives STATUS_INVALID_SIGNATURE',
        BCryptVerifySignature(lKey,nil,PUCHAR(lHash),Length(lHash),PUCHAR(lSig),Length(lSig),0)=STATUS_INVALID_SIGNATURE);
    finally
      BCryptDestroyKey(lKey);
    end;
  finally
    BCryptCloseAlgorithmProvider(lAlg,0);
  end;
end;


procedure TTestBCrypt.TestEnumAndStatus;

var
  lCount: ULONG;
  lI: Integer;
  lList: PBCRYPT_ALGORITHM_IDENTIFIER;
  lFound: Boolean;
  lAlg: BCRYPT_ALG_HANDLE;
  lStatus: NTSTATUS;
  lFIPS: ByteBool;

begin
  lCount:=0;
  lList:=nil;
  CheckStatus(BCryptEnumAlgorithms(BCRYPT_HASH_OPERATION,@lCount,@lList,0),'BCryptEnumAlgorithms');
  try
    lFound:=False;
    for lI:=0 to Integer(lCount)-1 do
      if WideString(lList[lI].pszName)='SHA256' then
        lFound:=True;
    AssertTrue('SHA256 is among the hash algorithms',lFound);
  finally
    BCryptFreeBuffer(lList);
  end;
  lAlg:=nil;
  lStatus:=BCryptOpenAlgorithmProvider(@lAlg,'NoSuchAlgorithm',nil,0);
  if not RunningOnWine then
    AssertTrue('Unknown algorithm gives STATUS_NOT_FOUND, got $'+IntToHex(LongWord(lStatus),8),lStatus=STATUS_NOT_FOUND);
  AssertFalse('BCRYPT_SUCCESS of an unknown algorithm',BCRYPT_SUCCESS(lStatus));
  lFIPS:=False;
  CheckStatus(BCryptGetFipsAlgorithmMode(@lFIPS),'BCryptGetFipsAlgorithmMode');
end;


initialization
  RegisterTest(TTestBCrypt);
end.
