{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TTLSKeyExchange: X25519MLKEM768 shares, secrets and malformed input, Respond for every group.
}
unit utlskeyexchange;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpx25519, fpmlkem, FpTls.Consts, FpTls.Types, FpTls.KeyExchange;

type

  { TTestTLSKeyExchange }

  TTestTLSKeyExchange = class(TTestCase)
  private
    FRandomCounter: Integer;
    FClient: TTLSKeyExchange;
    FServer: TTLSKeyExchange;
    procedure CountingRandom(aBuffer: PByte; aCount: Integer);
    procedure ExpectRespondAlert(const aShare: TBytes; const aMessage: String);
    procedure ExpectSecretAlert(const aShare: TBytes; aAlert: Byte; const aMessage: String);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestGroupCode;
    procedure TestHybridShareSizes;
    procedure TestHybridSecretLayout;
    procedure TestHybridImplicitRejection;
    procedure TestHybridClientShareSize;
    procedure TestHybridServerShareSize;
    procedure TestHybridModulus;
    procedure TestHybridZeroX25519;
    procedure TestRespondEachGroup;
    procedure TestRespondClears;
    procedure TestClearWipesHybridKey;
  end;

implementation

const
  ClientSize = MLKem768EncapsKeySize+X25519KeySize;
  ServerSize = MLKem768CiphertextSize+X25519KeySize;


// Bytes aOffset..aOffset+aCount-1 of aBytes.
function Part(const aBytes: TBytes; aOffset, aCount: Integer): TBytes;

begin
  Result:=nil;
  SetLength(Result,aCount);
  Move(aBytes[aOffset],Result[0],aCount);
end;


// Lowercase hexadecimal form of aBytes.
function Hex(const aBytes: TBytes): String;

var
  I: Integer;

begin
  Result:='';
  for I:=0 to Length(aBytes)-1 do
    Result:=Result+LowerCase(HexStr(aBytes[I],2));
end;


procedure TTestTLSKeyExchange.CountingRandom(aBuffer: PByte; aCount: Integer);

var
  I: Integer;

begin
  for I:=0 to aCount-1 do
    begin
    aBuffer[I]:=Byte(FRandomCounter*7+13);
    Inc(FRandomCounter);
    end;
end;




procedure TTestTLSKeyExchange.ExpectRespondAlert(const aShare: TBytes; const aMessage: String);

var
  lSecret: TBytes;

begin
  try
    FServer.Respond(tgX25519MLKEM768,aShare,@CountingRandom,lSecret);
    Fail(aMessage+': no error');
  except
    on E: ETLSError do
      AssertEquals(aMessage+': illegal_parameter',TLSAlertIllegalParameter,E.Alert);
  end;
  AssertFalse(aMessage+': server key wiped',FServer.Active);
end;


procedure TTestTLSKeyExchange.ExpectSecretAlert(const aShare: TBytes; aAlert: Byte; const aMessage: String);

begin
  try
    FClient.SharedSecret(aShare);
    Fail(aMessage+': no error');
  except
    on E: ETLSError do
      AssertEquals(aMessage+': alert',aAlert,E.Alert);
  end;
end;


procedure TTestTLSKeyExchange.SetUp;

begin
  FRandomCounter:=0;
  FClient:=Default(TTLSKeyExchange);
  FServer:=Default(TTLSKeyExchange);
end;


procedure TTestTLSKeyExchange.TearDown;

begin
  FClient.Clear;
  FServer.Clear;
end;


procedure TTestTLSKeyExchange.TestGroupCode;

var
  lGroup: TTLSGroup;

begin
  AssertEquals('Code point of X25519MLKEM768',$11EC,TLSGroupCode(tgX25519MLKEM768));
  AssertEquals('Constant of X25519MLKEM768',$11EC,TLSGroupX25519MLKEM768);
  AssertTrue('Code point $11EC known',TLSGroupFromCode($11EC,lGroup));
  AssertTrue('Code point $11EC is X25519MLKEM768',lGroup=tgX25519MLKEM768);
  AssertFalse('SecP256r1MLKEM768 ($11EB) unknown',TLSGroupFromCode($11EB,lGroup));
  AssertFalse('MLKEM768 ($0201) unknown',TLSGroupFromCode($0201,lGroup));
end;


procedure TTestTLSKeyExchange.TestHybridShareSizes;

var
  lClientShare, lServerShare, lServerSecret, lClientSecret: TBytes;

begin
  lClientShare:=FClient.Generate(tgX25519MLKEM768,@CountingRandom);
  AssertEquals('Client share size',1216,Length(lClientShare));
  AssertEquals('Client share constant',1216,TLSHybridClientShareSize);
  AssertTrue('Client active',FClient.Active);
  AssertTrue('Client group',FClient.Group=tgX25519MLKEM768);
  AssertEquals('PublicShare is the generated share',Hex(lClientShare),Hex(FClient.PublicShare));
  lServerShare:=FServer.Respond(tgX25519MLKEM768,lClientShare,@CountingRandom,lServerSecret);
  AssertEquals('Server share size',1120,Length(lServerShare));
  AssertEquals('Server share constant',1120,TLSHybridServerShareSize);
  AssertEquals('Server secret size',64,Length(lServerSecret));
  lClientSecret:=FClient.SharedSecret(lServerShare);
  AssertEquals('Client and server secrets equal',Hex(lServerSecret),Hex(lClientSecret));
end;


procedure TTestTLSKeyExchange.TestHybridSecretLayout;

var
  lClientShare, lServerShare, lServerSecret, lClientSecret, lEncapsKey, lDecapsKey, lCiphertext,
    lMLKemBytes: TBytes;
  lD, lZ, lM: TMLKemSeed;
  lClientPrivate, lServerPrivate, lClientPublic, lServerPublic, lX25519: TX25519Key;
  lMLKem: TMLKemSharedSecret;

begin
  lClientShare:=FClient.Generate(tgX25519MLKEM768,@CountingRandom);
  lServerShare:=FServer.Respond(tgX25519MLKEM768,lClientShare,@CountingRandom,lServerSecret);
  lClientSecret:=FClient.SharedSecret(lServerShare);
  FRandomCounter:=0;
  CountingRandom(@lD[0],32);
  CountingRandom(@lZ[0],32);
  CountingRandom(@lClientPrivate[0],32);
  CountingRandom(@lM[0],32);
  CountingRandom(@lServerPrivate[0],32);
  TMLKem768.KeyPairFromSeed(lD,lZ,lEncapsKey,lDecapsKey);
  TX25519.PublicKey(lClientPrivate,lClientPublic);
  AssertEquals('Client share starts with the encapsulation key',Hex(lEncapsKey),
    Hex(Part(lClientShare,0,MLKem768EncapsKeySize)));
  AssertEquals('Client share ends with the x25519 public key',Hex(TX25519.KeyToBytes(lClientPublic)),
    Hex(Part(lClientShare,MLKem768EncapsKeySize,32)));
  TMLKem768.EncapsulateWithSeed(lEncapsKey,lM,lCiphertext,lMLKem);
  TX25519.PublicKey(lServerPrivate,lServerPublic);
  AssertEquals('Server share starts with the ciphertext',Hex(lCiphertext),
    Hex(Part(lServerShare,0,MLKem768CiphertextSize)));
  AssertEquals('Server share ends with the x25519 public key',Hex(TX25519.KeyToBytes(lServerPublic)),
    Hex(Part(lServerShare,MLKem768CiphertextSize,32)));
  AssertTrue('x25519 secret',TX25519.SharedSecret(lServerPrivate,lClientPublic,lX25519));
  lMLKemBytes:=nil;
  SetLength(lMLKemBytes,32);
  Move(lMLKem[0],lMLKemBytes[0],32);
  AssertEquals('Secret starts with the ML-KEM secret',Hex(lMLKemBytes),Hex(Part(lServerSecret,0,32)));
  AssertEquals('Secret ends with the x25519 secret',Hex(TX25519.KeyToBytes(lX25519)),Hex(Part(lServerSecret,32,32)));
  AssertEquals('Client secret has the same layout',Hex(lServerSecret),Hex(lClientSecret));
end;


procedure TTestTLSKeyExchange.TestHybridImplicitRejection;

var
  lClientShare, lServerShare, lServerSecret, lClientSecret: TBytes;

begin
  lClientShare:=FClient.Generate(tgX25519MLKEM768,@CountingRandom);
  lServerShare:=FServer.Respond(tgX25519MLKEM768,lClientShare,@CountingRandom,lServerSecret);
  lServerShare[100]:=lServerShare[100] xor 1;
  lClientSecret:=FClient.SharedSecret(lServerShare);
  AssertEquals('Changed ciphertext still gives 64 bytes',64,Length(lClientSecret));
  AssertFalse('Changed ciphertext gives another ML-KEM secret',
    Hex(Part(lServerSecret,0,32))=Hex(Part(lClientSecret,0,32)));
  AssertEquals('x25519 part unaffected',Hex(Part(lServerSecret,32,32)),Hex(Part(lClientSecret,32,32)));
end;


procedure TTestTLSKeyExchange.TestHybridClientShareSize;

var
  lShare: TBytes;

begin
  lShare:=FClient.Generate(tgX25519MLKEM768,@CountingRandom);
  ExpectRespondAlert(nil,'Empty client share');
  ExpectRespondAlert(Part(lShare,0,ClientSize-1),'Client share of 1215 bytes');
  ExpectRespondAlert(Part(lShare,0,MLKem768EncapsKeySize),'Client share without x25519 part');
  ExpectRespondAlert(Part(FClient.Generate(tgX25519,@CountingRandom),0,32),'x25519 share for X25519MLKEM768');
  SetLength(lShare,ClientSize+1);
  ExpectRespondAlert(lShare,'Client share of 1217 bytes');
end;


procedure TTestTLSKeyExchange.TestHybridServerShareSize;

var
  lServerShare, lSecret: TBytes;

begin
  lServerShare:=FServer.Respond(tgX25519MLKEM768,FClient.Generate(tgX25519MLKEM768,@CountingRandom),
    @CountingRandom,lSecret);
  ExpectSecretAlert(nil,TLSAlertIllegalParameter,'Empty server share');
  ExpectSecretAlert(Part(lServerShare,0,ServerSize-1),TLSAlertIllegalParameter,'Server share of 1119 bytes');
  ExpectSecretAlert(Part(lServerShare,0,MLKem768CiphertextSize),TLSAlertIllegalParameter,
    'Server share without x25519 part');
  SetLength(lServerShare,ServerSize+1);
  ExpectSecretAlert(lServerShare,TLSAlertIllegalParameter,'Server share of 1121 bytes');
end;


procedure TTestTLSKeyExchange.TestHybridModulus;

var
  lShare, lSecret: TBytes;

begin
  lShare:=FClient.Generate(tgX25519MLKEM768,@CountingRandom);
  lShare[0]:=$01;
  lShare[1]:=(lShare[1] and $F0) or $0D;
  ExpectRespondAlert(lShare,'First coefficient equal to q');
  lShare:=FClient.Generate(tgX25519MLKEM768,@CountingRandom);
  lShare[1150]:=lShare[1150] or $F0;
  lShare[1151]:=$FF;
  ExpectRespondAlert(lShare,'Last coefficient equal to 4095');
  lShare:=FClient.Generate(tgX25519MLKEM768,@CountingRandom);
  lShare[0]:=$00;
  lShare[1]:=(lShare[1] and $F0) or $0D;
  lShare:=FServer.Respond(tgX25519MLKEM768,lShare,@CountingRandom,lSecret);
  AssertEquals('First coefficient q-1 accepted',ServerSize,Length(lShare));
end;


procedure TTestTLSKeyExchange.TestHybridZeroX25519;

var
  lShare, lServerShare, lSecret: TBytes;

begin
  lShare:=FClient.Generate(tgX25519MLKEM768,@CountingRandom);
  FillChar(lShare[MLKem768EncapsKeySize],32,0);
  ExpectRespondAlert(lShare,'Client share with an all-zero x25519 part');
  lShare:=FClient.Generate(tgX25519MLKEM768,@CountingRandom);
  lServerShare:=FServer.Respond(tgX25519MLKEM768,lShare,@CountingRandom,lSecret);
  FillChar(lServerShare[MLKem768CiphertextSize],32,0);
  ExpectSecretAlert(lServerShare,TLSAlertIllegalParameter,'Server share with an all-zero x25519 part');
end;


procedure TTestTLSKeyExchange.TestRespondEachGroup;

var
  G: TTLSGroup;
  lServerShare, lServerSecret, lClientSecret: TBytes;

begin
  for G in TTLSGroup do
    begin
    lServerShare:=FServer.Respond(G,FClient.Generate(G,@CountingRandom),@CountingRandom,lServerSecret);
    lClientSecret:=FClient.SharedSecret(lServerShare);
    AssertTrue('Secret for group '+IntToStr(TLSGroupCode(G)),Length(lServerSecret)>=32);
    AssertEquals('Equal secrets for group '+IntToStr(TLSGroupCode(G)),Hex(lServerSecret),Hex(lClientSecret));
    end;
end;


procedure TTestTLSKeyExchange.TestRespondClears;

var
  G: TTLSGroup;
  lSecret: TBytes;

begin
  for G in TTLSGroup do
    begin
    FServer.Respond(G,FClient.Generate(G,@CountingRandom),@CountingRandom,lSecret);
    AssertFalse('Server inactive after Respond for group '+IntToStr(TLSGroupCode(G)),FServer.Active);
    AssertEquals('No public share kept for group '+IntToStr(TLSGroupCode(G)),0,Length(FServer.PublicShare));
    end;
end;


procedure TTestTLSKeyExchange.TestClearWipesHybridKey;

var
  lServerShare, lSecret: TBytes;

begin
  lServerShare:=FServer.Respond(tgX25519MLKEM768,FClient.Generate(tgX25519MLKEM768,@CountingRandom),
    @CountingRandom,lSecret);
  FClient.Clear;
  AssertFalse('Client inactive after Clear',FClient.Active);
  ExpectSecretAlert(lServerShare,TLSAlertInternalError,'SharedSecret after Clear');
end;


initialization
  RegisterTest(TTestTLSKeyExchange);
end.
