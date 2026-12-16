unit utestx25519;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, fpx25519;

type

  { TTestX25519 }

  TTestX25519 = class(TTestCase)
  protected
    // Key from 64 hex digits
    function Key(const aHex: String): TX25519Key;
    // Lower case hex of aKey
    function Hex(const aKey: TX25519Key): String;
  published
    procedure TestRFC7748Vector1;
    procedure TestRFC7748Vector2;
    procedure TestRFC7748Iterations;
    procedure TestRFC7748DiffieHellman;
    procedure TestRFC8448KeyShare;
    procedure TestHighBitIgnored;
    procedure TestNonCanonicalPoint;
    procedure TestSmallOrderPoints;
    procedure TestGenerateKeyPair;
    procedure TestGenerateKeyPairNoSecureRandom;
    procedure TestKeyBytes;
  end;

implementation

const
  AlicePrivate = '77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a';
  AlicePublic = '8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a';
  BobPrivate = '5dab087e624a8a4b79e17f8b83800ee66f3bb1292618b6fd1c2f8b27ff88e0eb';
  BobPublic = 'de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f';
  AliceBobShared = '4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742';
  Vector1Scalar = 'a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4';
  Vector1Point = 'e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c';
  Vector1Result = 'c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552';


function TTestX25519.Key(const aHex: String): TX25519Key;

begin
  AssertTrue('Test key has 32 bytes',TX25519.KeyFromBytes(HexStrToBytes(aHex),Result));
end;


function TTestX25519.Hex(const aKey: TX25519Key): String;

begin
  Result:=LowerCase(BytesToHexStr(TX25519.KeyToBytes(aKey)));
end;


procedure TTestX25519.TestRFC7748Vector1;

var
  lResult: TX25519Key;

begin
  TX25519.ScalarMult(Key(Vector1Scalar),Key(Vector1Point),lResult);
  AssertEquals('RFC 7748 section 5.2 vector 1',Vector1Result,Hex(lResult));
end;


procedure TTestX25519.TestRFC7748Vector2;

var
  lResult: TX25519Key;

begin
  TX25519.ScalarMult(Key('4b66e9d4d1b4673c5ad22691957d6af5c11b6421e0ea01d42ca4169e7918ba0d'),
    Key('e5210f12786811d3f4b7959d0538ae2c31dbe7106fc03c3efc4cd549c715a493'),lResult);
  AssertEquals('RFC 7748 section 5.2 vector 2',
    '95cbde9476e8907d7aade45cb4b873f88b595a68799fa152e6f8f7647aac7957',Hex(lResult));
end;


procedure TTestX25519.TestRFC7748Iterations;

var
  I: Integer;
  lK, lU, lNext: TX25519Key;

begin
  FillChar(lK,SizeOf(lK),0);
  lK[0]:=9;
  lU:=lK;
  for I:=1 to 1000 do
    begin
    TX25519.ScalarMult(lK,lU,lNext);
    lU:=lK;
    lK:=lNext;
    if I=1 then
      AssertEquals('After one iteration','422c8e7a6227d7bca1350b3e2bb7279f7897b87bb6854b783c60e80311ae3079',Hex(lK));
    end;
  AssertEquals('After 1000 iterations','684cf59ba83309552800ef566f2f4d3c1c3887c49360e3875f2eb94d99532c51',Hex(lK));
end;


procedure TTestX25519.TestRFC7748DiffieHellman;

var
  lPublic, lSecret1, lSecret2: TX25519Key;

begin
  TX25519.PublicKey(Key(AlicePrivate),lPublic);
  AssertEquals('Alice public key',AlicePublic,Hex(lPublic));
  TX25519.PublicKey(Key(BobPrivate),lPublic);
  AssertEquals('Bob public key',BobPublic,Hex(lPublic));
  AssertTrue('Alice computes the shared secret',TX25519.SharedSecret(Key(AlicePrivate),Key(BobPublic),lSecret1));
  AssertTrue('Bob computes the shared secret',TX25519.SharedSecret(Key(BobPrivate),Key(AlicePublic),lSecret2));
  AssertEquals('Shared secret of Alice',AliceBobShared,Hex(lSecret1));
  AssertEquals('Shared secret of Bob',AliceBobShared,Hex(lSecret2));
end;


procedure TTestX25519.TestRFC8448KeyShare;

var
  lPublic, lSecret: TX25519Key;

begin
  TX25519.PublicKey(Key('b1580eeadf6dd589b8ef4f2d5652578cc810e9980191ec8d058308cea216a21e'),lPublic);
  AssertEquals('RFC 8448 server key share','c9828876112095fe66762bdbf7c672e156d6cc253b833df1dd69b1b04e751f0f',Hex(lPublic));
  TX25519.PublicKey(Key('49af42ba7f7994852d713ef2784bcbcaa7911de26adc5642cb634540e7ea5005'),lPublic);
  AssertEquals('RFC 8448 client key share','99381de560e4bd43d23d8e435a7dbafeb3c06e51c13cae4d5413691e529aaf2c',Hex(lPublic));
  AssertTrue('RFC 8448 shared secret is accepted',
    TX25519.SharedSecret(Key('b1580eeadf6dd589b8ef4f2d5652578cc810e9980191ec8d058308cea216a21e'),lPublic,lSecret));
  AssertEquals('RFC 8448 shared secret','8bd4054fb55b9d63fdfbacf9f04b9f0d35e6d63f537563efd46272900f89492d',Hex(lSecret));
end;


procedure TTestX25519.TestHighBitIgnored;

var
  lPoint: TX25519Key;
  lResult: TX25519Key;

begin
  lPoint:=Key(Vector1Point);
  lPoint[31]:=lPoint[31] or $80;
  TX25519.ScalarMult(Key(Vector1Scalar),lPoint,lResult);
  AssertEquals('Bit 255 of the u-coordinate is ignored',Vector1Result,Hex(lResult));
end;


procedure TTestX25519.TestNonCanonicalPoint;

var
  lResult: TX25519Key;

begin
  TX25519.ScalarMult(Key(AlicePrivate),Key('f6ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f'),lResult);
  AssertEquals('u = p+9 gives the same result as u = 9',AlicePublic,Hex(lResult));
end;


procedure TTestX25519.TestSmallOrderPoints;

var
  lPoint, lSecret: TX25519Key;

begin
  FillChar(lPoint,SizeOf(lPoint),0);
  AssertFalse('u = 0 is rejected',TX25519.SharedSecret(Key(AlicePrivate),lPoint,lSecret));
  AssertEquals('All-zero secret for u = 0',StringOfChar('0',64),Hex(lSecret));
  lPoint[0]:=1;
  AssertFalse('u = 1 is rejected',TX25519.SharedSecret(Key(AlicePrivate),lPoint,lSecret));
  AssertFalse('Point of order 8 is rejected',TX25519.SharedSecret(Key(AlicePrivate),
    Key('e0eb7a7c3b41b8ae1656e3faf19fc46ada098deb9c32b1fd866205165f49b800'),lSecret));
  AssertFalse('u = p (zero, non-canonical) is rejected',TX25519.SharedSecret(Key(AlicePrivate),
    Key('edffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f'),lSecret));
end;


procedure TTestX25519.TestGenerateKeyPair;

var
  lPrivate1, lPublic1, lPrivate2, lPublic2, lSecret1, lSecret2, lCheck: TX25519Key;

begin
  if not CryptoRandomBytesAvailable then
    Ignore('no secure random source on this target');
  TX25519.GenerateKeyPair(lPrivate1,lPublic1);
  TX25519.GenerateKeyPair(lPrivate2,lPublic2);
  AssertFalse('Two key pairs differ',CompareMem(@lPrivate1,@lPrivate2,X25519KeySize));
  TX25519.PublicKey(lPrivate1,lCheck);
  AssertEquals('Public key matches the private key',Hex(lCheck),Hex(lPublic1));
  AssertTrue('First party accepts the peer key',TX25519.SharedSecret(lPrivate1,lPublic2,lSecret1));
  AssertTrue('Second party accepts the peer key',TX25519.SharedSecret(lPrivate2,lPublic1,lSecret2));
  AssertEquals('Both parties compute the same secret',Hex(lSecret1),Hex(lSecret2));
end;


procedure TTestX25519.TestGenerateKeyPairNoSecureRandom;

var
  lSaved: TGetRandomBytes;
  lPrivate, lPublic: TX25519Key;

begin
  lSaved:=GetRandomBytes;
  try
    GetRandomBytes:=@InsecureRandomBytes;
    try
      TX25519.GenerateKeyPair(lPrivate,lPublic);
      Fail('Key generation with an insecure source raises EHashUtil');
    except
      on E: EHashUtil do ;
    end;
  finally
    GetRandomBytes:=lSaved;
  end;
end;


procedure TTestX25519.TestKeyBytes;

var
  lKey: TX25519Key;

begin
  AssertTrue('32 bytes are accepted',TX25519.KeyFromBytes(HexStrToBytes(AlicePublic),lKey));
  AssertEquals('Round trip',AlicePublic,LowerCase(BytesToHexStr(TX25519.KeyToBytes(lKey))));
  AssertFalse('31 bytes are rejected',TX25519.KeyFromBytes(Copy(HexStrToBytes(AlicePublic),0,31),lKey));
  AssertEquals('Rejected key is all zero',StringOfChar('0',64),Hex(lKey));
  AssertFalse('Empty array is rejected',TX25519.KeyFromBytes(nil,lKey));
end;


initialization
  RegisterTest(TTestX25519);
end.
