unit utesttlskdf;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, fptlskdf;

type

  { TTestTLSKdf }

  TTestTLSKdf = class(TTestCase)
  protected
    // Lower case hex of aBytes
    function Hex(const aBytes: TBytes): String;
  published
    procedure TestHkdfRFC5869Case1;
    procedure TestHkdfRFC5869Case3;
    procedure TestHkdfExpandLengthLimit;
    procedure TestExpandLabelLimits;
    procedure TestExpandLabelSHA384;
    procedure TestRFC8448KeySchedule;
    procedure TestRFC8448ServerFinished;
    procedure TestTranscriptHash;
    procedure TestHashLength;
  end;

implementation

const
  EmptySHA256 = 'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855';
  EmptySHA384 = '38b060a751ac96384cd9327eb1b1e36a21fdb71114be07434c0cc7bf63f6e1da274edebfe76f65fbd51ad2f14898b95b';
  RFC8448EarlySecret = '33ad0a1c607ec03b09e6cd9893680ce210adf300aa1f2660e1b22e10f170f92a';
  RFC8448SharedSecret = '8bd4054fb55b9d63fdfbacf9f04b9f0d35e6d63f537563efd46272900f89492d';
  RFC8448HelloHash = '860c06edc07858ee8e78f0e7428c58edd6b43f2ca3e6e95f02ed063cf0e1cad8';
  RFC8448ServerHandshakeSecret = 'b67b7d690cc16c4e75e54213cb2d37b4e9c912bcded9105d42befd59d391ad38';


function TTestTLSKdf.Hex(const aBytes: TBytes): String;

begin
  Result:=LowerCase(BytesToHexStr(aBytes));
end;


procedure TTestTLSKdf.TestHkdfRFC5869Case1;

var
  lPRK: TBytes;

begin
  lPRK:=TTLS.HkdfExtract(thaSHA256,HexStrToBytes('000102030405060708090a0b0c'),
    HexStrToBytes('0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b'));
  AssertEquals('PRK','077709362c2e32df0ddc3f0dc47bba6390b6c73bb50f9c3122ec844ad7c2b3e5',Hex(lPRK));
  AssertEquals('OKM','3cb25f25faacd57a90434f64d0362f2a2d2d0a90cf1a5a4c5db02d56ecc4c5bf34007208d5b887185865',
    Hex(TTLS.HkdfExpand(thaSHA256,lPRK,HexStrToBytes('f0f1f2f3f4f5f6f7f8f9'),42)));
end;


procedure TTestTLSKdf.TestHkdfRFC5869Case3;

var
  lPRK: TBytes;

begin
  lPRK:=TTLS.HkdfExtract(thaSHA256,nil,HexStrToBytes('0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b'));
  AssertEquals('PRK with empty salt','19ef24a32c717b167f33a91d6f648bdf96596776afdb6377ac434c1c293ccb04',Hex(lPRK));
  AssertEquals('OKM with empty info','8da4e775a563c18f715f802a063c5a31b8a11f5c5ee1879ec3454e5f3c738d2d9d201395faa4b61a96c8',
    Hex(TTLS.HkdfExpand(thaSHA256,lPRK,nil,42)));
  AssertEquals('Zero length output',0,Length(TTLS.HkdfExpand(thaSHA256,lPRK,nil,0)));
end;


procedure TTestTLSKdf.TestHkdfExpandLengthLimit;

var
  lPRK: TBytes;

begin
  lPRK:=HexStrToBytes(RFC8448EarlySecret);
  AssertEquals('Maximum SHA-256 output length',255*32,Length(TTLS.HkdfExpand(thaSHA256,lPRK,nil,255*32)));
  AssertEquals('Maximum SHA-384 output length',255*48,Length(TTLS.HkdfExpand(thaSHA384,lPRK,nil,255*48)));
  try
    TTLS.HkdfExpand(thaSHA256,lPRK,nil,255*32+1);
    Fail('Output longer than 255 blocks raises ETLSKdf');
  except
    on E: ETLSKdf do ;
  end;
  try
    TTLS.HkdfExpand(thaSHA256,lPRK,nil,-1);
    Fail('Negative output length raises ETLSKdf');
  except
    on E: ETLSKdf do ;
  end;
end;


procedure TTestTLSKdf.TestExpandLabelLimits;

var
  lSecret, lContext: TBytes;

begin
  lSecret:=HexStrToBytes(RFC8448EarlySecret);
  AssertEquals('Longest label accepted',16,Length(TTLS.HkdfExpandLabel(thaSHA256,lSecret,StringOfChar('a',249),nil,16)));
  try
    TTLS.HkdfExpandLabel(thaSHA256,lSecret,StringOfChar('a',250),nil,16);
    Fail('Label above 249 bytes raises ETLSKdf');
  except
    on E: ETLSKdf do ;
  end;
  try
    TTLS.HkdfExpandLabel(thaSHA256,lSecret,'',nil,16);
    Fail('Empty label raises ETLSKdf');
  except
    on E: ETLSKdf do ;
  end;
  lContext:=nil;
  SetLength(lContext,256);
  try
    TTLS.HkdfExpandLabel(thaSHA256,lSecret,'key',lContext,16);
    Fail('Context above 255 bytes raises ETLSKdf');
  except
    on E: ETLSKdf do ;
  end;
end;


procedure TTestTLSKdf.TestExpandLabelSHA384;

begin
  AssertEquals('SHA-384 label "key", computed with OpenSSL HKDF-Expand',
    '5b3f5b4a195b1b5045834df3c054d938dddceec519ac9c2258b01b5ee4dd0346',
    Hex(TTLS.HkdfExpandLabel(thaSHA384,
      HexStrToBytes('704b39990779ce1dc548052c7dc39f303570dd13fb39f7acc564680bef80e8dec70ee9a7e1f3e293ef68eceb072a5ade'),
      'key',nil,32)));
end;


procedure TTestTLSKdf.TestRFC8448KeySchedule;

var
  lZero, lEarly, lDerived, lHandshake, lServerHS, lHelloHash: TBytes;

begin
  lZero:=nil;
  SetLength(lZero,32);
  lEarly:=TTLS.HkdfExtract(thaSHA256,nil,lZero);
  AssertEquals('Early secret',RFC8448EarlySecret,Hex(lEarly));
  lDerived:=TTLS.DeriveSecret(thaSHA256,lEarly,'derived',TTLS.Hash(thaSHA256,nil));
  AssertEquals('Derived secret','6f2615a108c702c5678f54fc9dbab69716c076189c48250cebeac3576c3611ba',Hex(lDerived));
  lHandshake:=TTLS.HkdfExtract(thaSHA256,lDerived,HexStrToBytes(RFC8448SharedSecret));
  AssertEquals('Handshake secret','1dc826e93606aa6fdc0aadc12f741b01046aa6b99f691ed221a9f0ca043fbeac',Hex(lHandshake));
  lHelloHash:=HexStrToBytes(RFC8448HelloHash);
  AssertEquals('Client handshake traffic secret','b3eddb126e067f35a780b3abf45e2d8f3b1a950738f52e9600746a0e27a55a21',
    Hex(TTLS.DeriveSecret(thaSHA256,lHandshake,'c hs traffic',lHelloHash)));
  lServerHS:=TTLS.DeriveSecret(thaSHA256,lHandshake,'s hs traffic',lHelloHash);
  AssertEquals('Server handshake traffic secret',RFC8448ServerHandshakeSecret,Hex(lServerHS));
  AssertEquals('Server handshake write key','3fce516009c21727d0f2e4e86ee403bc',
    Hex(TTLS.HkdfExpandLabel(thaSHA256,lServerHS,'key',nil,16)));
  AssertEquals('Server handshake write iv','5d313eb2671276ee13000b30',
    Hex(TTLS.HkdfExpandLabel(thaSHA256,lServerHS,'iv',nil,12)));
end;


procedure TTestTLSKdf.TestRFC8448ServerFinished;

var
  lServerHS: TBytes;

begin
  lServerHS:=HexStrToBytes(RFC8448ServerHandshakeSecret);
  AssertEquals('Server finished key','008d3b66f816ea559f96b537e885c31fc068bf492c652f01f288a1d8cdc19fc8',
    Hex(TTLS.HkdfExpandLabel(thaSHA256,lServerHS,'finished',nil,32)));
  AssertEquals('Server finished verify_data','9b9b141d906337fbd2cbdce71df4deda4ab42c309572cb7fffee5454b78f0718',
    Hex(TTLS.FinishedVerifyData(thaSHA256,lServerHS,
      HexStrToBytes('edb7725fa7a3473b031ec8ef65a2485493900138a2b91291407d7951a06110ed'))));
end;


procedure TTestTLSKdf.TestTranscriptHash;

var
  lTranscript: TTLSTranscriptHash;
  lPart1, lPart2: TBytes;

begin
  lPart1:=TEncoding.ASCII.GetBytes('ClientHello');
  lPart2:=TEncoding.ASCII.GetBytes('ServerHello');
  lTranscript.Init(thaSHA256);
  AssertEquals('Empty SHA-256 transcript',EmptySHA256,Hex(lTranscript.Value));
  lTranscript.Update(lPart1);
  AssertEquals('Intermediate value',Hex(TTLS.Hash(thaSHA256,lPart1)),Hex(lTranscript.Value));
  AssertEquals('Reading the value twice gives the same result',Hex(TTLS.Hash(thaSHA256,lPart1)),Hex(lTranscript.Value));
  lTranscript.Update(lPart2);
  AssertEquals('Value after more data',Hex(TTLS.Hash(thaSHA256,Concat(lPart1,lPart2))),Hex(lTranscript.Value));
  lTranscript.Init(thaSHA384);
  AssertTrue('Algorithm after Init',lTranscript.Algorithm=thaSHA384);
  AssertEquals('Empty SHA-384 transcript',EmptySHA384,Hex(lTranscript.Value));
  lTranscript.Update(lPart1);
  lTranscript.Update(lPart2);
  AssertEquals('SHA-384 value',Hex(TTLS.Hash(thaSHA384,Concat(lPart1,lPart2))),Hex(lTranscript.Value));
  lTranscript.Clear;
end;


procedure TTestTLSKdf.TestHashLength;

begin
  AssertEquals('SHA-256 length',32,TTLS.HashLength(thaSHA256));
  AssertEquals('SHA-384 length',48,TTLS.HashLength(thaSHA384));
end;


initialization
  RegisterTest(TTestTLSKdf);
end.
