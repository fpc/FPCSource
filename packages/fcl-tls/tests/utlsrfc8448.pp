{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 server and record layer checked against the RFC 8448 section 3 trace (simple 1-RTT handshake).
}
unit utlsrfc8448;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, FpTls.Consts, FpTls.Types, FpTls.Buffers, FpTls.RecordLayer,
  FpTls.Server,
  utlstestclient;

type
  // Server with the random values and EncryptedExtensions of the trace.
  TRFC8448Server = class(TTLSServerConnection)
  private
    FRandomCalls: Integer;
  protected
    // EncryptedExtensions extensions of the trace.
    function BuildEncryptedExtensions: TBytes; override;
    // Server random, then the x25519 private key of the trace.
    procedure GetRandom(aBuffer: PByte; aCount: Integer); override;
  end;

  // Certificate of the trace; Sign returns the trace signature when it is valid for the data.
  TRFC8448Credentials = class(TTLSServerCredentials)
  public
    // Certificate of the trace.
    function CertificateChain: TTLSCertificateChain; override;
    // rsa_pss_rsae_sha256.
    function SignatureSchemes: TTLSSignatureSchemes; override;
    // Trace signature when it verifies for aData, empty otherwise.
    function Sign(aScheme: Word; const aData: TBytes): TBytes; override;
  end;

  { TTestRFC8448 }

  TTestRFC8448 = class(TTestCase)
  private
    FConfig: TTLSServerConfig;
    FCredentials: TRFC8448Credentials;
    FServer: TRFC8448Server;
    FSecrets: TStringList;
    procedure DoKeyLog(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes);
    procedure RunHandshake;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    // Lower case hex of aBytes.
    function Hex(const aBytes: TBytes): String;
  published
    procedure TestServerFlight;
    procedure TestTrafficSecrets;
    procedure TestClientFinished;
    procedure TestApplicationData;
    procedure TestCloseNotify;
    procedure TestRecordProtection;
    procedure TestRecordOpen;
    procedure TestRSAPSSSigning;
    procedure TestTamperedFinished;
  end;

implementation

const
  // 201 bytes
  RFCClientHelloRecord =
    '16030100c4010000c00303cb34ecb1e78163ba1c38c6dacb196a6dffa21a8d9912ec18a2ef6283024dece70000061301'+
    '13031302010000910000000b0009000006736572766572ff01000100000a00140012001d001700180019010001010102'+
    '0103010400230000003300260024001d002099381de560e4bd43d23d8e435a7dbafeb3c06e51c13cae4d5413691e529a'+
    'af2c002b0003020304000d0020001e040305030603020308040805080604010501060102010402050206020202002d00'+
    '020101001c00024001';
  // 95 bytes
  RFCServerHelloRecord =
    '160303005a020000560303a6af06a4121860dc5e6e60249cd34c95930c8ac5cb1434dac155772ed3e269280013010000'+
    '2e00330024001d0020c9828876112095fe66762bdbf7c672e156d6cc253b833df1dd69b1b04e751f0f002b00020304';
  // 679 bytes
  RFCServerFlightRecord =
    '17030302a2d1ff334a56f5bff6594a07cc87b580233f500f45e489e7f33af35edf7869fcf40aa40aa2b8ea73f848a7ca'+
    '07612ef9f945cb960b4068905123ea78b111b429ba9191cd05d2a389280f526134aadc7fc78c4b729df828b5ecf7b13b'+
    'd9aefb0e57f271585b8ea9bb355c7c79020716cfb9b1183ef3ab20e37d57a6b9d7477609aee6e122a4cf51427325250c'+
    '7d0e509289444c9b3a648f1d71035d2ed65b0e3cdd0cbae8bf2d0b227812cbb360987255cc744110c453baa4fcd61092'+
    '8d809810e4b7ed1a8fd991f06aa6248204797e36a6a73b70a2559c09ead686945ba246ab66e5edd8044b4c6de3fcf2a8'+
    '9441ac66272fd8fb330ef8190579b3684596c960bd596eea520a56a8d650f563aad27409960dca63d3e688611ea5e22f'+
    '4415cf9538d51a200c27034272968a264ed6540c84838d89f72c24461aad6d26f59ecaba9acbbb317b66d902f4f292a3'+
    '6ac1b639c637ce343117b659622245317b49eeda0c6258f100d7d961ffb138647e92ea330faeea6dfa31c7a84dc3bd7e'+
    '1b7a6c7178af36879018e3f252107f243d243dc7339d5684c8b0378bf30244da8c87c843f5e56eb4c5e8280a2b48052c'+
    'f93b16499a66db7cca71e4599426f7d461e66f99882bd89fc50800becca62d6c74116dbd2972fda1fa80f85df881edbe'+
    '5a37668936b335583b599186dc5c6918a396fa48a181d6b6fa4f9d62d513afbb992f2b992f67f8afe67f76913fa388cb'+
    '5630c8ca01e0c65d11c66a1e2ac4c85977b7c7a6999bbf10dc35ae69f5515614636c0b9b68c19ed2e31c0b3b66763038'+
    'ebba42f3b38edc0399f3a9f23faa63978c317fc9fa66a73f60f0504de93b5b845e275592c12335ee340bbc4fddd50278'+
    '4016e4b3be7ef04dda49f4b440a30cb5d2af939828fd4ae3794e44f94df5a631ede42c1719bfdabf0253fe5175be898e'+
    '750edc53370d2b';
  // 32 bytes
  RFCServerRandomKey =
    'b1580eeadf6dd589b8ef4f2d5652578cc810e9980191ec8d058308cea216a21e';
  // 90 bytes
  RFCServerHello =
    '020000560303a6af06a4121860dc5e6e60249cd34c95930c8ac5cb1434dac155772ed3e2692800130100002e00330024'+
    '001d0020c9828876112095fe66762bdbf7c672e156d6cc253b833df1dd69b1b04e751f0f002b00020304';
  // 40 bytes
  RFCEncryptedExtensions =
    '080000240022000a00140012001d00170018001901000101010201030104001c0002400100000000';
  // 445 bytes
  RFCCertificate =
    '0b0001b9000001b50001b0308201ac30820115a003020102020102300d06092a864886f70d01010b0500300e310c300a'+
    '06035504031303727361301e170d3136303733303031323335395a170d3236303733303031323335395a300e310c300a'+
    '0603550403130372736130819f300d06092a864886f70d010101050003818d0030818902818100b4bb498f8279303d98'+
    '0836399b36c6988c0c68de55e1bdb826d3901a2461eafd2de49a91d015abbc9a95137ace6c1af19eaa6af98c7ced4312'+
    '0998e187a80ee0ccb0524b1b018c3e0b63264d449a6d38e22a5fda430846748030530ef0461c8ca9d9efbfae8ea6d1d0'+
    '3e2bd193eff0ab9a8002c47428a6d35a8d88d79f7f1e3f0203010001a31a301830090603551d1304023000300b060355'+
    '1d0f0404030205a0300d06092a864886f70d01010b05000381810085aad2a0e5b9276b908c65f73a7267170618a54c5f'+
    '8a7b337d2df7a594365417f2eae8f8a58c8f8172f9319cf36b7fd6c55b80f21a03015156726096fd335e5e67f2dbf102'+
    '702e608ccae6bec1fc63a42a99be5c3eb7107c3c54e9b9eb2bd5203b1c3b84e0a8b2f759409ba3eac9d91d402dcc0cc8'+
    'f8961229ac9187b42b4de10000';
  // 136 bytes
  RFCCertificateVerify =
    '0f000084080400805a747c5d88fa9bd2e55ab085a61015b7211f824cd484145ab3ff52f1fda8477b0b7abc90db78e2d3'+
    '3a5c141a078653fa6bef780c5ea248eeaaa785c4f394cab6d30bbe8d4859ee511f602957b15411ac027671459e46445c'+
    '9ea58c181e818e95b8c3fb0bf3278409d3be152a3da5043e063dda65cdf5aea20d53dfacd42f74f3';
  // 58 bytes
  RFCClientFinishedRecord =
    '170303003575ec4dc238cce60b298044a71e219c56cc77b0517fe9b93c7a4bfc44d87f38f80338ac98fc46deb384bd1c'+
    'aeacab6867d726c40546';
  // 72 bytes
  RFCClientAppRecord =
    '1703030043a23f7054b62c94d0affafe8228ba55cbefacea42f914aa66bcab3f2b9819a8a5b46b395bd54a9a20441e2b'+
    '62974e1f5a6292a2977014bd1e3deae63aeebb21694915e4';
  // 72 bytes
  RFCServerAppRecord =
    '17030300432e937e11ef4ac740e538ad36005fc4a46932fc3225d05f82aa1b36e30efaf97d90e6dffc602dcb501a59a8'+
    'fcc49c4bf2e5f0a21c0047c2abf332540dd032e167c2955d';
  // 24 bytes
  RFCClientAlertRecord =
    '1703030013c9872760655666b74d7ff1153efd6db6d0b0e3';
  // 24 bytes
  RFCServerAlertRecord =
    '1703030013b58fd67166ebf599d24720cfbe7efa7a8864a9';
  // 227 bytes
  RFCTicketRecord =
    '17030300de3a6b8f90414a97d6959c3487680de5134a2b240e6cffac116e95d41d6af8f6b580dcf3d11d63c758db289a'+
    '015940252f55713e061dc13e078891a38efbcf5753ad8ef170ad3c7353d16d9da773b9ca7f2b9fa1b6c0d4a3d03f75e0'+
    '9c30ba1e62972ac46f75f7b981be63439b2999ce13064615139891d5e4c5b406f16e3fc181a77ca475840025db2f0a77'+
    'f81b5ab05b94c01346755f69232c86519d86cbeeac87aac347d143f9605d64f650db4d023e70e952ca49fe5137121c74'+
    'bc2697687e248746d6df353005f3bce18696129c8153556b3b6c6779b37bf15985684f';
  // 205 bytes
  RFCTicket =
    '040000c90000001efad6aac502000000b22c035d829359ee5ff7af4ec900000000262a6494dc486d2c8a34cb33fa90bf'+
    '1b0070ad3c498883c9367c09a2be785abc55cd226097a3a982117283f82a03a143efd3ff5dd36d64e861be7fd61d2827'+
    'db279cce145077d454a3664d4e6da4d29ee03725a6a4dafcd0fc67d2aea70529513e3da2677fa5906c5b3f7d8f92f228'+
    'bda40dda721470f9fbf297b5aea617646fac5c03272e970727c621a79141ef5f7de6505e5bfbc388e93343694093934a'+
    'e4d3570008002a000400000400';
  // 32 bytes
  RFCClientHSSecret =
    'b3eddb126e067f35a780b3abf45e2d8f3b1a950738f52e9600746a0e27a55a21';
  // 32 bytes
  RFCServerHSSecret =
    'b67b7d690cc16c4e75e54213cb2d37b4e9c912bcded9105d42befd59d391ad38';
  // 32 bytes
  RFCClientAppSecret =
    '9e40646ce79a7f9dc05af8889bce6552875afa0b06df0087f792ebb7c17504a5';
  // 32 bytes
  RFCServerAppSecret =
    'a11af9f05531f856ad47116b45a950328204b4f44bfb6b3a4b4f1f3fcb631643';
  // 36 bytes
  RFCClientFinished =
    '14000020a8ec436d677634ae525ac1fcebe11a039ec17694fac6e98527b642f2edd5ce61';


// Bytes of the hex string aHex.
function Bytes(const aHex: String): TBytes;

begin
  Result:=HexStrToBytes(aHex);
end;


{ TRFC8448Server }

function TRFC8448Server.BuildEncryptedExtensions: TBytes;

begin
  Result:=Copy(Bytes(RFCEncryptedExtensions),6,MaxInt);
end;


procedure TRFC8448Server.GetRandom(aBuffer: PByte; aCount: Integer);

var
  lValue: TBytes;

begin
  Inc(FRandomCalls);
  if FRandomCalls=1 then
    lValue:=Copy(Bytes(RFCServerHello),6,32)
  else
    lValue:=Bytes(RFCServerRandomKey);
  if aCount<>Length(lValue) then
    raise Exception.CreateFmt('Unexpected random request of %d bytes',[aCount]);
  Move(lValue[0],aBuffer^,aCount);
end;


{ TRFC8448Credentials }

function TRFC8448Credentials.CertificateChain: TTLSCertificateChain;

begin
  Result:=[Copy(Bytes(RFCCertificate),11,$1B0)];
end;


function TRFC8448Credentials.SignatureSchemes: TTLSSignatureSchemes;

begin
  Result:=[TLSSigRsaPssRsaeSha256];
end;


function TRFC8448Credentials.Sign(aScheme: Word; const aData: TBytes): TBytes;

begin
  Result:=Copy(Bytes(RFCCertificateVerify),8,128);
  if (aScheme<>TLSSigRsaPssRsaeSha256) or not VerifyRSAPSS(aData,Result) then
    Result:=nil;
end;


{ TTestRFC8448 }

procedure TTestRFC8448.SetUp;

begin
  FSecrets:=TStringList.Create;
  FCredentials:=TRFC8448Credentials.Create;
  FConfig:=TTLSServerConfig.Create;
  FConfig.Credentials:=FCredentials;
  FConfig.CipherSuites:=[tcsAES128GCMSHA256,tcsChaCha20Poly1305SHA256];
  FServer:=TRFC8448Server.Create(FConfig);
  FServer.OnKeyLog:=@DoKeyLog;
end;


procedure TTestRFC8448.TearDown;

begin
  FreeAndNil(FServer);
  FreeAndNil(FConfig);
  FreeAndNil(FCredentials);
  FreeAndNil(FSecrets);
end;


function TTestRFC8448.Hex(const aBytes: TBytes): String;

begin
  Result:=LowerCase(BytesToHexStr(aBytes));
end;


procedure TTestRFC8448.DoKeyLog(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes);

begin
  FSecrets.Values[aLabel]:=Hex(aSecret);
  AssertEquals('Client random in key log',Copy(RFCClientHelloRecord,2*11+1,64),Hex(aClientRandom));
end;


procedure TTestRFC8448.RunHandshake;

begin
  FServer.Feed(Bytes(RFCClientHelloRecord));
  AssertEquals('Server flight',RFCServerHelloRecord+RFCServerFlightRecord,Hex(FServer.TakeOutput));
  FServer.Feed(Bytes(RFCClientFinishedRecord));
  AssertEquals('No error','',FServer.ErrorMessage);
  AssertTrue('Connected after client Finished',FServer.State=tcsConnected);
end;


procedure TTestRFC8448.TestServerFlight;

begin
  FServer.Feed(Bytes(RFCClientHelloRecord));
  AssertEquals('No error','',FServer.ErrorMessage);
  AssertTrue('Waiting for the client Finished',FServer.Stage=tssWaitFinished);
  AssertTrue('AES-128-GCM selected',FServer.CipherSuite=tcsAES128GCMSHA256);
  AssertTrue('x25519 selected',FServer.Group=tgX25519);
  AssertEquals('rsa_pss_rsae_sha256 selected',TLSSigRsaPssRsaeSha256,FServer.SignatureScheme);
  AssertEquals('Server name','server',FServer.ServerName);
  AssertEquals('ServerHello record and encrypted flight',RFCServerHelloRecord+RFCServerFlightRecord,
    Hex(FServer.TakeOutput));
end;


procedure TTestRFC8448.TestTrafficSecrets;

begin
  RunHandshake;
  AssertEquals('Client handshake traffic secret',RFCClientHSSecret,FSecrets.Values['CLIENT_HANDSHAKE_TRAFFIC_SECRET']);
  AssertEquals('Server handshake traffic secret',RFCServerHSSecret,FSecrets.Values['SERVER_HANDSHAKE_TRAFFIC_SECRET']);
  AssertEquals('Client application traffic secret',RFCClientAppSecret,FSecrets.Values['CLIENT_TRAFFIC_SECRET_0']);
  AssertEquals('Server application traffic secret',RFCServerAppSecret,FSecrets.Values['SERVER_TRAFFIC_SECRET_0']);
end;


procedure TTestRFC8448.TestClientFinished;

begin
  RunHandshake;
  AssertEquals('Nothing sent after the client Finished',0,FServer.OutputPending);
  AssertEquals('No alert sent',-1,FServer.AlertSent);
end;


procedure TTestRFC8448.TestApplicationData;

var
  lData, lContent: TBytes;
  lCipher: TTLSRecordCipher;
  lOutput: TTLSByteQueue;
  lHeader: TTLSRecordHeader;
  lBody: TBytes;
  lType: Byte;
  I: Integer;

begin
  RunHandshake;
  FServer.Feed(Bytes(RFCClientAppRecord));
  AssertEquals('Client application data length',50,FServer.ApplicationDataAvailable);
  SetLength(lData,50);
  AssertEquals('Read all application data',50,FServer.ReadApplicationData(PByte(lData),50));
  for I:=0 to 49 do
    AssertEquals('Application data byte',I,lData[I]);
  FServer.WriteApplicationData(lData);
  lOutput:=TTLSByteQueue.Create;
  lCipher:=TTLSRecordCipher.Create;
  try
    lOutput.Append(FServer.TakeOutput);
    lCipher.SetSecret(tcsAES128GCMSHA256,Bytes(RFCServerAppSecret));
    AssertTrue('One complete record',TLSNextRecord(lOutput,lHeader,lBody));
    AssertEquals('Record length',72-5,Length(lBody));
    AssertTrue('Decrypts with the server application key',lCipher.Open(lHeader,PByte(lBody),Length(lBody),lType,lContent));
    AssertEquals('Inner content type',TLSContentApplicationData,lType);
    AssertEquals('Echoed data',Hex(lData),Hex(lContent));
  finally
    lCipher.Free;
    lOutput.Free;
  end;
end;


procedure TTestRFC8448.TestCloseNotify;

begin
  RunHandshake;
  FServer.Feed(Bytes(RFCClientAppRecord));
  FServer.Feed(Bytes(RFCClientAlertRecord));
  AssertTrue('Peer closed',FServer.PeerClosed);
  AssertTrue('State closed',FServer.State=tcsClosed);
  AssertEquals('Data before close_notify still readable',50,FServer.ApplicationDataAvailable);
  FServer.Close;
  AssertEquals('close_notify record length',24,Length(FServer.TakeOutput));
end;


procedure TTestRFC8448.TestRecordProtection;

var
  lCipher: TTLSRecordCipher;
  lOutput: TTLSByteQueue;
  lData: TBytes;
  I: Integer;

begin
  lOutput:=TTLSByteQueue.Create;
  lCipher:=TTLSRecordCipher.Create;
  try
    lCipher.SetSecret(tcsAES128GCMSHA256,Bytes(RFCServerAppSecret));
    lData:=Bytes(RFCTicket);
    lCipher.Seal(TLSContentHandshake,PByte(lData),Length(lData),lOutput);
    AssertEquals('NewSessionTicket record (sequence 0)',RFCTicketRecord,Hex(lOutput.TakeAll));
    SetLength(lData,50);
    for I:=0 to 49 do
      lData[I]:=I;
    lCipher.Seal(TLSContentApplicationData,PByte(lData),50,lOutput);
    AssertEquals('Application data record (sequence 1)',RFCServerAppRecord,Hex(lOutput.TakeAll));
    lData:=TBytes.Create(1,0);
    lCipher.Seal(TLSContentAlert,PByte(lData),2,lOutput);
    AssertEquals('close_notify record (sequence 2)',RFCServerAlertRecord,Hex(lOutput.TakeAll));
    AssertEquals('Sequence number',3,lCipher.Sequence);
  finally
    lCipher.Free;
    lOutput.Free;
  end;
end;


procedure TTestRFC8448.TestRecordOpen;

var
  lCipher: TTLSRecordCipher;
  lInput: TTLSByteQueue;
  lHeader: TTLSRecordHeader;
  lBody, lContent: TBytes;
  lType: Byte;

begin
  lInput:=TTLSByteQueue.Create;
  lCipher:=TTLSRecordCipher.Create;
  try
    lCipher.SetSecret(tcsAES128GCMSHA256,Bytes(RFCClientHSSecret));
    lInput.Append(Bytes(RFCClientFinishedRecord));
    AssertTrue('Complete record',TLSNextRecord(lInput,lHeader,lBody));
    AssertTrue('Client Finished decrypts',lCipher.Open(lHeader,PByte(lBody),Length(lBody),lType,lContent));
    AssertEquals('Handshake content type',TLSContentHandshake,lType);
    AssertEquals('Client Finished message',RFCClientFinished,Hex(lContent));
    lBody[3]:=lBody[3] xor 1;
    AssertFalse('Modified record rejected',lCipher.Open(lHeader,PByte(lBody),Length(lBody),lType,lContent));
    AssertEquals('Sequence number unchanged after a failure',1,lCipher.Sequence);
  finally
    lCipher.Free;
    lInput.Free;
  end;
end;


procedure TTestRFC8448.TestRSAPSSSigning;

var
  lCredentials: TTestRSACredentials;
  lContent, lSignature: TBytes;

begin
  lContent:=Bytes('00112233445566778899');
  lCredentials:=TTestRSACredentials.Create(nil);
  try
    lSignature:=lCredentials.Sign(TLSSigRsaPssRsaeSha256,lContent);
  finally
    lCredentials.Free;
  end;
  AssertEquals('Signature length',128,Length(lSignature));
  AssertTrue('Fresh RSA-PSS signature verifies',VerifyRSAPSS(lContent,lSignature));
  lContent[0]:=lContent[0] xor 1;
  AssertFalse('Signature rejected for other content',VerifyRSAPSS(lContent,lSignature));
end;


procedure TTestRFC8448.TestTamperedFinished;

var
  lRecord: TBytes;

begin
  FServer.Feed(Bytes(RFCClientHelloRecord));
  FServer.TakeOutput;
  lRecord:=Bytes(RFCClientFinishedRecord);
  lRecord[10]:=lRecord[10] xor $80;
  FServer.Feed(lRecord);
  AssertTrue('Failed',FServer.State=tcsFailed);
  AssertEquals('bad_record_mac sent',TLSAlertBadRecordMac,FServer.AlertSent);
  AssertEquals('Encrypted alert record length',5+2+1+16,Length(FServer.TakeOutput));
end;


initialization
  RegisterTest(TTestRFC8448);
end.
