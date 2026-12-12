{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Mutation fuzzer for TTLSServerConnection and its test case.
}
unit utlsfuzz;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, FpTls.Consts, FpTls.Types, FpTls.Server, utlstestclient;

type
  // Input fuzzed: the ClientHello, the second ClientHello after a HelloRetryRequest, the protected client flight,
  // the plaintext of the client Finished, or records after the handshake.
  TTLSFuzzScenario = (fsClientHello, fsHelloRetry, fsClientFlight, fsFinished, fsPostHandshake);

  // Feeds mutated client input to server connections and collects unexpected behaviour.
  TTLSFuzzer = class
  private
    FRandom: QWord;
    FCredentials: TTestECDSACredentials;
    FConfig: TTLSServerConfig;
    FFailures: TStrings;
    FCases: Integer;
    FPassed: Integer;
    FAlerts: array[Byte] of Integer;
    FInput: String;
    function GetAlertCount(aAlert: Byte): Integer;
    function Rand(aRange: Integer): Integer;
    function RandomBytes(aCount: Integer): TBytes;
    function Mutate(const aData: TBytes): TBytes;
    function MutateClientHello(const aMessage: TBytes): TBytes;
    function MutateHandshakeFlight(const aFlight: TBytes): TBytes;
    function MutateFinished(const aMessage: TBytes): TBytes;
    function RandomHandshakeMessages: TBytes;
    function NewClient: TTestTLSClient;
    procedure FeedChunks(aServer: TTLSServerConnection; const aData: TBytes);
    procedure Note(const aLabel: String; const aData: TBytes);
    procedure RunCase(aScenario: TTLSFuzzScenario);
    procedure RunPostHandshake(aServer: TTLSServerConnection; aClient: TTestTLSClient);
  public
    // Fuzzer with random sequence aSeed.
    constructor Create(aSeed: QWord);
    // Release the fuzzer.
    destructor Destroy; override;
    // Run aIterations cases of aScenario.
    procedure Run(aScenario: TTLSFuzzScenario; aIterations: Integer);
    // One line per failed case: scenario, reason and the input in hexadecimal.
    property Failures: TStrings read FFailures;
    // Number of cases run.
    property Cases: Integer read FCases;
    // Number of cases where the connection did not fail.
    property Passed: Integer read FPassed;
    // Number of cases that failed with alert description aAlert.
    property AlertCount[aAlert: Byte]: Integer read GetAlertCount;
  end;

  { TTestTLSFuzz }

  TTestTLSFuzz = class(TTestCase)
  private
    procedure RunScenario(aScenario: TTLSFuzzScenario; aSeed: QWord);
  published
    procedure TestClientHello;
    procedure TestHelloRetry;
    procedure TestClientFlight;
    procedure TestFinished;
    procedure TestPostHandshake;
  end;

const
  TLSFuzzScenarioNames: array[TTLSFuzzScenario] of String =
    ('clienthello', 'helloretry', 'clientflight', 'finished', 'posthandshake');

implementation

const
  FuzzIterations = 150;
  MaxNoteBytes = 4096;
  InterestingBytes: array[0..5] of Byte = (0, 1, $7F, $80, $FE, $FF);
  InterestingWords: array[0..7] of Word = (0, 1, 2, $7F, $FF, $100, $4000, $FFFF);
  KnownExtensions: array[0..11] of Word = (0, 10, 13, 16, 41, 42, 43, 44, 45, 50, 51, $FF01);
  HandshakeTypes: array[0..9] of Byte = (1, 2, 4, 5, 8, 11, 13, 15, 20, 24);


type
  // ClientHello extension during mutation.
  TFuzzExtension = record
    ExtType: Word;
    Data: TBytes;
  end;


// Big-endian 16-bit value at aData[aPos].
function GetWord(const aData: TBytes; aPos: Integer): Integer;

begin
  Result:=(aData[aPos] shl 8) or aData[aPos+1];
end;


// Store the big-endian 16-bit value aValue at aData[aPos].
procedure PutWord(var aData: TBytes; aPos: Integer; aValue: Integer);

begin
  aData[aPos]:=Byte(aValue shr 8);
  aData[aPos+1]:=Byte(aValue);
end;


// Handshake message of type aType with body aBody.
function HandshakeMessage(aType: Byte; const aBody: TBytes): TBytes;

var
  lLen: Integer;

begin
  lLen:=Length(aBody);
  Result:=Concat(TBytes.Create(aType,Byte(lLen shr 16),Byte(lLen shr 8),Byte(lLen)),aBody);
end;


// Plaintext records of type aType containing aData, split at the record size limit.
function PlainRecords(aType: Byte; const aData: TBytes): TBytes;

var
  lPos, lLen: Integer;

begin
  Result:=nil;
  lPos:=0;
  repeat
    lLen:=Length(aData)-lPos;
    if lLen>TLSMaxPlaintext then
      lLen:=TLSMaxPlaintext;
    Result:=Concat(Result,TBytes.Create(aType,3,3,Byte(lLen shr 8),Byte(lLen)),Copy(aData,lPos,lLen));
    Inc(lPos,lLen);
  until lPos>=Length(aData);
end;


// Addresses of the current exception and its frames, as BackTraceStrFunc formats them.
function ExceptionBacktrace: String;

var
  I: Integer;

begin
  Result:=' '+Trim(BackTraceStrFunc(ExceptAddr));
  for I:=0 to ExceptFrameCount-1 do
    Result:=Result+' / '+Trim(BackTraceStrFunc(ExceptFrames[I]));
end;


{ TTLSFuzzer }

constructor TTLSFuzzer.Create(aSeed: QWord);

begin
  FRandom:=aSeed or 1;
  FCredentials:=TTestECDSACredentials.Create([TBytes.Create($30,$03,$02,$01,$01)]);
  FConfig:=TTLSServerConfig.Create;
  FConfig.Credentials:=FCredentials;
  FConfig.ALPNProtocols:=['http/1.1'];
  FFailures:=TStringList.Create;
end;


destructor TTLSFuzzer.Destroy;

begin
  FFailures.Free;
  FConfig.Free;
  FCredentials.Free;
  inherited Destroy;
end;


{$push}{$R-}{$Q-}
function TTLSFuzzer.Rand(aRange: Integer): Integer;

begin
  FRandom:=FRandom xor (FRandom shl 13);
  FRandom:=FRandom xor (FRandom shr 7);
  FRandom:=FRandom xor (FRandom shl 17);
  if aRange<=1 then
    Result:=0
  else
    Result:=Integer((FRandom shr 16) mod QWord(aRange));
end;
{$pop}


function TTLSFuzzer.RandomBytes(aCount: Integer): TBytes;

var
  I: Integer;

begin
  Result:=nil;
  SetLength(Result,aCount);
  for I:=0 to aCount-1 do
    Result[I]:=Byte(Rand(256));
end;


function TTLSFuzzer.Mutate(const aData: TBytes): TBytes;

var
  lOp, lPos, lLen, lWord: Integer;

begin
  Result:=Copy(aData);
  for lOp:=0 to Rand(4) do
    begin
    if Length(Result)=0 then
      begin
      Result:=RandomBytes(1+Rand(8));
      Continue;
      end;
    lPos:=Rand(Length(Result));
    lLen:=1+Rand(16);
    case Rand(8) of
      0: Result[lPos]:=Result[lPos] xor Byte(1 shl Rand(8));
      1: Result[lPos]:=Byte(Rand(256));
      2: Result[lPos]:=InterestingBytes[Rand(Length(InterestingBytes))];
      3: if lPos+1<Length(Result) then
           begin
           lWord:=InterestingWords[Rand(Length(InterestingWords))];
           if Rand(2)=0 then
             lWord:=(GetWord(Result,lPos)+Rand(3)-1) and $FFFF;
           PutWord(Result,lPos,lWord);
           end;
      4: Delete(Result,lPos,lLen);
      5: Insert(RandomBytes(lLen),Result,lPos);
      6: SetLength(Result,lPos);
      7: Insert(Copy(Result,lPos,lLen),Result,Rand(Length(Result)));
    end;
    end;
end;


function TTLSFuzzer.MutateClientHello(const aMessage: TBytes): TBytes;

var
  lPos, lExtStart, lCount, I, J: Integer;
  lExts: array of TFuzzExtension;
  lExt: TFuzzExtension;
  lBlock: TBytes;

begin
  // Offsets: type and length (4), legacy_version (2), random (32), then the session id.
  lPos:=4+2+32;
  if (Length(aMessage)<lPos+1) or (Rand(4)=0) then
    Exit(Mutate(aMessage));
  Inc(lPos,1+aMessage[lPos]);
  if lPos+2>Length(aMessage) then
    Exit(Mutate(aMessage));
  Inc(lPos,2+GetWord(aMessage,lPos));
  if lPos+1>Length(aMessage) then
    Exit(Mutate(aMessage));
  Inc(lPos,1+aMessage[lPos]);
  if lPos+2>Length(aMessage) then
    Exit(Mutate(aMessage));
  lExtStart:=lPos;
  Inc(lPos,2);
  lExts:=nil;
  while lPos+4<=Length(aMessage) do
    begin
    lExt.ExtType:=GetWord(aMessage,lPos);
    lExt.Data:=Copy(aMessage,lPos+4,GetWord(aMessage,lPos+2));
    Inc(lPos,4+GetWord(aMessage,lPos+2));
    Insert(lExt,lExts,Length(lExts));
    end;
  lCount:=Length(lExts);
  if lCount=0 then
    Exit(Mutate(aMessage));
  I:=Rand(lCount);
  case Rand(7) of
    0, 1: lExts[I].Data:=Mutate(lExts[I].Data);
    2: Delete(lExts,I,1);
    3: Insert(lExts[I],lExts,Rand(lCount));
    4: begin
       lExt.ExtType:=KnownExtensions[Rand(Length(KnownExtensions))];
       if Rand(4)=0 then
         lExt.ExtType:=Rand($10000);
       lExt.Data:=RandomBytes(Rand(24));
       Insert(lExt,lExts,Rand(lCount+1));
       end;
    5: begin
       J:=Rand(lCount);
       lExt:=lExts[I];
       lExts[I]:=lExts[J];
       lExts[J]:=lExt;
       end;
    6: lExts[I].Data:=nil;
  end;
  lBlock:=nil;
  for I:=0 to Length(lExts)-1 do
    begin
    lBlock:=Concat(lBlock,TBytes.Create(Hi(lExts[I].ExtType),Lo(lExts[I].ExtType),
      Byte(Length(lExts[I].Data) shr 8),Byte(Length(lExts[I].Data))),lExts[I].Data);
    end;
  Result:=Concat(Copy(aMessage,4,lExtStart-4),TBytes.Create(Byte(Length(lBlock) shr 8),Byte(Length(lBlock))),lBlock);
  Result:=HandshakeMessage(aMessage[0],Result);
end;


function TTLSFuzzer.MutateHandshakeFlight(const aFlight: TBytes): TBytes;

var
  lPos, lLen: Integer;
  lMessage: TBytes;

begin
  if Rand(4)=0 then
    Exit(Mutate(aFlight));
  Result:=nil;
  lPos:=0;
  while lPos+TLSRecordHeaderSize<=Length(aFlight) do
    begin
    lLen:=GetWord(aFlight,lPos+3);
    if aFlight[lPos]=TLSContentHandshake then
      begin
      lMessage:=MutateClientHello(Copy(aFlight,lPos+TLSRecordHeaderSize,lLen));
      Result:=Concat(Result,PlainRecords(TLSContentHandshake,lMessage));
      end
    else
      Result:=Concat(Result,Copy(aFlight,lPos,TLSRecordHeaderSize+lLen));
    Inc(lPos,TLSRecordHeaderSize+lLen);
    end;
end;


function TTLSFuzzer.RandomHandshakeMessages: TBytes;

var
  I, lType, lLen: Integer;
  lMessage: TBytes;

begin
  Result:=nil;
  for I:=0 to Rand(3) do
    begin
    lType:=HandshakeTypes[Rand(Length(HandshakeTypes))];
    if Rand(8)=0 then
      lType:=Rand(256);
    if lType=TLSHandshakeKeyUpdate then
      lLen:=Rand(3)
    else
      lLen:=Rand(48);
    lMessage:=HandshakeMessage(lType,RandomBytes(lLen));
    if (lType=TLSHandshakeKeyUpdate) and (lLen>0) then
      lMessage[4]:=Byte(Rand(3));
    if Rand(5)=0 then
      lMessage:=Mutate(lMessage);
    Result:=Concat(Result,lMessage);
    end;
end;


function TTLSFuzzer.MutateFinished(const aMessage: TBytes): TBytes;

begin
  case Rand(4) of
    0: Result:=RandomHandshakeMessages;
    1: Result:=Concat(RandomHandshakeMessages,aMessage);
  else
    Result:=Mutate(aMessage);
  end;
  if Length(Result)>TLSMaxPlaintext then
    SetLength(Result,TLSMaxPlaintext);
  Note('finished',Result);
end;


function TTLSFuzzer.NewClient: TTestTLSClient;

const
  Suites: array[0..2] of Word = (TLS_AES_128_GCM_SHA256, TLS_AES_256_GCM_SHA384, TLS_CHACHA20_POLY1305_SHA256);
  GroupSecp521r1 = $0019;
  ClientGroups: array[0..3] of Word = (TLSGroupX25519, TLSGroupSecp256r1, TLSGroupSecp384r1, GroupSecp521r1);

var
  I: Integer;

begin
  Result:=TTestTLSClient.Create;
  Result.CipherSuites:=nil;
  for I:=0 to High(Suites) do
    if Rand(3)>0 then
      Insert(Suites[I],Result.CipherSuites,Length(Result.CipherSuites));
  if Length(Result.CipherSuites)=0 then
    Result.CipherSuites:=[Suites[Rand(3)]];
  Result.Groups:=nil;
  Result.KeyShareGroups:=nil;
  for I:=0 to High(ClientGroups) do
    if Rand(3)>0 then
      begin
      Insert(ClientGroups[I],Result.Groups,Length(Result.Groups));
      if (I<3) and (Rand(2)=0) then
        Insert(ClientGroups[I],Result.KeyShareGroups,Length(Result.KeyShareGroups));
      end;
  if Length(Result.Groups)=0 then
    Result.Groups:=[TLSGroupX25519];
  if Rand(2)=0 then
    Result.ServerName:='fuzz.example';
  if Rand(2)=0 then
    Result.ALPNProtocols:=['h2','http/1.1'];
  if Rand(2)=0 then
    Result.SessionID:=RandomBytes(32);
  Result.EarlyData:=Rand(4)=0;
end;


procedure TTLSFuzzer.FeedChunks(aServer: TTLSServerConnection; const aData: TBytes);

var
  lPos, lLen, lMax: Integer;

begin
  case Rand(3) of
    0: lMax:=Length(aData);
    1: lMax:=64;
  else
    lMax:=2048;
  end;
  lPos:=0;
  while lPos<Length(aData) do
    begin
    lLen:=1+Rand(lMax);
    if lPos+lLen>Length(aData) then
      lLen:=Length(aData)-lPos;
    aServer.Feed(@aData[lPos],lLen);
    Inc(lPos,lLen);
    end;
end;


procedure TTLSFuzzer.Note(const aLabel: String; const aData: TBytes);

begin
  FInput:=FInput+' '+aLabel+'='+LowerCase(BytesToHexStr(Copy(aData,0,MaxNoteBytes)));
end;


procedure TTLSFuzzer.RunPostHandshake(aServer: TTLSServerConnection; aClient: TTestTLSClient);

var
  I, lPos, lLen: Integer;
  lData, lPiece: TBytes;

begin
  aClient.TakeOutput;
  for I:=0 to Rand(6) do
    begin
    case Rand(9) of
      0..3:
        begin
        lData:=RandomHandshakeMessages;
        lPos:=0;
        repeat
          lLen:=1+Rand(Length(lData));
          lPiece:=Copy(lData,lPos,lLen);
          Note('handshake',lPiece);
          aClient.SendProtected(TLSContentHandshake,lPiece);
          Inc(lPos,lLen);
        until lPos>=Length(lData);
        end;
      4:
        begin
        lData:=TBytes.Create(1+Rand(2),Byte(Rand(256)));
        if Rand(3)=0 then
          lData:=RandomBytes(Rand(5));
        Note('alert',lData);
        aClient.SendProtected(TLSContentAlert,lData);
        end;
      5:
        begin
        lData:=RandomBytes(Rand(64));
        Note('appdata',lData);
        aClient.SendProtected(TLSContentApplicationData,lData);
        end;
      6:
        begin
        lData:=RandomBytes(Rand(16));
        lLen:=Rand(256);
        Note('type'+IntToStr(lLen),lData);
        aClient.SendProtected(lLen,lData);
        end;
      7:
        begin
        lData:=PlainRecords(20+Rand(4),RandomBytes(Rand(4)));
        Note('plain',lData);
        FeedChunks(aServer,aClient.TakeOutput);
        FeedChunks(aServer,lData);
        end;
    else
      begin
      lData:=aClient.TakeOutput;
      lData:=Concat(lData,TBytes.Create(TLSContentApplicationData,3,3),RandomBytes(2+Rand(40)));
      Note('raw',lData);
      FeedChunks(aServer,lData);
      end;
    end;
    end;
  FeedChunks(aServer,aClient.TakeOutput);
  if aServer.State=tcsConnected then
    begin
    lData:=RandomBytes(Rand(100));
    aServer.WriteApplicationData(lData);
    aClient.Feed(aServer.TakeOutput);
    end;
end;


procedure TTLSFuzzer.RunCase(aScenario: TTLSFuzzScenario);

var
  lServer: TTLSServerConnection;
  lClient: TTestTLSClient;
  lData: TBytes;

begin
  FInput:='';
  FConfig.StrictRetryOrder:=Rand(2)=0;
  lServer:=TTLSServerConnection.Create(FConfig);
  lClient:=NewClient;
  try
    try
      case aScenario of
        fsHelloRetry:
          lClient.KeyShareGroups:=nil;
        fsFinished:
          lClient.FinishedFilter:=@MutateFinished;
      end;
      lClient.Start;
      lData:=lClient.TakeOutput;
      if aScenario=fsClientHello then
        begin
        lData:=MutateHandshakeFlight(lData);
        Note('flight',lData);
        end;
      FeedChunks(lServer,lData);
      if aScenario<>fsClientHello then
        begin
        lClient.Feed(lServer.TakeOutput);
        lData:=lClient.TakeOutput;
        case aScenario of
          fsHelloRetry:
            if lClient.HelloRetry then
              begin
              lData:=MutateHandshakeFlight(lData);
              Note('flight',lData);
              end;
          fsClientFlight:
            begin
            lData:=Mutate(lData);
            Note('flight',lData);
            end;
        end;
        FeedChunks(lServer,lData);
        if aScenario=fsPostHandshake then
          begin
          lClient.Feed(lServer.TakeOutput);
          if lClient.Connected and (lServer.State=tcsConnected) then
            RunPostHandshake(lServer,lClient);
          end;
        end;
      lServer.TakeOutput;
      if lServer.State<>tcsFailed then
        Inc(FPassed)
      else if lServer.AlertSent>=0 then
        Inc(FAlerts[lServer.AlertSent]);
      if (lServer.State=tcsFailed) and (lServer.AlertSent=TLSAlertInternalError) then
        FFailures.Add(TLSFuzzScenarioNames[aScenario]+': internal_error: '+lServer.ErrorMessage+FInput);
    except
      on E: Exception do
        FFailures.Add(TLSFuzzScenarioNames[aScenario]+': '+E.ClassName+': '+E.Message+' at'+ExceptionBacktrace+FInput);
    end;
  finally
    lClient.Free;
    lServer.Free;
  end;
  Inc(FCases);
end;


function TTLSFuzzer.GetAlertCount(aAlert: Byte): Integer;

begin
  Result:=FAlerts[aAlert];
end;


procedure TTLSFuzzer.Run(aScenario: TTLSFuzzScenario; aIterations: Integer);

var
  I: Integer;

begin
  for I:=1 to aIterations do
    RunCase(aScenario);
end;


{ TTestTLSFuzz }

procedure TTestTLSFuzz.RunScenario(aScenario: TTLSFuzzScenario; aSeed: QWord);

var
  lFuzzer: TTLSFuzzer;

begin
  lFuzzer:=TTLSFuzzer.Create(aSeed);
  try
    lFuzzer.Run(aScenario,FuzzIterations);
    AssertEquals('Cases run',FuzzIterations,lFuzzer.Cases);
    if lFuzzer.Failures.Count>0 then
      Fail(IntToStr(lFuzzer.Failures.Count)+' failed cases, first: '+lFuzzer.Failures[0]);
  finally
    lFuzzer.Free;
  end;
end;


procedure TTestTLSFuzz.TestClientHello;

begin
  RunScenario(fsClientHello,$C11E47);
end;


procedure TTestTLSFuzz.TestHelloRetry;

begin
  RunScenario(fsHelloRetry,$4E77);
end;


procedure TTestTLSFuzz.TestClientFlight;

begin
  RunScenario(fsClientFlight,$F11647);
end;


procedure TTestTLSFuzz.TestFinished;

begin
  RunScenario(fsFinished,$F1415);
end;


procedure TTestTLSFuzz.TestPostHandshake;

begin
  RunScenario(fsPostHandshake,$9057);
end;


initialization
  RegisterTest(TTestTLSFuzz);
end.
