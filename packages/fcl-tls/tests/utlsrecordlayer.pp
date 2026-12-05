{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 message codec, byte queue, record protection and handshake reassembly.
}
unit utlsrecordlayer;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, fptlskdf, FpTls.Consts, FpTls.Types, FpTls.Buffers,
  FpTls.RecordLayer;

type

  { TTestTLSRecordLayer }

  TTestTLSRecordLayer = class(TTestCase)
  private
    procedure ExpectError(aAlert: Byte; const aMessage: String; aProc: TProcedure);
  published
    procedure TestReader;
    procedure TestReaderBounds;
    procedure TestWriterVectors;
    procedure TestWriterVectorTooLong;
    procedure TestByteQueue;
    procedure TestNextRecord;
    procedure TestNextRecordOverflow;
    procedure TestPlainRecord;
    procedure TestRoundTripAllSuites;
    procedure TestPaddingRemoved;
    procedure TestNoContentType;
    procedure TestInnerPlaintextTooLong;
    procedure TestShortRecord;
    procedure TestNonce;
    procedure TestUpdateSecret;
    procedure TestHandshakeAssembler;
    procedure TestHandshakeTooLong;
    procedure TestAlertNames;
  end;

implementation

var
  GReader: TTLSReader;
  GWriter: TTLSWriter;
  GQueue: TTLSByteQueue;
  GCipher: TTLSRecordCipher;
  GAssembler: TTLSHandshakeAssembler;
  GHeader: TTLSRecordHeader;
  GBody: TBytes;


// Lower case hex of aBytes.
function Hex(const aBytes: TBytes): String;

begin
  Result:=LowerCase(BytesToHexStr(aBytes));
end;


// Protected record at sequence 0 for aInner (content, type and padding) with aSuite and traffic secret aSecret.
function SealInner(aSuite: TTLSCipherSuite; const aSecret, aInner: TBytes): TBytes;

var
  lAead: TTLSAead;
  lKey, lIV: TBytes;
  lNonce: TTLSNonce;
  lLen: Integer;

begin
  lKey:=TTLS.HkdfExpandLabel(TLSCipherSuiteHash(aSuite),aSecret,'key',nil,TLSCipherSuiteKeyLength(aSuite));
  lIV:=TTLS.HkdfExpandLabel(TLSCipherSuiteHash(aSuite),aSecret,'iv',nil,TLSAeadNonceSize);
  Move(lIV[0],lNonce[0],TLSAeadNonceSize);
  lAead.Init(aSuite,lKey);
  lLen:=Length(aInner)+TLSAeadTagSize;
  Result:=nil;
  SetLength(Result,TLSRecordHeaderSize+lLen);
  Result[0]:=TLSContentApplicationData;
  Result[1]:=3;
  Result[2]:=3;
  Result[3]:=Byte(lLen shr 8);
  Result[4]:=Byte(lLen);
  lAead.Seal(lNonce,@Result[0],TLSRecordHeaderSize,PByte(aInner),Length(aInner),@Result[TLSRecordHeaderSize]);
end;


// Open the single record aRecord with GCipher.
function OpenRecord(const aRecord: TBytes; out aType: Byte; out aContent: TBytes): Boolean;

begin
  Move(aRecord[0],GHeader[0],TLSRecordHeaderSize);
  GBody:=Copy(aRecord,TLSRecordHeaderSize,MaxInt);
  Result:=GCipher.Open(GHeader,PByte(GBody),Length(GBody),aType,aContent);
end;


// Read 3 bytes from GReader.
procedure ReadPastEnd;

begin
  GReader.ReadU24;
end;


// Read a 16-bit vector from GReader.
procedure VectorPastEnd;

begin
  GReader.ReadVector(2);
end;


// Check that GReader is at its end.
procedure ExpectEndFails;

begin
  GReader.ExpectEnd;
end;


// Close an 8-bit vector holding 256 bytes.
procedure EndLongVector;

var
  lPos: SizeInt;

begin
  GWriter.Init;
  lPos:=GWriter.BeginVector(1);
  GWriter.AddBytes(PByte(StringOfChar('x',256)),256);
  GWriter.EndVector(lPos,1);
end;


// Take the next record from GQueue.
procedure NextOverflow;

var
  lHeader: TTLSRecordHeader;
  lBody: TBytes;

begin
  TLSNextRecord(GQueue,lHeader,lBody);
end;


// Open a record whose inner plaintext is all zero.
procedure OpenAllZero;

var
  lType: Byte;
  lContent: TBytes;

begin
  OpenRecord(SealInner(tcsAES128GCMSHA256,HexStrToBytes(StringOfChar('1',64)),TBytes.Create(0,0,0)),lType,lContent);
end;


// Open a record whose inner plaintext is 2^14+2 bytes.
procedure OpenTooLong;

var
  lType: Byte;
  lContent, lInner: TBytes;

begin
  lInner:=nil;
  SetLength(lInner,TLSMaxPlaintext+2);
  lInner[0]:=TLSContentApplicationData;
  OpenRecord(SealInner(tcsAES128GCMSHA256,HexStrToBytes(StringOfChar('1',64)),lInner),lType,lContent);
end;


// Take the next message from GAssembler.
procedure NextTooLong;

var
  lMessage: TBytes;

begin
  GAssembler.NextMessage(lMessage);
end;


procedure TTestTLSRecordLayer.ExpectError(aAlert: Byte; const aMessage: String; aProc: TProcedure);

begin
  try
    aProc();
    Fail(aMessage+': ETLSError expected');
  except
    on E: ETLSError do
      AssertEquals(aMessage+': alert',TLSAlertName(aAlert),TLSAlertName(E.Alert));
  end;
end;


procedure TTestTLSRecordLayer.TestReader;

var
  lData: TBytes;
  lVector: TTLSReader;

begin
  lData:=HexStrToBytes('01020304050600020a0b0c');
  GReader.Init(PByte(lData),Length(lData));
  AssertEquals('U8',1,GReader.ReadU8);
  AssertEquals('U16',$0203,GReader.ReadU16);
  AssertEquals('U24',$040506,GReader.ReadU24);
  lVector:=GReader.ReadVector(2);
  AssertEquals('Vector length',2,lVector.Remaining);
  AssertEquals('Vector bytes','0a0b',Hex(lVector.ReadBytes(2)));
  AssertTrue('Vector at end',lVector.AtEnd);
  AssertEquals('Remaining',1,GReader.Remaining);
  AssertEquals('Last byte',$0C,GReader.ReadU8);
  GReader.ExpectEnd;
end;


procedure TTestTLSRecordLayer.TestReaderBounds;

var
  lData: TBytes;

begin
  lData:=HexStrToBytes('0102');
  GReader.Init(PByte(lData),Length(lData));
  ExpectError(TLSAlertDecodeError,'U24 from 2 bytes',@ReadPastEnd);
  lData:=HexStrToBytes('000301');
  GReader.Init(PByte(lData),Length(lData));
  ExpectError(TLSAlertDecodeError,'Vector longer than the data',@VectorPastEnd);
  GReader.Init(PByte(lData),Length(lData));
  ExpectError(TLSAlertDecodeError,'Trailing bytes',@ExpectEndFails);
end;


procedure TTestTLSRecordLayer.TestWriterVectors;

var
  lOuter, lInner: SizeInt;

begin
  GWriter.Init;
  GWriter.AddU8(1);
  lOuter:=GWriter.BeginVector(3);
  lInner:=GWriter.BeginVector(2);
  GWriter.AddU16($ABCD);
  GWriter.AddU24($010203);
  GWriter.EndVector(lInner,2);
  lInner:=GWriter.BeginVector(1);
  GWriter.EndVector(lInner,1);
  GWriter.EndVector(lOuter,3);
  AssertEquals('Nested vectors','01000008'+'0005abcd010203'+'00',Hex(GWriter.Data));
  AssertEquals('Length',12,GWriter.Length);
end;


procedure TTestTLSRecordLayer.TestWriterVectorTooLong;

begin
  ExpectError(TLSAlertInternalError,'256 bytes in an 8-bit vector',@EndLongVector);
end;


procedure TTestTLSRecordLayer.TestByteQueue;

var
  lQueue: TTLSByteQueue;
  lBuffer: array[0..9] of Byte;
  I: Integer;

begin
  lQueue:=TTLSByteQueue.Create;
  try
    for I:=0 to 999 do
      begin
      lBuffer[0]:=Byte(I);
      lQueue.Append(@lBuffer[0],1);
      if Odd(I) then
        begin
        AssertEquals('Read one',1,lQueue.Read(@lBuffer[1],1));
        AssertEquals('FIFO order',Byte(I div 2),lBuffer[1]);
        end;
      end;
    AssertEquals('Half left',500,lQueue.Count);
    AssertEquals('Peek',$F4,lQueue.Peek^);
    lQueue.Consume(499);
    AssertEquals('One left',1,lQueue.Count);
    AssertEquals('TakeAll','e7',Hex(lQueue.TakeAll));
    AssertEquals('Empty',0,lQueue.Count);
    AssertTrue('Peek on empty',lQueue.Peek=nil);
    AssertEquals('Read from empty',0,lQueue.Read(@lBuffer[0],10));
  finally
    lQueue.Free;
  end;
end;


procedure TTestTLSRecordLayer.TestNextRecord;

var
  lHeader: TTLSRecordHeader;
  lBody: TBytes;

begin
  GQueue:=TTLSByteQueue.Create;
  try
    GQueue.Append(HexStrToBytes('16030100'));
    AssertFalse('Incomplete header',TLSNextRecord(GQueue,lHeader,lBody));
    GQueue.Append(HexStrToBytes('0301'));
    AssertFalse('Incomplete body',TLSNextRecord(GQueue,lHeader,lBody));
    GQueue.Append(HexStrToBytes('0203'+'15030300020100'));
    AssertTrue('First record',TLSNextRecord(GQueue,lHeader,lBody));
    AssertEquals('Type',TLSContentHandshake,lHeader[0]);
    AssertEquals('Body','010203',Hex(lBody));
    AssertTrue('Second record',TLSNextRecord(GQueue,lHeader,lBody));
    AssertEquals('Alert body','0100',Hex(lBody));
    AssertEquals('Queue empty',0,GQueue.Count);
  finally
    FreeAndNil(GQueue);
  end;
end;


procedure TTestTLSRecordLayer.TestNextRecordOverflow;

var
  lHeader: TTLSRecordHeader;
  lBody: TBytes;

begin
  GQueue:=TTLSByteQueue.Create;
  try
    GQueue.Append(HexStrToBytes('1703034100'));
    AssertFalse('2^14+256 is allowed',TLSNextRecord(GQueue,lHeader,lBody));
    GQueue.Clear;
    GQueue.Append(HexStrToBytes('1703034101'));
    ExpectError(TLSAlertRecordOverflow,'2^14+257',@NextOverflow);
  finally
    FreeAndNil(GQueue);
  end;
end;


procedure TTestTLSRecordLayer.TestPlainRecord;

var
  lQueue: TTLSByteQueue;

begin
  lQueue:=TTLSByteQueue.Create;
  try
    TLSWritePlainRecord(TLSContentAlert,PByte(TBytes.Create(2,40)),2,lQueue);
    AssertEquals('Alert record','15030300020228',Hex(lQueue.TakeAll));
  finally
    lQueue.Free;
  end;
end;


procedure TTestTLSRecordLayer.TestRoundTripAllSuites;

var
  lWriter, lReader: TTLSRecordCipher;
  lQueue: TTLSByteQueue;
  lSecret, lData, lContent: TBytes;
  lHeader: TTLSRecordHeader;
  lBody: TBytes;
  lType: Byte;
  S: TTLSCipherSuite;
  I: Integer;

begin
  lWriter:=TTLSRecordCipher.Create;
  lReader:=TTLSRecordCipher.Create;
  lQueue:=TTLSByteQueue.Create;
  try
    for S in TTLSCipherSuite do
      begin
      lSecret:=TTLS.Hash(TLSCipherSuiteHash(S),HexStrToBytes('0102'));
      lWriter.SetSecret(S,lSecret);
      lReader.SetSecret(S,lSecret);
      for I:=0 to 2 do
        begin
        lData:=TTLS.Hash(thaSHA384,TBytes.Create(Byte(I)));
        SetLength(lData,I*5000);
        lWriter.Seal(TLSContentApplicationData,PByte(lData),Length(lData),lQueue);
        AssertTrue('Record available',TLSNextRecord(lQueue,lHeader,lBody));
        AssertEquals('Outer type',TLSContentApplicationData,lHeader[0]);
        AssertTrue('Opens',lReader.Open(lHeader,PByte(lBody),Length(lBody),lType,lContent));
        AssertEquals('Inner type',TLSContentApplicationData,lType);
        AssertEquals('Content',Hex(lData),Hex(lContent));
        end;
      AssertEquals('Writer sequence',3,lWriter.Sequence);
      AssertEquals('Reader sequence',3,lReader.Sequence);
      end;
  finally
    lQueue.Free;
    lReader.Free;
    lWriter.Free;
  end;
end;


procedure TTestTLSRecordLayer.TestPaddingRemoved;

var
  lSecret, lContent: TBytes;
  lType: Byte;

begin
  lSecret:=HexStrToBytes(StringOfChar('1',64));
  GCipher:=TTLSRecordCipher.Create;
  try
    GCipher.SetSecret(tcsChaCha20Poly1305SHA256,lSecret);
    AssertTrue('Opens',OpenRecord(SealInner(tcsChaCha20Poly1305SHA256,lSecret,
      HexStrToBytes('aabb0017000000000000')),lType,lContent));
    AssertEquals('Content keeps its zero byte','aabb00',Hex(lContent));
    AssertEquals('Type before the padding',TLSContentApplicationData,lType);
  finally
    FreeAndNil(GCipher);
  end;
end;


procedure TTestTLSRecordLayer.TestNoContentType;

begin
  GCipher:=TTLSRecordCipher.Create;
  try
    GCipher.SetSecret(tcsAES128GCMSHA256,HexStrToBytes(StringOfChar('1',64)));
    ExpectError(TLSAlertUnexpectedMessage,'Inner plaintext of zeros',@OpenAllZero);
  finally
    FreeAndNil(GCipher);
  end;
end;


procedure TTestTLSRecordLayer.TestInnerPlaintextTooLong;

begin
  GCipher:=TTLSRecordCipher.Create;
  try
    GCipher.SetSecret(tcsAES128GCMSHA256,HexStrToBytes(StringOfChar('1',64)));
    ExpectError(TLSAlertRecordOverflow,'Inner plaintext of 2^14+2 bytes',@OpenTooLong);
  finally
    FreeAndNil(GCipher);
  end;
end;


procedure TTestTLSRecordLayer.TestShortRecord;

var
  lType: Byte;
  lContent: TBytes;

begin
  GCipher:=TTLSRecordCipher.Create;
  try
    GCipher.SetSecret(tcsAES128GCMSHA256,HexStrToBytes(StringOfChar('1',64)));
    AssertFalse('Body shorter than tag and type',OpenRecord(HexStrToBytes('1703030010'+StringOfChar('0',32)),lType,lContent));
    AssertEquals('Sequence unchanged',0,GCipher.Sequence);
  finally
    FreeAndNil(GCipher);
  end;
end;


procedure TTestTLSRecordLayer.TestNonce;

var
  lSecret, lInner, lRecord, lIV, lKey, lExpected: TBytes;
  lAead: TTLSAead;
  lNonce: TTLSNonce;
  lQueue: TTLSByteQueue;
  I: Integer;

begin
  lSecret:=HexStrToBytes(StringOfChar('2',64));
  lQueue:=TTLSByteQueue.Create;
  GCipher:=TTLSRecordCipher.Create;
  try
    GCipher.SetSecret(tcsAES128GCMSHA256,lSecret);
    for I:=0 to 256 do
      GCipher.Seal(TLSContentApplicationData,nil,0,lQueue);
    lRecord:=lQueue.TakeAll;
    lRecord:=Copy(lRecord,Length(lRecord)-22,22);
    lKey:=TTLS.HkdfExpandLabel(thaSHA256,lSecret,'key',nil,16);
    lIV:=TTLS.HkdfExpandLabel(thaSHA256,lSecret,'iv',nil,12);
    Move(lIV[0],lNonce[0],12);
    lNonce[10]:=lNonce[10] xor 1;
    lAead.Init(tcsAES128GCMSHA256,lKey);
    lInner:=TBytes.Create(TLSContentApplicationData);
    SetLength(lExpected,17);
    lAead.Seal(lNonce,@lRecord[0],5,PByte(lInner),1,PByte(lExpected));
    AssertEquals('Record 256 uses IV xor 0x100',Hex(lExpected),Hex(Copy(lRecord,5,17)));
  finally
    FreeAndNil(GCipher);
    lQueue.Free;
  end;
end;


procedure TTestTLSRecordLayer.TestUpdateSecret;

var
  lSecret: TBytes;
  lQueue: TTLSByteQueue;

begin
  lSecret:=HexStrToBytes(StringOfChar('3',96));
  lQueue:=TTLSByteQueue.Create;
  GCipher:=TTLSRecordCipher.Create;
  try
    GCipher.SetSecret(tcsAES256GCMSHA384,lSecret);
    GCipher.Seal(TLSContentApplicationData,nil,0,lQueue);
    GCipher.UpdateSecret;
    AssertEquals('Next secret',Hex(TTLS.HkdfExpandLabel(thaSHA384,lSecret,'traffic upd',nil,48)),Hex(GCipher.Secret));
    AssertEquals('Sequence reset',0,GCipher.Sequence);
    GCipher.Clear;
    AssertFalse('Inactive after Clear',GCipher.Active);
    AssertEquals('Secret wiped',0,Length(GCipher.Secret));
  finally
    FreeAndNil(GCipher);
    lQueue.Free;
  end;
end;


procedure TTestTLSRecordLayer.TestHandshakeAssembler;

var
  lAssembler: TTLSHandshakeAssembler;
  lData, lMessage: TBytes;

begin
  lAssembler:=TTLSHandshakeAssembler.Create;
  try
    lData:=HexStrToBytes('0100000301020314000001ff');
    lAssembler.Append(PByte(lData),2);
    AssertFalse('Partial header',lAssembler.NextMessage(lMessage));
    lAssembler.Append(@lData[2],4);
    AssertFalse('Partial body',lAssembler.NextMessage(lMessage));
    AssertFalse('Not empty',lAssembler.IsEmpty);
    lAssembler.Append(@lData[6],Length(lData)-6);
    AssertTrue('First message',lAssembler.NextMessage(lMessage));
    AssertEquals('First','01000003010203',Hex(lMessage));
    AssertTrue('Second message',lAssembler.NextMessage(lMessage));
    AssertEquals('Second','14000001ff',Hex(lMessage));
    AssertTrue('Empty',lAssembler.IsEmpty);
  finally
    lAssembler.Free;
  end;
end;


procedure TTestTLSRecordLayer.TestHandshakeTooLong;

var
  lData: TBytes;

begin
  GAssembler:=TTLSHandshakeAssembler.Create;
  try
    lData:=HexStrToBytes('01010001');
    GAssembler.Append(PByte(lData),4);
    ExpectError(TLSAlertIllegalParameter,'Message over 64 KiB',@NextTooLong);
  finally
    FreeAndNil(GAssembler);
  end;
end;


procedure TTestTLSRecordLayer.TestAlertNames;

begin
  AssertEquals('close_notify','close_notify',TLSAlertName(TLSAlertCloseNotify));
  AssertEquals('handshake_failure','handshake_failure',TLSAlertName(TLSAlertHandshakeFailure));
  AssertEquals('Unknown alert','alert 200',TLSAlertName(200));
end;


initialization
  RegisterTest(TTestTLSRecordLayer);
end.
