{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    Tests for Http3.Frames, Http3.Qpack and the request validation of Http3.Request.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit uth3frames;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, fpcunit, testregistry, FpQuic.Buffers, Http3.Consts, Http3.Frames, Http3.Qpack, Http3.Request;

type
  TTestH3Frames = class(TTestCase)
  private
    procedure ExpectError(aCode: QWord; const aData: TBytes; aKind: Integer);
  published
    procedure TestFrameRoundTrip;
    procedure TestIncompleteFrames;
    procedure TestFrameTooLarge;
    procedure TestVarInt;
    procedure TestSettings;
    procedure TestSettingsErrors;
    procedure TestIdPayload;
    procedure TestReservedTypes;
  end;

  TTestQpack = class(TTestCase)
  private
    procedure ExpectFail(const aHex: String);
  published
    procedure TestRfcExample;
    procedure TestStaticExact;
    procedure TestLiteralNames;
    procedure TestHuffman;
    procedure TestLongValues;
    procedure TestRoundTrip;
    procedure TestDynamicReferences;
    procedure TestMalformed;
    procedure TestSizeLimit;
  end;

  TTestH3Validation = class(TTestCase)
  private
    procedure ExpectInvalid(const aFields: TH3Fields);
  published
    procedure TestValidRequest;
    procedure TestInvalidRequests;
    procedure TestSafeMethods;
    procedure TestRequestFields;
  end;

implementation

{ TTestH3Frames }

procedure TTestH3Frames.ExpectError(aCode: QWord; const aData: TBytes; aKind: Integer);

begin
  try
    case aKind of
      0: H3DecodeSettings(aData);
      1: H3DecodeIdPayload(aData);
    end;
    Fail('Error expected');
  except
    on E: EHTTP3Error do
      AssertEquals('Error code',aCode,E.ErrorCode);
  end;
end;


procedure TTestH3Frames.TestFrameRoundTrip;

var
  lBuffer: TBytes;
  lFrame: TH3Frame;

begin
  lBuffer:=Concat(H3EncodeFrame(H3_FRAME_HEADERS,QuicHexToBytes('0102')),H3EncodeFrame($21,nil));
  AssertEquals('Encoding','01020102',QuicBytesToHex(Copy(lBuffer,0,4)));
  AssertTrue('First frame',H3TakeFrame(lBuffer,lFrame,100));
  AssertEquals('Type',H3_FRAME_HEADERS,lFrame.FrameType);
  AssertEquals('Payload','0102',QuicBytesToHex(lFrame.Payload));
  AssertTrue('Second frame',H3TakeFrame(lBuffer,lFrame,100));
  AssertEquals('Unknown type',$21,lFrame.FrameType);
  AssertEquals('Empty payload',0,Length(lFrame.Payload));
  AssertEquals('Buffer consumed',0,Length(lBuffer));
end;


procedure TTestH3Frames.TestIncompleteFrames;

var
  lBuffer: TBytes;
  lFrame: TH3Frame;

begin
  lBuffer:=nil;
  AssertFalse('Empty buffer',H3TakeFrame(lBuffer,lFrame,100));
  lBuffer:=QuicHexToBytes('40');
  AssertFalse('Partial type',H3TakeFrame(lBuffer,lFrame,100));
  lBuffer:=QuicHexToBytes('01');
  AssertFalse('No length',H3TakeFrame(lBuffer,lFrame,100));
  lBuffer:=QuicHexToBytes('010301');
  AssertFalse('Partial payload',H3TakeFrame(lBuffer,lFrame,100));
  AssertEquals('Buffer kept',3,Length(lBuffer));
end;


procedure TTestH3Frames.TestFrameTooLarge;

var
  lBuffer: TBytes;
  lFrame: TH3Frame;

begin
  lBuffer:=QuicHexToBytes('004064');
  try
    H3TakeFrame(lBuffer,lFrame,10);
    Fail('Too large');
  except
    on E: EHTTP3Error do
      AssertEquals('H3_EXCESSIVE_LOAD',H3_EXCESSIVE_LOAD,E.ErrorCode);
  end;
end;


procedure TTestH3Frames.TestVarInt;

var
  lBuffer: TBytes;
  lValue: QWord;

begin
  lBuffer:=Concat(H3EncodeVarInt(1000),QuicHexToBytes('ff'));
  AssertTrue('Complete',H3TakeVarInt(lBuffer,lValue));
  AssertEquals('Value',1000,lValue);
  AssertFalse('Incomplete',H3TakeVarInt(lBuffer,lValue));
  AssertEquals('Kept',1,Length(lBuffer));
end;


procedure TTestH3Frames.TestSettings;

var
  lSettings: TH3Settings;

begin
  lSettings:=H3DefaultSettings;
  AssertEquals('Unlimited',High(QWord),H3DecodeSettings(H3EncodeSettings(lSettings)).MaxFieldSectionSize);
  lSettings.MaxFieldSectionSize:=4096;
  lSettings.QpackMaxTableCapacity:=100;
  lSettings.QpackBlockedStreams:=5;
  lSettings:=H3DecodeSettings(Concat(H3EncodeSettings(lSettings),QuicHexToBytes('2101')));
  AssertEquals('Field section size',4096,lSettings.MaxFieldSectionSize);
  AssertEquals('Table capacity',100,lSettings.QpackMaxTableCapacity);
  AssertEquals('Blocked streams',5,lSettings.QpackBlockedStreams);
end;


procedure TTestH3Frames.TestSettingsErrors;

begin
  ExpectError(H3_SETTINGS_ERROR,QuicHexToBytes('01000100'),0);
  ExpectError(H3_SETTINGS_ERROR,QuicHexToBytes('0200'),0);
  ExpectError(H3_FRAME_ERROR,QuicHexToBytes('01'),0);
end;


procedure TTestH3Frames.TestIdPayload;

begin
  AssertEquals('Id',4,H3DecodeIdPayload(QuicHexToBytes('04')));
  ExpectError(H3_FRAME_ERROR,nil,1);
  ExpectError(H3_FRAME_ERROR,QuicHexToBytes('0404'),1);
end;


procedure TTestH3Frames.TestReservedTypes;

begin
  AssertTrue('PRIORITY',H3IsReservedFrameType($02));
  AssertTrue('PING',H3IsReservedFrameType($06));
  AssertTrue('WINDOW_UPDATE',H3IsReservedFrameType($08));
  AssertTrue('CONTINUATION',H3IsReservedFrameType($09));
  AssertFalse('DATA',H3IsReservedFrameType(H3_FRAME_DATA));
end;


{ TTestQpack }

procedure TTestQpack.ExpectFail(const aHex: String);

begin
  try
    QpackDecodeFieldSection(QuicHexToBytes(aHex),High(QWord));
    Fail('Decoding must fail: '+aHex);
  except
    on E: EHTTP3Error do
      AssertEquals('QPACK_DECOMPRESSION_FAILED',QPACK_DECOMPRESSION_FAILED,E.ErrorCode);
  end;
end;


procedure TTestQpack.TestRfcExample;

var
  lFields: TH3Fields;

begin
  lFields:=QpackDecodeFieldSection(QuicHexToBytes('0000510b2f696e6465782e68746d6c'),High(QWord));
  AssertEquals('One field',1,Length(lFields));
  AssertEquals('Name',':path',lFields[0].Name);
  AssertEquals('Value','/index.html',lFields[0].Value);
  AssertEquals('Encoder round trip','/index.html',QpackDecodeFieldSection(
    QpackEncodeFieldSection([H3Field(':path','/index.html')]),High(QWord))[0].Value);
end;


procedure TTestQpack.TestStaticExact;

begin
  AssertEquals(':method GET','0000d1',QuicBytesToHex(QpackEncodeFieldSection([H3Field(':method','GET')])));
  AssertEquals('Index 98 uses a continuation byte','0000ff23',
    QuicBytesToHex(QpackEncodeFieldSection([H3Field('x-frame-options','sameorigin')])));
end;


procedure TTestQpack.TestLiteralNames;

var
  lFields: TH3Fields;

begin
  lFields:=QpackDecodeFieldSection(QpackEncodeFieldSection([H3Field('x-a',''),H3Field('x-custom-header','v')]),
    High(QWord));
  AssertEquals('Short literal name','x-a',lFields[0].Name);
  AssertEquals('Empty value','',lFields[0].Value);
  AssertEquals('Huffman literal name','x-custom-header',lFields[1].Name);
  AssertEquals('Value','v',lFields[1].Value);
end;


procedure TTestQpack.TestHuffman;

var
  lData: TBytes;

begin
  lData:=QpackEncodeFieldSection([H3Field(':authority','www.example.com')]);
  AssertEquals('Huffman flag set',$80,lData[3] and $80);
  AssertEquals('Decoded','www.example.com',QpackDecodeFieldSection(lData,High(QWord))[0].Value);
end;


procedure TTestQpack.TestLongValues;

var
  lValue: RawByteString;
  lFields: TH3Fields;

begin
  lValue:=StringOfChar('~',300);
  lFields:=QpackDecodeFieldSection(QpackEncodeFieldSection([H3Field('x-long',lValue),H3Field(':path',lValue)]),
    High(QWord));
  AssertEquals('Literal name, long value',lValue,lFields[0].Value);
  AssertEquals('Name reference, long value',lValue,lFields[1].Value);
end;


procedure TTestQpack.TestRoundTrip;

var
  lIn, lOut: TH3Fields;
  I: Integer;

begin
  lIn:=[H3Field(':method','POST'),H3Field(':scheme','https'),H3Field(':path','/a?b=c'),
    H3Field(':authority','localhost'),H3Field('content-type','application/json'),H3Field('accept','text/plain'),
    H3Field('cookie','a=1')];
  lOut:=QpackDecodeFieldSection(QpackEncodeFieldSection(lIn),High(QWord));
  AssertEquals('Count',Length(lIn),Length(lOut));
  for I:=0 to High(lIn) do
    begin
    AssertEquals('Name',lIn[I].Name,lOut[I].Name);
    AssertEquals('Value',lIn[I].Value,lOut[I].Value);
    end;
end;


procedure TTestQpack.TestDynamicReferences;

begin
  ExpectFail('0100');
  ExpectFail('000080');
  ExpectFail('00004000');
  ExpectFail('000010');
  ExpectFail('000000');
end;


procedure TTestQpack.TestMalformed;

begin
  ExpectFail('');
  ExpectFail('0000ff');
  ExpectFail('0000ff6f');
  ExpectFail('00005f60');
  ExpectFail('0000510b2f');
  ExpectFail('000051ff');
  ExpectFail('00005184ffffffff');
  ExpectFail('0000ffffffffffffffffffffff01');
end;


procedure TTestQpack.TestSizeLimit;

begin
  try
    QpackDecodeFieldSection(QpackEncodeFieldSection([H3Field('x-a','12345')]),39);
    Fail('Too large');
  except
    on E: EHTTP3Error do
      AssertEquals('H3_EXCESSIVE_LOAD',H3_EXCESSIVE_LOAD,E.ErrorCode);
  end;
  AssertEquals('Fits',1,Length(QpackDecodeFieldSection(QpackEncodeFieldSection([H3Field('x-a','12345')]),40)));
end;


{ TTestH3Validation }

function RequestFields: TH3Fields;

begin
  Result:=[H3Field(':method','GET'),H3Field(':scheme','https'),H3Field(':authority','localhost'),
    H3Field(':path','/'),H3Field('te','trailers')];
end;


procedure TTestH3Validation.ExpectInvalid(const aFields: TH3Fields);

begin
  try
    H3ValidateRequestFields(aFields);
    Fail('Invalid request accepted');
  except
    on E: EHTTP3Error do
      AssertEquals('H3_MESSAGE_ERROR',H3_MESSAGE_ERROR,E.ErrorCode);
  end;
end;


procedure TTestH3Validation.TestValidRequest;

begin
  H3ValidateRequestFields(RequestFields);
end;


procedure TTestH3Validation.TestInvalidRequests;

begin
  ExpectInvalid(Concat(RequestFields,[H3Field('X-Upper','1')]));
  ExpectInvalid([H3Field(':method','GET'),H3Field(':method','GET')]);
  ExpectInvalid(Concat(RequestFields,[H3Field(':protocol','x')]));
  ExpectInvalid([H3Field('accept','*/*'),H3Field(':method','GET')]);
  ExpectInvalid(Concat(RequestFields,[H3Field('connection','close')]));
  ExpectInvalid(Concat(RequestFields,[H3Field('te','gzip')]));
  ExpectInvalid([H3Field(':method','GET'),H3Field(':scheme','https')]);
  ExpectInvalid([H3Field(':method','GET'),H3Field(':scheme','https'),H3Field(':path','')]);
end;


procedure TTestH3Validation.TestSafeMethods;

begin
  AssertTrue('GET',H3IsSafeMethod('GET'));
  AssertTrue('HEAD',H3IsSafeMethod('HEAD'));
  AssertTrue('OPTIONS',H3IsSafeMethod('OPTIONS'));
  AssertFalse('POST',H3IsSafeMethod('POST'));
end;


procedure TTestH3Validation.TestRequestFields;

var
  lRequest: TH3Request;

begin
  lRequest:=TH3Request.CreateFromFields([H3Field(':method','POST'),H3Field(':scheme','https'),
    H3Field(':authority','example.org'),H3Field(':path','/dir/file?x=1'),H3Field('cookie','a=1'),
    H3Field('cookie','b=2'),H3Field('content-type','text/plain'),H3Field('x-extra','yes')],
    QuicHexToBytes('414243'));
  try
    AssertEquals('Method','POST',lRequest.Method);
    AssertEquals('URL','/dir/file?x=1',lRequest.URL);
    AssertEquals('Path info','/dir/file',lRequest.PathInfo);
    AssertEquals('Host','example.org',lRequest.Host);
    AssertEquals('Version','3',lRequest.HttpVersion);
    AssertEquals('First cookie','1',lRequest.CookieFields.Values['a']);
    AssertEquals('Second cookie','2',lRequest.CookieFields.Values['b']);
    AssertEquals('Custom field','yes',lRequest.GetFieldByName('x-extra'));
    AssertEquals('Query','1',lRequest.QueryFields.Values['x']);
    AssertEquals('Body','ABC',lRequest.Content);
  finally
    lRequest.Free;
  end;
  lRequest:=TH3Request.CreateFromFields([H3Field(':method','GET'),H3Field(':scheme','https'),
    H3Field(':path','/')],nil);
  try
    AssertEquals('Root path info','',lRequest.PathInfo);
  finally
    lRequest.Free;
  end;
end;


initialization
  RegisterTests([TTestH3Frames,TTestQpack,TTestH3Validation]);
end.
