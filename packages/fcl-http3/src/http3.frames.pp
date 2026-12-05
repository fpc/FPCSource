{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    HTTP/3 frame encoding and decoding (RFC 9114 section 7) and SETTINGS handling.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit Http3.Frames;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, FpQuic.Consts, FpQuic.Buffers, Http3.Consts;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, FpQuic.Consts, FpQuic.Buffers, Http3.Consts;
{$ENDIF FPC_DOTTEDUNITS}

type
  // A complete HTTP/3 frame.
  TH3Frame = record
    FrameType: QWord;
    Payload: TBytes;
  end;

  // HTTP/3 settings of one endpoint.
  TH3Settings = record
    QpackMaxTableCapacity: QWord;
    // High(QWord) when unlimited.
    MaxFieldSectionSize: QWord;
    QpackBlockedStreams: QWord;
  end;

// Encodes a frame of type aType with aPayload.
function H3EncodeFrame(aType: QWord; const aPayload: TBytes): TBytes;

// Encodes a variable-length integer.
function H3EncodeVarInt(aValue: QWord): TBytes;

// Removes a variable-length integer from the start of aBuffer; False when aBuffer holds only part of it.
function H3TakeVarInt(var aBuffer: TBytes; out aValue: QWord): Boolean;

// Removes the first complete frame from aBuffer; False when more data is needed.
// Raises EHTTP3Error(H3_EXCESSIVE_LOAD) when the payload is larger than aMaxPayload.
function H3TakeFrame(var aBuffer: TBytes; out aFrame: TH3Frame; aMaxPayload: QWord): Boolean;

// Settings with the default values of RFC 9114 and RFC 9204.
function H3DefaultSettings: TH3Settings;

// Encodes the payload of a SETTINGS frame.
function H3EncodeSettings(const aSettings: TH3Settings): TBytes;

// Decodes the payload of a SETTINGS frame; unknown settings are ignored.
// Raises EHTTP3Error with H3_SETTINGS_ERROR for duplicate or HTTP/2 settings, H3_FRAME_ERROR when malformed.
function H3DecodeSettings(const aPayload: TBytes): TH3Settings;

// Decodes a payload made of exactly one variable-length integer (GOAWAY, MAX_PUSH_ID, CANCEL_PUSH).
// Raises EHTTP3Error(H3_FRAME_ERROR) when malformed.
function H3DecodeIdPayload(const aPayload: TBytes): QWord;

// True for the HTTP/2 frame types that HTTP/3 reserves (RFC 9114 section 11.2.1).
function H3IsReservedFrameType(aType: QWord): Boolean;

implementation

function H3EncodeVarInt(aValue: QWord): TBytes;

var
  lWriter: TQuicWriter;

begin
  lWriter.Init;
  lWriter.WriteVarInt(aValue);
  Result:=lWriter.ToBytes;
end;


function H3EncodeFrame(aType: QWord; const aPayload: TBytes): TBytes;

var
  lWriter: TQuicWriter;

begin
  lWriter.Init;
  lWriter.WriteVarInt(aType);
  lWriter.WriteVarBytes(aPayload);
  Result:=lWriter.ToBytes;
end;


// Number of bytes of the variable-length integer starting with aFirst.
function VarIntLength(aFirst: Byte): Integer;

begin
  Result:=1 shl (aFirst shr 6);
end;


// Reads a variable-length integer at aOffset of aBuffer; False when incomplete.
function PeekVarInt(const aBuffer: TBytes; var aOffset: Integer; out aValue: QWord): Boolean;

var
  lReader: TQuicReader;

begin
  aValue:=0;
  Result:=(aOffset<Length(aBuffer)) and (aOffset+VarIntLength(aBuffer[aOffset])<=Length(aBuffer));
  if not Result then
    Exit;
  lReader.Init(@aBuffer[aOffset],Length(aBuffer)-aOffset);
  aValue:=lReader.ReadVarInt;
  Inc(aOffset,VarIntLength(aBuffer[aOffset]));
end;


function H3TakeVarInt(var aBuffer: TBytes; out aValue: QWord): Boolean;

var
  lOffset: Integer;

begin
  lOffset:=0;
  Result:=PeekVarInt(aBuffer,lOffset,aValue);
  if Result then
    Delete(aBuffer,0,lOffset);
end;


function H3TakeFrame(var aBuffer: TBytes; out aFrame: TH3Frame; aMaxPayload: QWord): Boolean;

var
  lOffset: Integer;
  lLength: QWord;

begin
  aFrame:=Default(TH3Frame);
  lOffset:=0;
  Result:=PeekVarInt(aBuffer,lOffset,aFrame.FrameType) and PeekVarInt(aBuffer,lOffset,lLength);
  if not Result then
    Exit;
  if lLength>aMaxPayload then
    raise EHTTP3Error.CreateCode(H3_EXCESSIVE_LOAD,'Frame too large');
  Result:=QWord(Length(aBuffer)-lOffset)>=lLength;
  if not Result then
    Exit;
  aFrame.Payload:=Copy(aBuffer,lOffset,lLength);
  Delete(aBuffer,0,lOffset+Integer(lLength));
end;


function H3DefaultSettings: TH3Settings;

begin
  Result.QpackMaxTableCapacity:=0;
  Result.MaxFieldSectionSize:=High(QWord);
  Result.QpackBlockedStreams:=0;
end;


function H3EncodeSettings(const aSettings: TH3Settings): TBytes;

var
  lWriter: TQuicWriter;

begin
  lWriter.Init;
  lWriter.WriteVarInt(H3_SETTINGS_QPACK_MAX_TABLE_CAPACITY);
  lWriter.WriteVarInt(aSettings.QpackMaxTableCapacity);
  if aSettings.MaxFieldSectionSize<=QUIC_MAX_VARINT then
    begin
    lWriter.WriteVarInt(H3_SETTINGS_MAX_FIELD_SECTION_SIZE);
    lWriter.WriteVarInt(aSettings.MaxFieldSectionSize);
    end;
  lWriter.WriteVarInt(H3_SETTINGS_QPACK_BLOCKED_STREAMS);
  lWriter.WriteVarInt(aSettings.QpackBlockedStreams);
  Result:=lWriter.ToBytes;
end;


function H3DecodeSettings(const aPayload: TBytes): TH3Settings;

var
  lReader: TQuicReader;
  lSeen: array of QWord;
  lId, lValue, lPrevious: QWord;

begin
  Result:=H3DefaultSettings;
  lSeen:=nil;
  lReader.InitBytes(aPayload);
  while not lReader.EOF do
    begin
    try
      lId:=lReader.ReadVarInt;
      lValue:=lReader.ReadVarInt;
    except
      on EQuicError do
        raise EHTTP3Error.CreateCode(H3_FRAME_ERROR,'Malformed SETTINGS frame');
    end;
    for lPrevious in lSeen do
      if lPrevious=lId then
        raise EHTTP3Error.CreateCode(H3_SETTINGS_ERROR,'Duplicate setting');
    Insert(lId,lSeen,Length(lSeen));
    case lId of
      $02..$05:
        raise EHTTP3Error.CreateCode(H3_SETTINGS_ERROR,'HTTP/2 setting');
      H3_SETTINGS_QPACK_MAX_TABLE_CAPACITY:
        Result.QpackMaxTableCapacity:=lValue;
      H3_SETTINGS_MAX_FIELD_SECTION_SIZE:
        Result.MaxFieldSectionSize:=lValue;
      H3_SETTINGS_QPACK_BLOCKED_STREAMS:
        Result.QpackBlockedStreams:=lValue;
    end;
    end;
end;


function H3DecodeIdPayload(const aPayload: TBytes): QWord;

var
  lReader: TQuicReader;

begin
  lReader.InitBytes(aPayload);
  try
    Result:=lReader.ReadVarInt;
  except
    on EQuicError do
      raise EHTTP3Error.CreateCode(H3_FRAME_ERROR,'Malformed frame');
  end;
  if not lReader.EOF then
    raise EHTTP3Error.CreateCode(H3_FRAME_ERROR,'Malformed frame');
end;


function H3IsReservedFrameType(aType: QWord): Boolean;

begin
  Result:=(aType=$02) or (aType=$06) or (aType=$08) or (aType=$09);
end;


end.
