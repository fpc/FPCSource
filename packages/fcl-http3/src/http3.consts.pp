{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    HTTP/3 (RFC 9114) and QPACK (RFC 9204) constants and the HTTP/3 exception class.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit Http3.Consts;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

const
  H3_ALPN = 'h3';

  { Frame types (RFC 9114 section 7.2) }
  H3_FRAME_DATA = $00;
  H3_FRAME_HEADERS = $01;
  H3_FRAME_CANCEL_PUSH = $03;
  H3_FRAME_SETTINGS = $04;
  H3_FRAME_PUSH_PROMISE = $05;
  H3_FRAME_GOAWAY = $07;
  H3_FRAME_MAX_PUSH_ID = $0D;

  { Unidirectional stream types (RFC 9114 section 6.2, RFC 9204 section 4.2) }
  H3_STREAM_CONTROL = $00;
  H3_STREAM_PUSH = $01;
  H3_STREAM_QPACK_ENCODER = $02;
  H3_STREAM_QPACK_DECODER = $03;

  { Settings (RFC 9114 section 7.2.4.1, RFC 9204 section 5) }
  H3_SETTINGS_QPACK_MAX_TABLE_CAPACITY = $01;
  H3_SETTINGS_MAX_FIELD_SECTION_SIZE = $06;
  H3_SETTINGS_QPACK_BLOCKED_STREAMS = $07;

  { Error codes (RFC 9114 section 8.1, RFC 9204 section 6) }
  H3_NO_ERROR = $100;
  H3_GENERAL_PROTOCOL_ERROR = $101;
  H3_INTERNAL_ERROR = $102;
  H3_STREAM_CREATION_ERROR = $103;
  H3_CLOSED_CRITICAL_STREAM = $104;
  H3_FRAME_UNEXPECTED = $105;
  H3_FRAME_ERROR = $106;
  H3_EXCESSIVE_LOAD = $107;
  H3_ID_ERROR = $108;
  H3_SETTINGS_ERROR = $109;
  H3_MISSING_SETTINGS = $10A;
  H3_REQUEST_REJECTED = $10B;
  H3_REQUEST_CANCELLED = $10C;
  H3_REQUEST_INCOMPLETE = $10D;
  H3_MESSAGE_ERROR = $10E;
  H3_CONNECT_ERROR = $10F;
  H3_VERSION_FALLBACK = $110;
  QPACK_DECOMPRESSION_FAILED = $200;
  QPACK_ENCODER_STREAM_ERROR = $201;
  QPACK_DECODER_STREAM_ERROR = $202;

type
  // HTTP/3 error; ErrorCode is the application error code for the stream or the connection.
  EHTTP3Error = class(Exception)
  private
    FErrorCode: QWord;
  public
    // Creates the exception with an HTTP/3 or QPACK error code.
    constructor CreateCode(aErrorCode: QWord; const aMessage: String);
    // HTTP/3 or QPACK error code.
    property ErrorCode: QWord read FErrorCode;
  end;

implementation

constructor EHTTP3Error.CreateCode(aErrorCode: QWord; const aMessage: String);

begin
  inherited Create(aMessage);
  FErrorCode:=aErrorCode;
end;


end.
