{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    HTTP/3 requests and responses for the fcl-web server pipeline (TFPCustomHttpServer.HandleRequest).

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit Http3.Request;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, FpWeb.Http.Defs, FpWeb.Http.Server, FpQuic.Endpoint,
  Http3.Consts, Http3.Frames, Http3.Qpack;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, httpdefs, fphttpserver, FpQuic.Endpoint, Http3.Consts, Http3.Frames, Http3.Qpack;
{$ENDIF FPC_DOTTEDUNITS}

const
  // Largest DATA frame payload sent.
  H3MaxDataFrame = 65536;

type
  // Request received on an HTTP/3 request stream.
  TH3Request = class(TFPHTTPConnectionRequest)
  public
    // Fills the request from validated field lines (see H3ValidateRequestFields) and the body.
    constructor CreateFromFields(const aFields: TH3Fields; const aBody: TBytes);
  end;

  // Response written as HEADERS and DATA frames to an HTTP/3 request stream.
  TH3Response = class(TFPHTTPConnectionResponse)
  private
    FStream: TQuicStreamAdapter;
    procedure WriteFrame(aType: QWord; const aPayload: TBytes);
  protected
    procedure DoSendHeaders(Headers: TStrings); override;
    procedure DoSendContent; override;
  public
    // Creates the response to aRequest written to aStream, which the caller owns.
    constructor CreateH3(aRequest: TRequest; aStream: TQuicStreamAdapter);
    // Request stream of the response.
    property Stream: TQuicStreamAdapter read FStream;
  end;

// Checks the field lines of a request (RFC 9114 section 4.3.1); raises EHTTP3Error(H3_MESSAGE_ERROR) when malformed.
procedure H3ValidateRequestFields(const aFields: TH3Fields);

// True for methods that are safe to serve from early data: GET, HEAD and OPTIONS.
function H3IsSafeMethod(const aMethod: String): Boolean;

implementation

// True for header fields that HTTP/3 forbids (RFC 9114 section 4.2).
function IsConnectionField(const aName: RawByteString): Boolean;

begin
  Result:=(aName='connection') or (aName='keep-alive') or (aName='proxy-connection')
          or (aName='transfer-encoding') or (aName='upgrade');
end;


// Returns an H3_MESSAGE_ERROR exception with aMessage.
function Malformed(const aMessage: String): EHTTP3Error;

begin
  Result:=EHTTP3Error.CreateCode(H3_MESSAGE_ERROR,aMessage);
end;


procedure H3ValidateRequestFields(const aFields: TH3Fields);

var
  lField: TH3Field;
  lRegular: Boolean;
  lSeen: array of RawByteString;
  lPrevious: RawByteString;
  lMethod, lScheme, lPath: Boolean;
  lChar: AnsiChar;

begin
  lRegular:=False;
  lSeen:=nil;
  lMethod:=False;
  lScheme:=False;
  lPath:=False;
  for lField in aFields do
    begin
    for lChar in lField.Name do
      if lChar in ['A'..'Z'] then
        raise Malformed('Uppercase field name');
    if (lField.Name<>'') and (lField.Name[1]=':') then
      begin
      if lRegular then
        raise Malformed('Pseudo-header after regular field');
      for lPrevious in lSeen do
        if lPrevious=lField.Name then
          raise Malformed('Duplicate pseudo-header');
      Insert(lField.Name,lSeen,Length(lSeen));
      if lField.Name=':method' then
        lMethod:=True
      else if lField.Name=':scheme' then
        lScheme:=True
      else if lField.Name=':path' then
        lPath:=lField.Value<>''
      else if lField.Name<>':authority' then
        raise Malformed('Unknown pseudo-header');
      end
    else
      begin
      lRegular:=True;
      if IsConnectionField(lField.Name) or ((lField.Name='te') and (lField.Value<>'trailers')) then
        raise Malformed('Connection-specific field');
      end;
    end;
  if not (lMethod and lScheme and lPath) then
    raise Malformed('Missing pseudo-header');
end;


function H3IsSafeMethod(const aMethod: String): Boolean;

begin
  Result:=(aMethod='GET') or (aMethod='HEAD') or (aMethod='OPTIONS');
end;


{ TH3Request }

constructor TH3Request.CreateFromFields(const aFields: TH3Fields; const aBody: TBytes);

var
  lField: TH3Field;
  lCookie, lPath: String;
  P: Integer;

begin
  inherited Create;
  lCookie:='';
  for lField in aFields do
    if lField.Name=':method' then
      Method:=lField.Value
    else if lField.Name=':path' then
      URL:=lField.Value
    else if lField.Name=':authority' then
      Host:=lField.Value
    else if lField.Name=':scheme' then
      Continue
    else if lField.Name='cookie' then
      begin
      if lCookie<>'' then
        lCookie:=lCookie+'; ';
      lCookie:=lCookie+lField.Value;
      end
    else
      SetFieldByName(lField.Name,lField.Value);
  if lCookie<>'' then
    SetFieldByName('cookie',lCookie);
  HttpVersion:='3';
  lPath:=URL;
  P:=Pos('?',lPath);
  if P>0 then
    lPath:=Copy(lPath,1,P-1);
  if lPath='/' then
    lPath:='';
  PathInfo:=lPath;
  ContentBytes:=aBody;
  InitRequestVars;
end;


{ TH3Response }

constructor TH3Response.CreateH3(aRequest: TRequest; aStream: TQuicStreamAdapter);

begin
  inherited Create(aRequest);
  FStream:=aStream;
end;


procedure TH3Response.WriteFrame(aType: QWord; const aPayload: TBytes);

var
  lFrame: TBytes;

begin
  lFrame:=H3EncodeFrame(aType,aPayload);
  FStream.WriteBuffer(lFrame[0],Length(lFrame));
end;


procedure TH3Response.DoSendHeaders(Headers: TStrings);

var
  lFields: TH3Fields;
  lLine, lName: String;
  I, P: Integer;

begin
  lFields:=[H3Field(':status',IntToStr(Code))];
  for I:=0 to Headers.Count-1 do
    begin
    lLine:=Headers[I];
    P:=Pos(':',lLine);
    if P<2 then
      Continue;
    lName:=LowerCase(Trim(Copy(lLine,1,P-1)));
    if not IsConnectionField(lName) then
      Insert(H3Field(lName,Trim(Copy(lLine,P+1,Length(lLine)))),lFields,Length(lFields));
    end;
  WriteFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection(lFields));
end;


procedure TH3Response.DoSendContent;

var
  lBuffer: TBytes;
  lCount: Integer;

begin
  if (Request=nil) or (Request.Method<>'HEAD') then
    if Assigned(ContentStream) then
      begin
      lBuffer:=nil;
      SetLength(lBuffer,H3MaxDataFrame);
      ContentStream.Position:=0;
      repeat
        lCount:=ContentStream.Read(lBuffer[0],H3MaxDataFrame);
        if lCount>0 then
          WriteFrame(H3_FRAME_DATA,Copy(lBuffer,0,lCount));
      until lCount=0;
      end
    else if Length(Content)>0 then
      WriteFrame(H3_FRAME_DATA,BytesOf(Content));
  FStream.Finish;
end;


end.
