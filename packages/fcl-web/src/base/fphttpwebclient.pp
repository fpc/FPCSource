{ **********************************************************************
  This file is part of the Free Component Library (FCL)
  Copyright (c) 2015 by the Free Pascal development team

  FPHTTPClient implementation of TFpWebclient.

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
  **********************************************************************}

{$IFNDEF FPC_DOTTEDUNITS}
unit FpHTTPWebClient;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, FpWeb.Client, FpWeb.Http.Client;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, fpwebclient, fphttpclient;
{$ENDIF FPC_DOTTEDUNITS}

Type

  { TFPHTTPRequest }

  TFPHTTPRequest = Class(TWebClientRequest)
  Private
    FHTTP : TFPHTTPClient;
    FOwnsHTTP : Boolean;
  Public
    function GetHeaders: TStrings;override;
    Constructor Create(AHTTP : TFPHTTPClient; aAsync: Boolean; const aRequestID : String=''); reintroduce;
    Destructor Destroy; override;
  end;

  { TFPHTTPRequest }

  { TFPHTTPResponse }

  TFPHTTPResponse = Class(TWebClientResponse)
  Private
    FHTTP : TFPHTTPClient;
  Protected
    function GetHeaders: TStrings;override;
    Function GetStatusCode : Integer; override;
    Function GetStatusText : String; override;
  Public
    Constructor Create(ARequest : TFPHTTPRequest); reintroduce;
  end;

  { TFPHTTPWebClient }

  TFPHTTPWebClient = Class(TAbstractWebClient)
  Private
    FConnectTimeout : Integer;
    FIOTimeout : Integer;
    FVerifySSLCertificate : Boolean;
    FKeepConnection : Boolean;
    FSharedHTTP : TFPHTTPClient;
  Protected
    // Create the HTTP client used for one request.
    Function CreateHTTPClient : TFPHTTPClient; virtual;
    // Apply the timeouts, the certificate check and the keep-alive setting to aClient.
    Procedure ConfigureHTTPClient(aClient : TFPHTTPClient); virtual;
    Function DoCreateRequest(aIsAsync : Boolean; const aRequestID : String): TWebClientRequest; override;
    Function DoHTTPMethod(Const AMethod,AURL : String; ARequest : TWebClientRequest) : TWebClientResponse; override;
  Public
    Constructor Create(aOwner : TComponent); override;
    // Connect timeout in milliseconds.
    Property ConnectTimeout : Integer Read FConnectTimeout Write FConnectTimeout default 3000;
    // Read and write timeout in milliseconds; 0 waits forever.
    Property IOTimeout : Integer Read FIOTimeout Write FIOTimeout default 0;
    // Verify the server certificate and its host name on HTTPS connections.
    Property VerifySSLCertificate : Boolean Read FVerifySSLCertificate Write FVerifySSLCertificate default False;
    // Send all synchronous requests through one HTTP client that keeps its connection open.
    // A response is then only valid until the next request is created.
    Property KeepConnection : Boolean Read FKeepConnection Write FKeepConnection default False;
  end;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.DateUtils;
{$ELSE FPC_DOTTEDUNITS}
uses dateutils;
{$ENDIF FPC_DOTTEDUNITS}

{ TFPHTTPRequest }

function TFPHTTPRequest.GetHeaders: TStrings;
begin
  Result:=FHTTP.RequestHeaders;
end;

constructor TFPHTTPRequest.Create(AHTTP: TFPHTTPClient; aAsync: Boolean; const aRequestID : String = '');
begin
  Inherited Create(aAsync,aRequestID);
  FHTTP:=AHTTP;
  FOwnsHTTP:=True;
end;

destructor TFPHTTPRequest.Destroy;
begin
  if FOwnsHTTP then
    FreeAndNil(FHTTP)
  else if Assigned(FHTTP) then
    FHTTP.RequestBody:=Nil;
  inherited Destroy;
end;

{ TFPHTTPResponse }

function TFPHTTPResponse.GetHeaders: TStrings;
begin
  if Assigned(FHTTP) then
    Result:=FHTTP.ResponseHeaders
  else
    Result:=Inherited GetHeaders;
end;

Function TFPHTTPResponse.GetStatusCode: Integer;
begin
  if Assigned(FHTTP) then
    Result:=FHTTP.ResponseStatusCode
  else
    Result:=0;
end;

Function TFPHTTPResponse.GetStatusText: String;
begin
  if Assigned(FHTTP) then
    Result:=FHTTP.ResponseStatusText
  else
    Result:='';
end;

constructor TFPHTTPResponse.Create(ARequest: TFPHTTPRequest);
begin
  Inherited Create(ARequest);
  FHTTP:=ARequest.FHTTP;
end;


{ TFPHTTPWebClient }

constructor TFPHTTPWebClient.Create(aOwner: TComponent);
begin
  inherited Create(aOwner);
  FConnectTimeout:=3000;
end;

function TFPHTTPWebClient.CreateHTTPClient: TFPHTTPClient;

begin
  Result:=TFPHTTPClient.Create(Self);
end;

procedure TFPHTTPWebClient.ConfigureHTTPClient(aClient: TFPHTTPClient);
begin
  aClient.ConnectTimeout:=FConnectTimeout;
  aClient.IOTimeout:=FIOTimeout;
  aClient.VerifySSLCertificate:=FVerifySSLCertificate;
  aClient.KeepConnection:=FKeepConnection;
end;

function TFPHTTPWebClient.DoCreateRequest(aIsAsync: Boolean; const aRequestID: String): TWebClientRequest;

Var
  C : TFPHTTPClient;
  lShared : Boolean;

begin
  lShared:=FKeepConnection and not aIsAsync;
  if lShared and Assigned(FSharedHTTP) then
    begin
    C:=FSharedHTTP;
    C.RequestHeaders.Clear;
    C.RequestBody:=Nil;
    end
  else
    begin
    C:=CreateHTTPClient;
    ConfigureHTTPClient(C);
    if lShared then
      FSharedHTTP:=C;
    end;
  C.RequestHeaders.NameValueSeparator:=':';
  C.ResponseHeaders.NameValueSeparator:=':';
//  C.HTTPversion:='1.0';
  Result:=TFPHTTPRequest.Create(C,aIsAsync,aRequestID);
  TFPHTTPRequest(Result).FOwnsHTTP:=not lShared;
end;

Function TFPHTTPWebClient.DoHTTPMethod(Const AMethod, AURL: String;
  ARequest: TWebClientRequest): TWebClientResponse;

Var
  U,S : String;
  h : TFPHTTPClient;


begin
  U:=AURL;
  H:=TFPHTTPRequest(ARequest).FHTTP;
  S:=ARequest.ParamsAsQuery;
  if (S<>'') then
    begin
    if Pos('?',U)=0 then
      U:=U+'?';
    U:=U+S;
    end;
  Result:=TFPHTTPResponse.Create(ARequest as TFPHTTPRequest);
  try
    if Assigned(ARequest.Content) then
      begin
      if (ARequest.Headers.IndexOfName('Content-length')<0) then
        H.AddHeader('Content-length',IntToStr(ARequest.Content.size));
      if ARequest.Content.Size>0 then
        begin
        H.RequestBody:=ARequest.Content;
        H.RequestBody.Position:=0;
        end;
      end;
    H.HTTPMethod(AMethod,U,Result.Content,[]); // Will raise an exception
  except
    FreeAndNil(Result);
    Raise;
  end;
end;

end.

