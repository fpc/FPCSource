{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Native TLS 1.3 server socket handler: put this unit in a program's uses clause instead of opensslsockets.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Sockets;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Net.Sockets, System.Net.Ssockets, System.Net.Sslbase,
  System.Net.Sslsockets, FpTls.Types, FpTls.Server, FpTls.Credentials, FpTls.X509;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, sockets, ssockets, sslbase, sslsockets, FpTls.Types, FpTls.Server, FpTls.Credentials,
  FpTls.X509;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Server-side TLS 1.3 socket handler without external libraries. Client connections are not supported.
  // CertificateData.Certificate and PrivateKey take DER or PEM values, or PEM or DER files; when PrivateKey is
  // empty the key is read from the certificate data. CertificateData.ALPNProtocols is the server preference list.
  TTLSSocketHandler = class(TSSLSocketHandler)
  private
    FLock: TRTLCriticalSection;
    FCredentials: TTLSKeyCredentials;
    FConfig: TTLSServerConfig;
    FConnection: TTLSServerConnection;
    FErrorMessage: String;
    FErrorCode: Integer;
    procedure SetError(aCode: Integer; const aMessage: String);
    procedure SetConnectionError;
    procedure FreeConnection;
    procedure LoadCredentials;
    function SendPending: Boolean;
    function WaitWritable: Boolean;
  protected
    // Reason of the last failure.
    function GetLastSSLErrorString: String; override;
    // TLS alert description of the last failure, 0 when none.
    function GetLastSSLErrorCode: Integer; override;
  public
    // Handler without a connection.
    constructor Create; override;
    // Release the connection and credentials.
    destructor Destroy; override;
    // A TTLSX509Certificate generator for self-signed EC P-256 certificates.
    function CreateCertGenerator: TX509Certificate; override;
    // Raises ESSLSocketError: client connections are not supported.
    function Connect: Boolean; override;
    // TLS 1.3 handshake on the accepted socket; False with LastSSLErrorString set on failure.
    function Accept: Boolean; override;
    // Send close_notify and release the connection.
    function Shutdown(BiDirectional: Boolean): Boolean; override;
    // Shutdown(False).
    function Close: Boolean; override;
    // Up to Count bytes of application data; 0 after close_notify or end of stream, -1 on an error.
    function Recv(const Buffer; Count: Integer): Integer; override;
    // Encrypt and send Count bytes; Count, or -1 on an error.
    function Send(const Buffer; Count: Integer): Integer; override;
    // Send a KeyUpdate and switch to the next write key; with aRequestPeer the client is asked to update its
    // write key too. False with LastSSLErrorString set when there is no connection or sending fails.
    function UpdateKeys(aRequestPeer: Boolean = False): Boolean;
    // Number of decrypted bytes that Recv returns without reading the socket.
    function BytesAvailable: Integer; override;
    // Application protocol selected in the handshake, empty when none.
    function GetSelectedALPNProtocol: string; override;
  end;

// Protocols of the comma-separated list aList, without white space and empty entries.
function TLSSplitALPN(const aList: String): TStringArray;

implementation

resourcestring
  SErrClientMode = 'TLS client connections are not supported by the native TLS handler';
  SErrVersion = 'The native TLS handler only supports TLS 1.3';
  SErrClientCertificates = 'Client certificate verification is not supported by the native TLS handler';
  SErrPFX = 'PFX/PKCS#12 certificates are not supported by the native TLS handler';
  SErrSelfSigned = 'Could not create a self-signed certificate';
  SErrPeerClosed = 'Connection closed during the handshake';
  SErrSocket = 'Socket error %d';
  SErrSendTimeout = 'Timeout sending TLS data';
  SErrNoConnection = 'No TLS connection';

const
  ReceiveBufferSize = 16384+256+5;


function TLSSplitALPN(const aList: String): TStringArray;

var
  lParts: TStringArray;
  lCount, I: Integer;

begin
  Result:=nil;
  lParts:=aList.Split([',']);
  lCount:=0;
  SetLength(Result,Length(lParts));
  for I:=0 to Length(lParts)-1 do
    if Trim(lParts[I])<>'' then
      begin
      Result[lCount]:=Trim(lParts[I]);
      Inc(lCount);
      end;
  SetLength(Result,lCount);
end;


{ TTLSSocketHandler }

constructor TTLSSocketHandler.Create;

begin
  InitCriticalSection(FLock);
  inherited Create;
end;


destructor TTLSSocketHandler.Destroy;

begin
  FreeConnection;
  inherited Destroy;
  DoneCriticalSection(FLock);
end;


function TTLSSocketHandler.CreateCertGenerator: TX509Certificate;

begin
  Result:=TTLSX509Certificate.Create;
end;


procedure TTLSSocketHandler.SetError(aCode: Integer; const aMessage: String);

begin
  FErrorCode:=aCode;
  FErrorMessage:=aMessage;
end;


procedure TTLSSocketHandler.SetConnectionError;

begin
  if FConnection.AlertSent>=0 then
    SetError(FConnection.AlertSent,FConnection.ErrorMessage)
  else if FConnection.PeerAlert>=0 then
    SetError(FConnection.PeerAlert,FConnection.ErrorMessage)
  else
    SetError(0,FConnection.ErrorMessage);
end;


procedure TTLSSocketHandler.FreeConnection;

begin
  FreeAndNil(FConnection);
  FreeAndNil(FConfig);
  FreeAndNil(FCredentials);
  SetSSLActive(False);
end;


function TTLSSocketHandler.GetLastSSLErrorString: String;

begin
  Result:=FErrorMessage;
end;


function TTLSSocketHandler.GetLastSSLErrorCode: Integer;

begin
  Result:=FErrorCode;
end;


procedure TTLSSocketHandler.LoadCredentials;

var
  lCertificate, lKey: TSSLData;

begin
  lCertificate:=CertificateData.Certificate;
  if lCertificate.Empty and not CertificateData.PFX.Empty then
    raise ESSLSocketError.Create(SErrPFX);
  lKey:=CertificateData.PrivateKey;
  if lKey.Empty then
    lKey:=lCertificate;
  FCredentials:=TTLSKeyCredentials.Create;
  if Length(lCertificate.Value)>0 then
    FCredentials.LoadCertificates(lCertificate.Value)
  else
    FCredentials.LoadCertificatesFromFile(lCertificate.FileName);
  if Length(lKey.Value)>0 then
    FCredentials.LoadPrivateKey(lKey.Value,CertificateData.KeyPassword)
  else
    FCredentials.LoadPrivateKeyFromFile(lKey.FileName,CertificateData.KeyPassword);
  FCredentials.Validate;
end;


function TTLSSocketHandler.WaitWritable: Boolean;

var
  lTimeout: Integer;

begin
  lTimeout:=Socket.IOTimeout;
  if lTimeout<=0 then
    lTimeout:=-1;
  Result:=sosCanWrite in inherited Select([sosCanWrite],lTimeout);
end;


function TTLSSocketHandler.SendPending: Boolean;

var
  lData: TBytes;
  lPos, lCount: Integer;

begin
  lData:=FConnection.TakeOutput;
  lPos:=0;
  while lPos<Length(lData) do
    begin
    lCount:=inherited Send(lData[lPos],Length(lData)-lPos);
    if lCount>0 then
      Inc(lPos,lCount)
    else if (lCount<0) and (FLastError=EsockEWOULDBLOCK) then
      begin
      if not WaitWritable then
        begin
        SetError(0,SErrSendTimeout);
        Exit(False);
        end;
      end
    else
      begin
      SetError(0,Format(SErrSocket,[FLastError]));
      Exit(False);
      end;
    end;
  Result:=True;
end;


function TTLSSocketHandler.Connect: Boolean;

begin
  Result:=False;
  raise ESSLSocketError.Create(SErrClientMode);
end;


function TTLSSocketHandler.Accept: Boolean;

var
  lBuffer: array[0..ReceiveBufferSize-1] of Byte;
  lCount: Integer;

begin
  Result:=False;
  FreeConnection;
  SetError(0,'');
  try
    if not (SSLType in [stAny,stTLSv1_3]) then
      raise ESSLSocketError.Create(SErrVersion);
    if VerifyPeerCert then
      raise ESSLSocketError.Create(SErrClientCertificates);
    if CertificateData.NeedCertificateData and not CreateSelfSignedCertificate then
      raise ESSLSocketError.Create(SErrSelfSigned);
    LoadCredentials;
    FConfig:=TTLSServerConfig.Create;
    FConfig.Credentials:=FCredentials;
    FConfig.ALPNProtocols:=TLSSplitALPN(CertificateData.ALPNProtocols);
    FConnection:=TTLSServerConnection.Create(FConfig);
  except
    on E: Exception do
      begin
      FreeConnection;
      SetError(0,E.Message);
      Exit;
      end;
  end;
  while FConnection.State=tcsHandshake do
    begin
    lCount:=inherited Recv(lBuffer,SizeOf(lBuffer));
    if lCount<=0 then
      begin
      if lCount=0 then
        SetError(0,SErrPeerClosed)
      else
        SetError(0,Format(SErrSocket,[FLastError]));
      FreeConnection;
      Exit;
      end;
    FConnection.Feed(@lBuffer[0],lCount);
    if not SendPending then
      begin
      FreeConnection;
      Exit;
      end;
    end;
  if FConnection.State<>tcsConnected then
    begin
    SetConnectionError;
    FreeConnection;
    Exit;
    end;
  SetSSLActive(True);
  Result:=True;
end;


function TTLSSocketHandler.Recv(const Buffer; Count: Integer): Integer;

var
  lBuffer: array[0..ReceiveBufferSize-1] of Byte;
  lCount: Integer;

begin
  if Count<=0 then
    Exit(0);
  lCount:=0;
  repeat
    EnterCriticalSection(FLock);
    try
      if FConnection=nil then
        Exit(0);
      if lCount>0 then
        begin
        FConnection.Feed(@lBuffer[0],lCount);
        if not SendPending then
          Exit(-1);
        end;
      if FConnection.ApplicationDataAvailable>0 then
        Exit(FConnection.ReadApplicationData(@Buffer,Count));
      if FConnection.State=tcsFailed then
        begin
        SetConnectionError;
        Exit(-1);
        end;
      if FConnection.PeerClosed then
        Exit(0);
    finally
      LeaveCriticalSection(FLock);
    end;
    lCount:=inherited Recv(lBuffer,SizeOf(lBuffer));
    if lCount<=0 then
      Exit(lCount);
  until False;
end;


function TTLSSocketHandler.Send(const Buffer; Count: Integer): Integer;

begin
  EnterCriticalSection(FLock);
  try
    if (FConnection=nil) or (FConnection.State<>tcsConnected) then
      begin
      SetError(0,SErrNoConnection);
      Exit(-1);
      end;
    if Count<=0 then
      Exit(0);
    try
      FConnection.WriteApplicationData(@Buffer,Count);
    except
      on E: ETLSError do
        begin
        SetError(E.Alert,E.Message);
        Exit(-1);
        end;
    end;
    if SendPending then
      Result:=Count
    else
      Result:=-1;
  finally
    LeaveCriticalSection(FLock);
  end;
end;


function TTLSSocketHandler.UpdateKeys(aRequestPeer: Boolean): Boolean;

begin
  EnterCriticalSection(FLock);
  try
    if (FConnection=nil) or (FConnection.State<>tcsConnected) then
      begin
      SetError(0,SErrNoConnection);
      Exit(False);
      end;
    try
      FConnection.UpdateKeys(aRequestPeer);
    except
      on E: ETLSError do
        begin
        SetError(E.Alert,E.Message);
        Exit(False);
        end;
    end;
    Result:=SendPending;
  finally
    LeaveCriticalSection(FLock);
  end;
end;


function TTLSSocketHandler.Shutdown(BiDirectional: Boolean): Boolean;

begin
  EnterCriticalSection(FLock);
  try
    Result:=FConnection<>nil;
    if Result then
      begin
      FConnection.Close;
      Result:=SendPending;
      end;
    FreeConnection;
  finally
    LeaveCriticalSection(FLock);
  end;
end;


function TTLSSocketHandler.Close: Boolean;

begin
  Result:=Shutdown(False);
end;


function TTLSSocketHandler.BytesAvailable: Integer;

begin
  EnterCriticalSection(FLock);
  try
    if FConnection=nil then
      Result:=0
    else if FConnection.ApplicationDataAvailable>MaxInt then
      Result:=MaxInt
    else
      Result:=FConnection.ApplicationDataAvailable;
  finally
    LeaveCriticalSection(FLock);
  end;
end;


function TTLSSocketHandler.GetSelectedALPNProtocol: string;

begin
  EnterCriticalSection(FLock);
  try
    if FConnection=nil then
      Result:=''
    else
      Result:=FConnection.ALPNProtocol;
  finally
    LeaveCriticalSection(FLock);
  end;
end;


initialization
  TSSLSocketHandler.SetDefaultHandlerClass(TTLSSocketHandler);
end.
