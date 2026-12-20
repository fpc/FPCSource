{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Native TLS 1.3 socket handler: put this unit in a program's uses clause instead of opensslsockets.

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
  System.Net.Sslsockets, FpTls.Types, FpTls.Connection, FpTls.Server, FpTls.Client, FpTls.Credentials, FpTls.X509,
  FpTls.X509Verify;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, sockets, ssockets, sslbase, sslsockets, FpTls.Types, FpTls.Connection, FpTls.Server,
  FpTls.Client, FpTls.Credentials, FpTls.X509, FpTls.X509Verify;
{$ENDIF FPC_DOTTEDUNITS}

type
  // TLS 1.3 socket handler without external libraries.
  // Server: CertificateData.Certificate and PrivateKey take DER or PEM values, or PEM or DER files; when
  // PrivateKey is empty the key is read from the certificate data. CertificateData.ALPNProtocols is the server
  // preference list.
  // Client: the host of the TInetSocket (else CertificateData.HostName) is sent as server name when SendHostAsSNI
  // is set. With VerifyPeerCert the chain is verified against CertificateData.CertCA, TrustedCertificate and
  // TrustedCertsDir, or the system trust store when none is set, and the certificate must match the host.
  // OnVerifyCertificate is called with the server chain in PeerCertificates and can reject it.
  TTLSSocketHandler = class(TSSLSocketHandler)
  private
    FLock: TRTLCriticalSection;
    FCredentials: TTLSKeyCredentials;
    FServerConfig: TTLSServerConfig;
    FClientConfig: TTLSClientConfig;
    FVerifier: TTLSCertificateVerifier;
    FConnection: TTLSConnection;
    FErrorMessage: String;
    FErrorCode: Integer;
    procedure SetError(aCode: Integer; const aMessage: String);
    procedure SetConnectionError;
    procedure FreeConnection;
    procedure LoadCredentials;
    function CreateVerifier: TTLSCertificateVerifier;
    function PeerHostName: String;
    function PeerAccepted: Boolean;
    function GetPeerCertificates: TTLSCertificateChain;
    function Handshake: Boolean;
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
    // TLS 1.3 client handshake on the connected socket; False with LastSSLErrorString set on failure.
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
    // Certificate chain of the server (DER, server certificate first) of a client connection; empty otherwise.
    property PeerCertificates: TTLSCertificateChain read GetPeerCertificates;
  end;

// Protocols of the comma-separated list aList, without white space and empty entries.
function TLSSplitALPN(const aList: String): TStringArray;

implementation

uses
  FpTls.Consts;

type
  // Verifier of the handler: path validation when FCheckChain is set, then the OnVerifyCertificate event.
  TTLSSocketVerifier = class(TTLSX509Verifier)
  private
    FHandler: TTLSSocketHandler;
    FCheckChain: Boolean;
  public
    // Validate aChain for aHostName when FCheckChain is set, then ask the handler.
    procedure VerifyChain(const aChain: TTLSCertificateChain; const aHostName: String); override;
  end;

resourcestring
  SErrRejected = 'Server certificate rejected by OnVerifyCertificate';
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


{ TTLSSocketVerifier }

procedure TTLSSocketVerifier.VerifyChain(const aChain: TTLSCertificateChain; const aHostName: String);

begin
  if FCheckChain then
    inherited VerifyChain(aChain,aHostName);
  if not FHandler.PeerAccepted then
    raise ETLSError.CreateAlert(TLSAlertBadCertificate,SErrRejected);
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
  FreeAndNil(FServerConfig);
  FreeAndNil(FClientConfig);
  FreeAndNil(FVerifier);
  FreeAndNil(FCredentials);
  SetSSLActive(False);
end;


function TTLSSocketHandler.PeerHostName: String;

begin
  Result:='';
  if Socket is TInetSocket then
    Result:=TInetSocket(Socket).NetworkAddress.Address;
  if Result='' then
    Result:=CertificateData.HostName;
  Result:=LowerCase(Result);
  if (Length(Result)>1) and (Result[1]='[') and (Result[Length(Result)]=']') then
    Result:=Copy(Result,2,Length(Result)-2);
  if (Length(Result)>0) and (Result[Length(Result)]='.') then
    SetLength(Result,Length(Result)-1);
end;


function TTLSSocketHandler.PeerAccepted: Boolean;

begin
  Result:=DoVerifyCert;
end;


function TTLSSocketHandler.GetPeerCertificates: TTLSCertificateChain;

begin
  if FConnection is TTLSClientConnection then
    Result:=TTLSClientConnection(FConnection).PeerCertificates
  else
    Result:=nil;
end;


function TTLSSocketHandler.CreateVerifier: TTLSCertificateVerifier;

var
  lVerifier: TTLSSocketVerifier;
  lExplicit: Boolean;

  // Add the certificates of aData to the trust store; False when aData is empty.
  function AddTrusted(aData: TSSLData): Boolean;

  begin
    Result:=True;
    if Length(aData.Value)>0 then
      lVerifier.TrustStore.AddCertificates(aData.Value)
    else if aData.FileName<>'' then
      lVerifier.TrustStore.AddCertificatesFromFile(aData.FileName)
    else
      Result:=False;
  end;

begin
  lVerifier:=TTLSSocketVerifier.Create;
  try
    lVerifier.FHandler:=Self;
    lVerifier.FCheckChain:=VerifyPeerCert;
    if VerifyPeerCert then
      begin
      lExplicit:=AddTrusted(CertificateData.CertCA);
      if AddTrusted(CertificateData.TrustedCertificate) then
        lExplicit:=True;
      if CertificateData.TrustedCertsDir<>'' then
        begin
        lVerifier.TrustStore.AddCertificatesFromDirectory(CertificateData.TrustedCertsDir);
        lExplicit:=True;
        end;
      if not lExplicit then
        lVerifier.TrustStore:=TLSSystemTrustStore;
      end;
  except
    lVerifier.Free;
    raise;
  end;
  Result:=lVerifier;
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


function TTLSSocketHandler.Handshake: Boolean;

var
  lBuffer: array[0..ReceiveBufferSize-1] of Byte;
  lCount: Integer;

begin
  Result:=False;
  if not SendPending then
    begin
    FreeConnection;
    Exit;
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


function TTLSSocketHandler.Connect: Boolean;

var
  lClient: TTLSClientConnection;

begin
  Result:=False;
  FreeConnection;
  SetError(0,'');
  try
    if not (SSLType in [stAny,stTLSv1_3]) then
      raise ESSLSocketError.Create(SErrVersion);
    FClientConfig:=TTLSClientConfig.Create;
    FClientConfig.ALPNProtocols:=TLSSplitALPN(CertificateData.ALPNProtocols);
    FClientConfig.SendServerName:=SendHostAsSNI;
    FVerifier:=CreateVerifier;
    FClientConfig.Verifier:=FVerifier;
    lClient:=TTLSClientConnection.Create(FClientConfig,PeerHostName);
    FConnection:=lClient;
    lClient.Start;
  except
    on E: Exception do
      begin
      FreeConnection;
      SetError(0,E.Message);
      Exit;
      end;
  end;
  Result:=Handshake;
end;


function TTLSSocketHandler.Accept: Boolean;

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
    FServerConfig:=TTLSServerConfig.Create;
    FServerConfig.Credentials:=FCredentials;
    FServerConfig.ALPNProtocols:=TLSSplitALPN(CertificateData.ALPNProtocols);
    FConnection:=TTLSServerConnection.Create(FServerConfig);
  except
    on E: Exception do
      begin
      FreeConnection;
      SetError(0,E.Message);
      Exit;
      end;
  end;
  Result:=Handshake;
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
