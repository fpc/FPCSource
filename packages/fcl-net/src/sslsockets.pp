{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 1999-2000 by the Free Pascal development team

    SSL support for ssockets

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit sslsockets;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Net.Sockets, System.Net.Ssockets, System.Net.Sslbase;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, sockets, ssockets, sslbase;
{$ENDIF FPC_DOTTEDUNITS}

Const
  SUseCertData = 'use CertificateData instead';

Type
  ESSLSocketError = Class(ESocketError);
  TSSLSocketHandler = class;
  TVerifyCertificateEvent = Procedure(Sender : TObject; var Allow : Boolean) of object;
  TSSLSocketHandlerClass = class of TSSLSocketHandler;

  { TSSLSocketHandler }

  TSSLSocketHandler = class(TSocketHandler)
  private
    FCertGenerator: TX509Certificate;
    FCertificateData: TCertificateData;
    FVerifyPeerCert: Boolean;
    FOnVerifyCertificate: TVerifyCertificateEvent;
    FSSLType: TSSLType;
    FSSLActive : Boolean;
    FSendHostAsSNI : Boolean;
    function GetSSLData(AIndex: Integer): TSSLData;
    function GetString(AIndex: Integer): string;
    procedure SetCertificateData(AValue: TCertificateData);
    procedure SetSSLData(AIndex: Integer; AValue: TSSLData);
    procedure SetString(AIndex: Integer; const AValue: string);
  Private
    Class Var FDefaultHandlerClass : TSSLSocketHandlerClass;
  protected
    Procedure SetSSLActive(aValue : Boolean);
    function DoVerifyCert: boolean; virtual;  // if event define's change not acceptable, suggest to set virtual
    Function GetLastSSLErrorString : String; virtual; abstract;
    Function GetLastSSLErrorCode : Integer; virtual; abstract;
  public
    constructor Create; override;
    Destructor Destroy; override;
    Function GetLastErrorDescription : String;override;
    // Class factory methods
    Class Procedure SetDefaultHandlerClass(aClass : TSSLSocketHandlerClass);
    Class Function GetDefaultHandlerClass : TSSLSocketHandlerClass;
    Class Function GetDefaultHandler : TSSLSocketHandler;
    // Socket methods
    Function CreateCertificateData : TCertificateData; virtual;
    Function CreateCertGenerator : TX509Certificate; virtual;
    // Puts a self-signed certificate and key from CertGenerator in CertificateData; CertificateData.HostName is used
    // when the generator has no host name. The result is cached per process and reused while the generator settings,
    // including the validity dates, are the same.
    function CreateSelfSignedCertificate: Boolean; virtual;
    // Negotiated ALPN protocol after a completed handshake; '' when nothing negotiated.
    // Provider-neutral default — non-OpenSSL handlers degrade gracefully
    Function GetSelectedALPNProtocol : string; virtual;
    // Reports sosCanRead without waiting when decrypted data is buffered (BytesAvailable>0); other states come from the socket
    function Select(aCheck: TSocketStates; TimeOut: Integer): TSocketStates; override;
    Property CertGenerator : TX509Certificate Read FCertGenerator;
    Property SSLActive: Boolean read FSSLActive;
    Property LastSSLErrorString : String Read GetLastSSLErrorString;
    Property LastSSLErrorCode : Integer Read GetLastSSLErrorCode;
  published
    property SSLType: TSSLType read FSSLType write FSSLType;
    property VerifyPeerCert: Boolean read FVerifyPeerCert Write FVerifyPeerCert;
    Property SendHostAsSNI : Boolean Read FSendHostAsSNI Write FSendHostAsSNI;
    Property CertificateData : TCertificateData Read FCertificateData Write SetCertificateData;
    // Deprecated, use CertificateData instead.
    property KeyPassword: string Index 0 read GetString write SetString; deprecated 'use CertificateData instead';
    property CipherList: string Index 1 read GetString write SetString; deprecated 'use CertificateData instead';
    // In case a certificate must be generated as server, this is the hostname that will be used.
    property RemoteHostName : String Index 2 read GetString write SetString; deprecated 'use CertificateData instead';
    property Certificate : TSSLData Index 0 Read GetSSLData Write SetSSLData; deprecated 'use CertificateData instead';
    property TrustedCertificate : TSSLData Index 1 Read GetSSLData Write SetSSLData;deprecated 'use CertificateData instead';
    property PrivateKey : TSSLData Index 2 Read GetSSLData Write SetSSLData;deprecated 'use CertificateData instead';
    property PFX: TSSLData Index 3 Read GetSSLData Write SetSSLData;deprecated 'use CertificateData instead';
    property CertCA: TSSLData Index 4 Read GetSSLData Write SetSSLData;deprecated 'use CertificateData instead';
    property OnVerifyCertificate: TVerifyCertificateEvent read FOnVerifyCertificate write FOnVerifyCertificate;
  end;



implementation

Resourcestring
  SErrNoSSLSupport =
    'No SSL Socket support compiled in.'+sLineBreak+
    'Please include opensslsockets unit in program and recompile it.';
  SErrNoX509Certificate =
    'Cannot create a X509 certificate without SLL support';
  SSSLErrorCode = 'SSL error code: %d';

{ TSSLSocketHandler }


function TSSLSocketHandler.GetSSLData(AIndex: Integer): TSSLData;
begin
  Case aIndex of
    0 : Result:=FCertificateData.Certificate;
    1 : Result:=FCertificateData.TrustedCertificate;
    2 : Result:=FCertificateData.PrivateKey;
    3 : Result:=FCertificateData.PFX;
    4 : Result:=FCertificateData.CertCA;
  end;
end;

function TSSLSocketHandler.GetString(AIndex: Integer): string;
begin
  Case AIndex of
    0 : Result:=FCertificateData.KeyPassword;
    1 : Result:=FCertificateData.CipherList;
    2 : Result:=FCertificateData.HostName;
  end;
end;

procedure TSSLSocketHandler.SetCertificateData(AValue: TCertificateData);
begin
  if FCertificateData=AValue then Exit;
  FCertificateData.Assign(AValue);
end;

procedure TSSLSocketHandler.SetSSLData(AIndex: Integer; AValue: TSSLData);
begin
  Case aIndex of
    0 : FCertificateData.Certificate:=AValue;
    1 : FCertificateData.TrustedCertificate:=AValue;
    2 : FCertificateData.PrivateKey:=AValue;
    3 : FCertificateData.PFX:=AValue;
    4 : FCertificateData.CertCA:=AValue;
  end;
end;



procedure TSSLSocketHandler.SetString(AIndex: Integer; const AValue: string);
begin
  Case AIndex of
    0 : FCertificateData.KeyPassword:=AValue;
    1 : FCertificateData.CipherList:=AValue;
    2 : begin
        FCertificateData.HostName:=AValue;
        FCertGenerator.HostName:=aValue;
        end;
  end;
end;

procedure TSSLSocketHandler.SetSSLActive(aValue: Boolean);
begin
  FSSLActive:=aValue;
end;


function TSSLSocketHandler.DoVerifyCert: boolean;
begin
  Result:=True;
  If Assigned(OnVerifyCertificate) then
    OnVerifyCertificate(Self,Result);
end;

constructor TSSLSocketHandler.Create;

begin
  inherited Create;
  FSendHostAsSNI:=True;
  FCertGenerator:=CreateCertGenerator;
  FCertificateData:=CreateCertificateData;
end;

Destructor TSSLSocketHandler.Destroy;

begin
  FreeAndNil(FCertificateData);
  FreeAndNil(FCertGenerator);
  inherited Destroy;
end;

function TSSLSocketHandler.GetLastErrorDescription: String;
begin
  Result:='';
  if LastSSLErrorCode<>0 then
    Result:=Format(SSSLErrorCode,[GetLastSSLErrorCode]);
  if LastSSLErrorString<>'' then
    begin
    if (Result<>'') then
      Result:=Result+': ';
    Result:=Result+LastSSLErrorString;
    end;
end;

class procedure TSSLSocketHandler.SetDefaultHandlerClass(aClass: TSSLSocketHandlerClass);
begin
  FDefaultHandlerClass:=aClass;
end;

class function TSSLSocketHandler.GetDefaultHandlerClass: TSSLSocketHandlerClass;
begin
  Result:=FDefaultHandlerClass;
end;

class function TSSLSocketHandler.GetDefaultHandler: TSSLSocketHandler;
begin
  if FDefaultHandlerClass=Nil then
    Raise ESSLSocketError.Create(SErrNoSSLSupport);
  Result:=FDefaultHandlerClass.Create;
end;

function TSSLSocketHandler.CreateCertificateData: TCertificateData;
begin
  Result:=TCertificateData.Create;
end;

function TSSLSocketHandler.CreateCertGenerator: TX509Certificate;
begin
  Raise ESSLSocketError.Create(SErrNoX509Certificate);
end;

var
  // Last generated self-signed certificate and key, for the generator settings in GCertCacheKey
  GCertCacheLock: TRTLCriticalSection;
  GCertCacheKey: String;
  GCertCache: TCertAndKey;


// Settings of aGenerator that determine the generated certificate
function CertCacheKey(aGenerator: TX509Certificate): String;

begin
  Result:=aGenerator.ClassName+'|'+aGenerator.HostName+'|'+aGenerator.CommonName+'|'+aGenerator.Country+'|'+aGenerator.Organization
          +'|'+IntToStr(aGenerator.KeySize)+'|'+IntToStr(aGenerator.Serial)
          +'|'+FloatToStr(aGenerator.ValidFrom)+'|'+FloatToStr(aGenerator.ValidTo);
end;


function TSSLSocketHandler.CreateSelfSignedCertificate: Boolean;

Var
  CK:TCertAndKey;
  lKey: String;

begin
  if CertGenerator.HostName='' then
    CertGenerator.HostName:=CertificateData.HostName;
  lKey:=CertCacheKey(CertGenerator);
  EnterCriticalSection(GCertCacheLock);
  try
    if (lKey=GCertCacheKey) and (Length(GCertCache.Certificate)<>0) then
      CK:=GCertCache
    else
      begin
      CK:=CertGenerator.CreateCertificateAndKey;
      if (Length(CK.Certificate)<>0) and (Length(CK.PrivateKey)<>0) then
        begin
        GCertCache:=CK;
        GCertCacheKey:=lKey;
        end;
      end;
  finally
    LeaveCriticalSection(GCertCacheLock);
  end;
  CertificateData.Certificate.Value:=Copy(CK.Certificate);
  CertificateData.PrivateKey.Value:=Copy(CK.PrivateKey);
  Result:=(Length(CK.Certificate)<>0) and (Length(CK.PrivateKey)<>0);
end;

function TSSLSocketHandler.GetSelectedALPNProtocol: string;
begin
  Result:='';
end;

function TSSLSocketHandler.Select(aCheck: TSocketStates; TimeOut: Integer): TSocketStates;

begin
  if (sosCanRead in aCheck) and (BytesAvailable>0) then
    begin
    Result:=[sosCanRead];
    if aCheck-[sosCanRead]<>[] then
      Result:=Result+inherited Select(aCheck-[sosCanRead],0);
    end
  else
    Result:=inherited Select(aCheck,TimeOut);
end;


initialization
  InitCriticalSection(GCertCacheLock);
finalization
  DoneCriticalSection(GCertCacheLock);
end.

