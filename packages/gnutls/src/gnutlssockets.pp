{$IFNDEF FPC_DOTTEDUNITS}
unit gnutlssockets;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Net.Sockets, System.Net.Ssockets, System.Net.Sslsockets,
  System.DateUtils, System.CTypes, System.Net.Sslbase, Api.GnuTls;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, sockets, ssockets, sslsockets, dateUtils,
  cTypes, sslbase, gnutls;
{$ENDIF FPC_DOTTEDUNITS}

Const
  DefCertSize = 8192;

Type
  EGnuTLS = Class(Exception);

  { TGNUTLSSocketHandler }

  TGNUTLSSocketHandler = Class(TSSLSocketHandler)
  Private
    FSession : tgnutls_session_t;
    FCred : tgnutls_certificate_credentials_t;
    FGNUTLSLastErrorString: ansistring;
    FGNUTLSLastError : Integer;
    FCurrentHostName : AnsiString;
    FCurrentCypherlist : AnsiString;
    function LoadTrustedCertificate(aCertData: TSSLData): Boolean;
    function MaybeAllocateCredentials: Boolean;
    procedure SetGNUTLSLastErrorString(AValue: Ansistring);
    function SetTrustedCertificateDir(const aFileName: string): Boolean;
  Protected
    function LoadCertificate(aData, aKey: TSSLData): Boolean;
    procedure FreeCredentials;
    procedure FreeSession;
    function DoHandShake: Boolean;
    function GetCipherListString: String; virtual;
    Function FetchErrorInfo: Boolean;
    function Check(aResult: cInt) : cInt;
    function CheckOK(aResult: cInt) : Boolean;
    function InitSession(AsServer: Boolean): Boolean; virtual;
    function DoneSession: Boolean; virtual;
    function InitSslKeys: boolean;virtual;
    function GetLastSSLErrorCode: Integer; override;
    function GetLastSSLErrorString: String; override;
    // Install CertificateData.ALPNProtocols on FSession before the handshake.
    // Inert (no-op) when the list is empty, so non-ALPN users are unchanged.
    function InstallALPNProtocols: Boolean; virtual;
    // Negotiated TLS version/cipher/key-exchange names ('' when unavailable).
    procedure GetNegotiatedTLSNames(out aVersion, aCipher, aKX: string);
    // True when the live session meets the RFC 9113 §9.2 TLS floor for h2.
    function NegotiatedH2TLSFloorMet: Boolean; virtual;
  Public
    Constructor create; override;
    destructor destroy; override;
    function CreateCertGenerator: TX509Certificate; override;
    function Connect : Boolean; override;
    function Close : Boolean; override;
    function Accept : Boolean; override;
    // Negotiated ALPN protocol after a completed handshake; '' when none.
    function GetSelectedALPNProtocol: string; override;
    function Shutdown(BiDirectional : Boolean): boolean; override;
    // Writes Count bytes; -1 with LastError EsockEWOULDBLOCK when Socket.IOTimeout passes without progress
    function Send(Const Buffer; Count: Integer): Integer; override;
    // Reads up to Count bytes; 0 when the peer closed, -1 with LastError EsockEWOULDBLOCK when Socket.IOTimeout passes without data
    function Recv(Const Buffer; Count: Integer): Integer; override;
    function BytesAvailable: Integer; override;
    // Result of last CheckSSL call.
    Function GNUTLSLastError: integer;
    property GNUTLSLastErrorString: Ansistring read FGNUTLSLastErrorString write SetGNUTLSLastErrorString;
  end;

  { TGNUTLSX509Certificate }

  TGNUTLSX509Certificate = class(TX509Certificate)
  private
    procedure Check(Aret: cint); inline;
  protected
    // Sets Serial, or a random positive 128-bit serial when Serial is 0
    procedure SetSerial(aCrt: Tgnutls_x509_crt_t); virtual;
    // Sets the subject (and issuer) name: C, CN and O
    procedure SetNameData(aCrt: Tgnutls_x509_crt_t); virtual;
    // Adds basicConstraints, keyUsage, extendedKeyUsage serverAuth and subjectAltName for HostName
    procedure SetExtensions(aCrt: Tgnutls_x509_crt_t); virtual;
  public
    // Self-signed certificate and RSA key in PEM format, from the generator settings
    function CreateCertificateAndKey: TCertAndKey; override;
  end;

// RFC 9113 §9.2 TLS-floor predicates. Pure decisions over GnuTLS name strings
// (version 'TLS1.2'/'TLS1.3', cipher 'AES-128-GCM', key-exchange 'ECDHE-RSA'),
// so they are testable with literals, independent of any session.

// True when the comma-separated ALPN list offers the 'h2' token (exact token
// match, case/space-insensitive; 'h2c' and 'h2-foo' never match).
Function ALPNListOffersH2(const aALPNList: string): Boolean;
// §9.2: TLS >= 1.2. aVersionName is gnutls_protocol_get_name output.
Function H2TLSVersionAdequate(const aVersionName: string): Boolean;
// §9.2.2: TLS 1.3 is always adequate; TLS 1.2 requires an AEAD cipher
// (GCM/CHACHA20/CCM) with an ephemeral key exchange (ECDHE/DHE).
Function H2CipherAdequate(const aVersionName, aCipherName, aKXName: string): Boolean;
// Combined §9.2 floor used by the Accept wiring.
Function H2TLSFloorMet(const aVersionName, aCipherName, aKXName: string): Boolean;

implementation

Const
  SErrH2InadequateSecurity = 'h2 refused: TLS parameters below RFC 9113 §9.2 floor (version=%s cipher=%s kx=%s)';
  // gnutls_alpn_flags_t: prefer our (server) protocol order over the client's.
  GNUTLS_ALPN_SERVER_PRECEDENCE = 1 shl 1;

{ TSocketHandler }

Procedure MaybeInitGNUTLS;

begin
  if not GnuTLSloaded then
     LoadGnuTLS();
end;

{ --- RFC 9113 §9.2 TLS-floor predicates: pure, session-free --- }

// Parse a GnuTLS 'TLS1.x' version name into major/minor. False for anything
// that is not a TLS version (SSL3, DTLS, unknown), which the floor rejects.
Function ParseTLSVersionName(const aVersionName: string; out aMajor, aMinor: Integer): Boolean;
var
  v, rest: string;
  dotPos, code: Integer;
begin
  Result := False;
  aMajor := 0;
  aMinor := 0;
  v := UpperCase(Trim(aVersionName));
  if Copy(v, 1, 3) <> 'TLS' then
    Exit;                              // SSL3 / DTLS / unknown -> not adequate
  rest := Copy(v, 4, Length(v));       // '1.2', '1.3', '1.0', ...
  dotPos := Pos('.', rest);
  if dotPos > 0 then
    begin
    Val(Copy(rest, 1, dotPos - 1), aMajor, code);
    if code <> 0 then Exit;
    Val(Copy(rest, dotPos + 1, Length(rest)), aMinor, code);
    if code <> 0 then Exit;
    end
  else
    begin
    Val(rest, aMajor, code);
    if code <> 0 then Exit;
    end;
  Result := True;
end;

Function ALPNListOffersH2(const aALPNList: string): Boolean;
var
  i, start, len: Integer;
begin
  Result := False;
  // Hand-rolled comma split (no extra unit dependency): each token is matched
  // whole, so 'h2c'/'h2-foo' are distinct from the 'h2' token.
  len := Length(aALPNList);
  start := 1;
  for i := 1 to len + 1 do
    if (i > len) or (aALPNList[i] = ',') then
      begin
      if LowerCase(Trim(Copy(aALPNList, start, i - start))) = 'h2' then
        Exit(True);
      start := i + 1;
      end;
end;

Function H2TLSVersionAdequate(const aVersionName: string): Boolean;
var
  major, minor: Integer;
begin
  Result := ParseTLSVersionName(aVersionName, major, minor)
            and ((major > 1) or ((major = 1) and (minor >= 2)));
end;

Function H2CipherAdequate(const aVersionName, aCipherName, aKXName: string): Boolean;
var
  major, minor: Integer;
  c, k: string;
  isAEAD, isPFS: Boolean;
begin
  // TLS 1.3: every standardized suite is AEAD + forward-secret and GnuTLS reports
  // no key exchange, so accept any cipher.
  if ParseTLSVersionName(aVersionName, major, minor)
     and ((major > 1) or ((major = 1) and (minor >= 3))) then
    Exit(True);
  // TLS 1.2: require an AEAD cipher with an ephemeral (forward-secret) key
  // exchange -- the practical equivalent of the §9.2.2 Appendix-A blocklist.
  c := UpperCase(aCipherName);
  k := UpperCase(aKXName);
  isAEAD := (Pos('GCM', c) > 0) or (Pos('CHACHA20', c) > 0) or (Pos('CCM', c) > 0);
  isPFS  := (Pos('ECDHE', k) > 0) or (Pos('DHE', k) > 0);
  Result := isAEAD and isPFS;
end;

Function H2TLSFloorMet(const aVersionName, aCipherName, aKXName: string): Boolean;
begin
  Result := H2TLSVersionAdequate(aVersionName)
            and H2CipherAdequate(aVersionName, aCipherName, aKXName);
end;

{ TGNUTLSX509Certificate }

procedure TGNUTLSX509Certificate.Check(Aret: cint); inline;

begin
  if Aret <> GNUTLS_E_SUCCESS then
    raise EGnuTLS.Create(gnutls_strerror(Aret));
end;

// True when aHost is an IPv4 address in dotted decimal notation
function IsIPv4Address(const aHost: AnsiString): Boolean;

var
  I, lDots, lDigits: Integer;

begin
  Result:=aHost<>'';
  lDots:=0;
  lDigits:=0;
  for I:=1 to Length(aHost) do
    if aHost[I]='.' then
      begin
      Result:=Result and (lDigits>0);
      Inc(lDots);
      lDigits:=0;
      end
    else if aHost[I] in ['0'..'9'] then
      Inc(lDigits)
    else
      Result:=False;
  Result:=Result and (lDots=3) and (lDigits>0);
end;


// PEM text of aCrt
function ExportCertificate(aCrt: Tgnutls_x509_crt_t): TBytes;

var
  lSize: csize_t;
  lRes: cint;

begin
  Result:=Default(TBytes);
  lSize:=0;
  lRes:=gnutls_x509_crt_export(aCrt,GNUTLS_X509_FMT_PEM,nil,@lSize);
  if lRes<>GNUTLS_E_SHORT_MEMORY_BUFFER then
    raise EGnuTLS.Create(gnutls_strerror(lRes));
  SetLength(Result,lSize);
  lRes:=gnutls_x509_crt_export(aCrt,GNUTLS_X509_FMT_PEM,Pointer(Result),@lSize);
  if lRes<>GNUTLS_E_SUCCESS then
    raise EGnuTLS.Create(gnutls_strerror(lRes));
  while (lSize>0) and (Result[lSize-1]=0) do
    Dec(lSize);
  SetLength(Result,lSize);
end;


// PEM text of aKey
function ExportPrivateKey(aKey: Tgnutls_x509_privkey_t): TBytes;

var
  lSize: csize_t;
  lRes: cint;

begin
  Result:=Default(TBytes);
  lSize:=0;
  lRes:=gnutls_x509_privkey_export(aKey,GNUTLS_X509_FMT_PEM,nil,@lSize);
  if lRes<>GNUTLS_E_SHORT_MEMORY_BUFFER then
    raise EGnuTLS.Create(gnutls_strerror(lRes));
  SetLength(Result,lSize);
  lRes:=gnutls_x509_privkey_export(aKey,GNUTLS_X509_FMT_PEM,Pointer(Result),@lSize);
  if lRes<>GNUTLS_E_SUCCESS then
    raise EGnuTLS.Create(gnutls_strerror(lRes));
  while (lSize>0) and (Result[lSize-1]=0) do
    Dec(lSize);
  SetLength(Result,lSize);
end;


procedure TGNUTLSX509Certificate.SetSerial(aCrt: Tgnutls_x509_crt_t);

var
  lBuf: array[0..15] of Byte;
  lLen: Integer;
  lValue: Cardinal;

begin
  if Serial>0 then
    begin
    lValue:=Serial;
    lLen:=0;
    while lValue>0 do
      begin
      Move(lBuf[0],lBuf[1],lLen);
      lBuf[0]:=lValue and $FF;
      lValue:=lValue shr 8;
      Inc(lLen);
      end;
    // A leading byte with the high bit set would make the serial negative
    if lBuf[0]>=$80 then
      begin
      Move(lBuf[0],lBuf[1],lLen);
      lBuf[0]:=0;
      Inc(lLen);
      end;
    end
  else
    begin
    lLen:=SizeOf(lBuf);
    Check(gnutls_rnd(GNUTLS_RND_NONCE,@lBuf[0],lLen));
    lBuf[0]:=(lBuf[0] and $7F) or $40;
    end;
  Check(gnutls_x509_crt_set_serial(aCrt,@lBuf[0],lLen));
end;


procedure TGNUTLSX509Certificate.SetNameData(aCrt: Tgnutls_x509_crt_t);

  procedure SetEntry(const aOid: AnsiString; const aValue: AnsiString);

  begin
    if aValue<>'' then
      Check(gnutls_x509_crt_set_dn_by_oid(aCrt,PAnsiChar(aOid),0,PAnsiChar(aValue),Length(aValue)));
  end;

var
  lValue: AnsiString;

begin
  lValue:=Country;
  if lValue='' then
    lValue:='BE';
  SetEntry(GNUTLS_OID_X520_COUNTRY_NAME,lValue);
  lValue:=CommonName;
  if lValue='' then
    lValue:=HostName;
  if lValue='' then
    lValue:='localhost';
  SetEntry(GNUTLS_OID_X520_COMMON_NAME,lValue);
  SetEntry(GNUTLS_OID_X520_ORGANIZATION_NAME,Organization);
end;


procedure TGNUTLSX509Certificate.SetExtensions(aCrt: Tgnutls_x509_crt_t);

  procedure AddDNS(const aName: AnsiString);

  begin
    Check(gnutls_x509_crt_set_subject_alt_name(aCrt,GNUTLS_SAN_DNSNAME,PAnsiChar(aName),Length(aName),GNUTLS_FSAN_APPEND));
  end;

  procedure AddIP(const aAddress: AnsiString);

  var
    lIP4: in_addr;
    lIP6: in6_addr;

  begin
    if Pos(':',aAddress)>0 then
      begin
      lIP6:=StrToNetAddr6(aAddress);
      Check(gnutls_x509_crt_set_subject_alt_name(aCrt,GNUTLS_SAN_IPADDRESS,@lIP6,SizeOf(lIP6),GNUTLS_FSAN_APPEND));
      end
    else
      begin
      lIP4:=StrToNetAddr(aAddress);
      Check(gnutls_x509_crt_set_subject_alt_name(aCrt,GNUTLS_SAN_IPADDRESS,@lIP4,SizeOf(lIP4),GNUTLS_FSAN_APPEND));
      end;
  end;

var
  lHost: AnsiString;

begin
  Check(gnutls_x509_crt_set_ca_status(aCrt,0));
  Check(gnutls_x509_crt_set_key_usage(aCrt,GNUTLS_KEY_DIGITAL_SIGNATURE or GNUTLS_KEY_KEY_ENCIPHERMENT));
  Check(gnutls_x509_crt_set_key_purpose_oid(aCrt,PAnsiChar(GNUTLS_KP_TLS_WWW_SERVER),0));
  lHost:=HostName;
  if (lHost='') or SameText(lHost,'localhost') then
    begin
    AddDNS('localhost');
    AddIP('127.0.0.1');
    AddIP('::1');
    end
  else if IsIPv4Address(lHost) or (Pos(':',lHost)>0) then
    AddIP(lHost)
  else
    AddDNS(lHost);
end;


function TGNUTLSX509Certificate.CreateCertificateAndKey: TCertAndKey;

var
  lKey: Tgnutls_x509_privkey_t;
  lCrt: Tgnutls_x509_crt_t;
  lKeyId: array[0..63] of Byte;
  lKeyIdSize: csize_t;

begin
  Result:=Default(TCertAndKey);
  MaybeInitGNUTLS;
  lKey:=nil;
  lCrt:=nil;
  try
    Check(gnutls_x509_privkey_init(@lKey));
    Check(gnutls_x509_privkey_generate(lKey,GNUTLS_PK_RSA,KeySize,0));
    Check(gnutls_x509_crt_init(@lCrt));
    Check(gnutls_x509_crt_set_key(lCrt,lKey));
    Check(gnutls_x509_crt_set_version(lCrt,Version));
    SetSerial(lCrt);
    SetNameData(lCrt);
    Check(gnutls_x509_crt_set_activation_time(lCrt,DateTimeToUnix(ValidFrom,False)));
    Check(gnutls_x509_crt_set_expiration_time(lCrt,DateTimeToUnix(ValidTo,False)));
    if Version>=3 then
      begin
      SetExtensions(lCrt);
      lKeyIdSize:=SizeOf(lKeyId);
      Check(gnutls_x509_crt_get_key_id(lCrt,GNUTLS_KEYID_USE_SHA1,@lKeyId[0],@lKeyIdSize));
      Check(gnutls_x509_crt_set_subject_key_id(lCrt,@lKeyId[0],lKeyIdSize));
      end;
    Check(gnutls_x509_crt_sign2(lCrt,lCrt,lKey,GNUTLS_DIG_SHA256,0));
    Result.Certificate:=ExportCertificate(lCrt);
    Result.PrivateKey:=ExportPrivateKey(lKey);
  finally
    if lCrt<>nil then
      gnutls_x509_crt_deinit(lCrt);
    if lKey<>nil then
      gnutls_x509_privkey_deinit(lKey);
  end;
end;

function TGNUTLSSocketHandler.CreateCertGenerator: TX509Certificate;
begin
  Result:=TGNUTLSX509Certificate.Create;
end;

procedure TGNUTLSSocketHandler.SetGNUTLSLastErrorString(AValue: Ansistring);
begin
  if FGNUTLSLastErrorString=AValue then Exit;
  FGNUTLSLastErrorString:=AValue;
end;


function TGNUTLSSocketHandler.Connect: Boolean;

begin
  Result:=Inherited Connect;
  // Initsession sets handle
  Result := Result and InitSession(False);
  if Not Result then
     exit;
  if (Socket is TInetSocket) then
    begin
    FCurrentHostName:=(Socket as TInetSocket).NetworkAddress.Address;
    if SendHostAsSNI then
      begin
      Result:=CheckOK(gnutls_server_name_set(FSession, GNUTLS_NAME_DNS,PAnsiChar(FCurrentHostName), length(FCurrentHostName)));
      if not Result then
        exit;
      end;
    if VerifyPeerCert then
      gnutls_session_set_verify_cert(Fsession,PAnsiChar(FCurrentHostName),0);
    end;
  if Not Result then
    exit;
  Result:=DoHandShake;
  if Result and VerifyPeerCert then
    Result:=DoVerifyCert;
  if Result then
    SetSSLActive(True);
end;

function TGNUTLSSocketHandler.Close: Boolean;
begin
  if Assigned(FSession) then
    Result:=CheckOK(gnutls_bye(FSession,GNUTLS_SHUT_WR))
  else
    Result:=True;
end;

Function TGNUTLSSocketHandler.FetchErrorInfo : Boolean;

Var
  P : PAnsiChar;

begin
  FGNUTLSLastErrorString:='';
  Result:=(FGNUTLSLastError<>0);
  if Result then
    begin
    P:=gnutls_strerror(FGNUTLSLastError);
    if P<>Nil then
      FGNUTLSLastErrorString:=StrPas(P)
    else
      FGNUTLSLastErrorString:=Format('Unknown error code: %d',[FGNUTLSLastError]);
    end;
end;

function TGNUTLSSocketHandler.CheckOK(aResult: cInt): Boolean;
begin
  Result:=Check(aResult)>=0;
end;

function TGNUTLSSocketHandler.Check(aResult: cInt): cInt;
begin
  Result:=aResult;
  if (Result<>GNUTLS_E_SUCCESS) then
     begin
     FGNUTLSLastError:=aResult;
     FetchErrorInfo;
     end;
end;

function TGNUTLSSocketHandler.GetCipherListString : String;

begin
  //  Set correct cipher list here
  if FCurrentCypherlist='' then
    begin
    // We need it in a field variable, it seems GNUTLS expects it to last?
    FCurrentCypherlist:='NORMAL';
    // RFC 9113 §9.2: when h2 is offered, forbid TLS < 1.2 at negotiation time.
    if ALPNListOffersH2(CertificateData.ALPNProtocols) then
      FCurrentCypherlist:=FCurrentCypherlist+':-VERS-TLS1.1:-VERS-TLS1.0:-VERS-SSL3.0';
    end;
  Result:=FCurrentCypherlist;
end;

function TGNUTLSSocketHandler.InitSession(AsServer: Boolean): Boolean;

Const
  InitFlags : Array[Boolean] of cInt = (GNUTLS_CLIENT,GNUTLS_SERVER);

Var
  flags :Cint;
  errPtr : PAnsiChar;
  A : AnsiString;

begin
  Flags:=InitFlags[AsServer] or GNUTLS_NO_SIGNAL;
  Result:=CheckOK(gnutls_init(@FSession,Flags));
  if not Result then
    exit;
  A:=GetCipherListString;
  Result:=CheckOK(gnutls_priority_set_direct(FSession, PAnsiChar(A), @errptr));
  if not Result then
    FGNUTLSLastErrorString:=FGNUTLSLastErrorString+', error at: '+StrPas(errPtr);
  If AsServer and CertificateData.NeedCertificateData  then
    if Not CreateSelfSignedCertificate then
      begin
      DoneSession;
      Exit(False);
      end;
  Result:=InitSslKeys;
  if not Result then
    begin
    DoneSession;
    Exit;
    end;
{
S:=CertificateData.CipherList;
FCTX.SetVerify(VO[VerifypeerCert],Nil);
FCTX.SetDefaultPasswdCb(@HandleSSLPwd);
FCTX.SetDefaultPasswdCbUserdata(self);
}
  // ALPN offer/select; must be installed before the handshake. Inert when empty.
  Result:=InstallALPNProtocols;
  if not Result then
    begin
    DoneSession;
    Exit;
    end;
  gnutls_transport_set_int2(FSession,Socket.Handle,Socket.Handle);
  gnutls_handshake_set_timeout(FSession,GNUTLS_DEFAULT_HANDSHAKE_TIMEOUT);
end;

function TGNUTLSSocketHandler.DoneSession: Boolean;
begin
  FreeSession;
  FreeCredentials;
  Result:=True;
end;

function TGNUTLSSocketHandler.MaybeAllocateCredentials : Boolean;

begin
  Result:=Assigned(FCred);
  if Result then
    exit;
  Result:=CheckOK(gnutls_certificate_allocate_credentials(@FCred));
  if Result then
    Result:=CheckOK(gnutls_credentials_set(FSession, GNUTLS_CRD_CERTIFICATE, FCred));
end;

function TGNUTLSSocketHandler.LoadCertificate(aData,aKey : TSSLData) : Boolean;
var
  key,cert : tgnutls_datum_t;
  A,B: AnsiString;

begin
  result:=MaybeAllocateCredentials;
  if not Result then exit;
  if (aData.FileName='') then
    begin
    cert.data:=Pointer(aData.Value);
    cert.size:=Length(aData.Value);
    key.data:=Pointer(aKey.Value);
    key.size:=Length(aKey.Value);
    Result:=CheckOK(gnutls_certificate_set_x509_key_mem(FCred,@cert,@key,GNUTLS_X509_FMT_PEM));
    if not Result then
      Result:=CheckOK(gnutls_certificate_set_x509_key_mem(FCred,@cert,@key,GNUTLS_X509_FMT_DER));
    end
  else
  begin
    A:=aData.FileName;
    B:=aKey.FileName;
    Result:=CheckOK(gnutls_certificate_set_x509_key_file (FCred, PAnsiChar(A),PAnsiChar(B),GNUTLS_X509_FMT_PEM));
    if not Result then
      Result:=CheckOK(gnutls_certificate_set_x509_key_file (FCred, PAnsiChar(A),PAnsiChar(B),GNUTLS_X509_FMT_DER));
    end;
  if Result then
    Result:=CheckOK(gnutls_credentials_set(FSession, GNUTLS_CRD_CERTIFICATE, FCred));
end;

function TGNUTLSSocketHandler.LoadTrustedCertificate(aCertData : TSSLData) : Boolean;

var
  ca : tgnutls_datum_t;
  A : AnsiString;
begin
  MaybeAllocateCredentials;
  Result:=False;
  if (aCertData.FileName<>'') then
    begin
    A:=aCertData.FileName;
    Result:=CheckOK(gnutls_certificate_set_x509_trust_file(FCred,PAnsiChar(A),GNUTLS_X509_FMT_PEM));
    if not Result then
      Result:=CheckOK(gnutls_certificate_set_x509_trust_file(FCred,PAnsiChar(A),GNUTLS_X509_FMT_DER));
    end;
  if (Length(aCertData.Value)>0) then
    begin
    ca.data:=Pointer(aCertData.Value);
    ca.size:=Length(aCertData.Value);
    Result:=CheckOK(gnutls_certificate_set_x509_trust_mem(FCred,@ca,GNUTLS_X509_FMT_PEM));
    if not Result then
      Result:=CheckOK(gnutls_certificate_set_x509_trust_mem(FCred,@ca,GNUTLS_X509_FMT_DER));
    end;
end;

function TGNUTLSSocketHandler.SetTrustedCertificateDir(Const aFileName : string) : Boolean;

Var
  P : PAnsiChar;
  FN : AnsiString;
begin
  MaybeAllocateCredentials;
  FN:=aFileName;
  P:=PAnsiChar(FN);
  if DirectoryExists(aFileName) then
    begin
    Result:=CheckOK(gnutls_certificate_set_x509_trust_dir(FCred,P,GNUTLS_X509_FMT_PEM));
    if not Result then
      Result:=CheckOK(gnutls_certificate_set_x509_trust_dir(FCred,P,GNUTLS_X509_FMT_DER));
    end
  else
    begin
    Result:=CheckOK(gnutls_certificate_set_x509_trust_File(FCred,P,GNUTLS_X509_FMT_PEM));
    if not Result then
      Result:=CheckOK(gnutls_certificate_set_x509_trust_File(FCred,P,GNUTLS_X509_FMT_DER));
    end;
end;

function TGNUTLSSocketHandler.InitSslKeys: boolean;

begin
  Result:=(FSession<>Nil);
  if not Result then
    Exit;
  if not (CertificateData.NeedCertificateData) then
    Result:=LoadCertificate(CertificateData.Certificate,CertificateData.PrivateKey);
  if Result and Not CertificateData.TrustedCertificate.Empty then
    Result:=LoadTrustedCertificate(CertificateData.TrustedCertificate);
  if Result and (CertificateData.TrustedCertsDir<>'') then
    Result:=Result and SetTrustedCertificateDir(CertificateData.TrustedCertsDir);
  // If nothing was set, set defaults.
  if not Assigned(FCred) then
    begin
    Result:=MaybeAllocateCredentials;
    if Result then
      Result:=CheckOK(gnutls_certificate_set_x509_system_trust(FCred));
    end;
end;

constructor TGNUTLSSocketHandler.create;
begin
  inherited create;
  MaybeInitGNUTLS;
end;

destructor TGNUTLSSocketHandler.destroy;
begin
  DoneSession;
  FreeSession;
  FreeCredentials;
  inherited destroy;
end;

Procedure TGNUTLSSocketHandler.FreeSession;

begin
  If (FSession<>Nil) then
    begin
    gnutls_deinit(Fsession);
    Fsession:=Nil;
    end;
end;

Procedure TGNUTLSSocketHandler.FreeCredentials;

begin
  If (FCred<>Nil) then
    begin
    gnutls_certificate_free_credentials(FCred);
    FCred:=Nil;
    end;
end;

function TGNUTLSSocketHandler.DoHandShake : Boolean;

Var
  Ret : cInt;

begin
  Repeat
    ret:=Check(gnutls_handshake(FSession));
  until (ret>=0) or (gnutls_error_is_fatal(ret) <> 0);
  Result:=Ret>=0;
end;

function TGNUTLSSocketHandler.InstallALPNProtocols: Boolean;

var
  Spec : AnsiString;
  Toks : array of AnsiString;
  Datums : array of Tgnutls_datum_t;
  I,Start,Cnt : Integer;

  procedure AddToken(const aToken: AnsiString);
  var
    T : AnsiString;
  begin
    T:=Trim(aToken);
    if T='' then
      Exit;
    SetLength(Toks,Cnt+1);
    Toks[Cnt]:=T;
    Inc(Cnt);
  end;

begin
  Result:=True;
  Spec:=CertificateData.ALPNProtocols;
  if Spec='' then
    Exit;                              // no ALPN: leave the session unchanged
  if not Assigned(gnutls_alpn_set_protocols) then
    Exit(False);                       // ALPN requested but unsupported by libgnutls
  Toks:=Nil;
  Cnt:=0;
  Start:=1;
  for I:=1 to Length(Spec) do
    if Spec[I]=',' then
      begin
      AddToken(Copy(Spec,Start,I-Start));
      Start:=I+1;
      end;
  AddToken(Copy(Spec,Start,Length(Spec)-Start+1));   // trailing token
  if Cnt=0 then
    Exit;                              // only empty tokens
  // One datum per protocol; GnuTLS copies the names, so the locals may go out of
  // scope after the call. Server precedence so our offer order wins.
  SetLength(Datums,Cnt);
  for I:=0 to Cnt-1 do
    begin
    Datums[I].data:=PByte(PAnsiChar(Toks[I]));
    Datums[I].size:=Length(Toks[I]);
    end;
  Result:=CheckOK(gnutls_alpn_set_protocols(FSession,@Datums[0],Cnt,GNUTLS_ALPN_SERVER_PRECEDENCE));
end;

function TGNUTLSSocketHandler.GetSelectedALPNProtocol: string;

var
  D : Tgnutls_datum_t;

begin
  Result:='';
  if (FSession=Nil) or not Assigned(gnutls_alpn_get_selected_protocol) then
    Exit;
  D.data:=Nil;
  D.size:=0;
  // Datum points into session-owned memory: copy it, never free it.
  if (gnutls_alpn_get_selected_protocol(FSession,@D)=GNUTLS_E_SUCCESS)
     and (D.size>0) and (D.data<>Nil) then
    SetString(Result,PAnsiChar(D.data),D.size);
end;

procedure TGNUTLSSocketHandler.GetNegotiatedTLSNames(out aVersion, aCipher, aKX: string);

  function NameOf(P : PAnsiChar) : string;
  begin
    if P<>Nil then
      Result:=StrPas(P)
    else
      Result:='';
  end;

begin
  aVersion:='';
  aCipher:='';
  aKX:='';
  if FSession=Nil then
    Exit;
  if Assigned(gnutls_protocol_get_name) and Assigned(gnutls_protocol_get_version) then
    aVersion:=NameOf(gnutls_protocol_get_name(gnutls_protocol_get_version(FSession)));
  if Assigned(gnutls_cipher_get_name) and Assigned(gnutls_cipher_get) then
    aCipher:=NameOf(gnutls_cipher_get_name(gnutls_cipher_get(FSession)));
  if Assigned(gnutls_kx_get_name) and Assigned(gnutls_kx_get) then
    aKX:=NameOf(gnutls_kx_get_name(gnutls_kx_get(FSession)));
end;

function TGNUTLSSocketHandler.NegotiatedH2TLSFloorMet: Boolean;

var
  Ver,Ciph,KX : string;

begin
  GetNegotiatedTLSNames(Ver,Ciph,KX);
  Result:=H2TLSFloorMet(Ver,Ciph,KX);
end;

function TGNUTLSSocketHandler.Accept: Boolean;

var
  Ver,Ciph,KX : string;

begin
  Result:=InitSession(True);
  if Result then
    Result:=DoHandShake;
  // RFC 9113 §9.2: a negotiated h2 connection MUST meet the TLS floor; otherwise
  // refuse it. Only inspected when h2 was actually negotiated, so plain TLS and
  // HTTP/1.1-over-TLS connections are never affected.
  if Result and (GetSelectedALPNProtocol='h2') then
    begin
    GetNegotiatedTLSNames(Ver,Ciph,KX);
    if not H2TLSFloorMet(Ver,Ciph,KX) then
      begin
      SetGNUTLSLastErrorString(Format(SErrH2InadequateSecurity,[Ver,Ciph,KX]));
      DoneSession;
      Result:=False;
      end;
    end;
  SetSSLActive(Result);
end;


function TGNUTLSSocketHandler.Shutdown(BiDirectional : Boolean): boolean;

begin
  Result:=assigned(FSession);
  if Result then
    If Not BiDirectional then
      gnutls_bye(FSession, GNUTLS_SHUT_WR)
    else
      begin
      Result:=CheckOK(gnutls_bye(FSession, GNUTLS_SHUT_RDWR));
      if Result then
        Result:=fpShutdown(Socket.Handle,1)=0;
      end;
  If Result then
    Result:=DoneSession;
end;

function TGNUTLSSocketHandler.Send(Const Buffer; Count: Integer): Integer;

Var
  P : PByte;

begin
  P:=PByte(@Buffer);
  repeat
    Result:=Check(gnutls_record_send(FSession,P,Count));
    // On the blocking socket GNUTLS_E_AGAIN means that SO_SNDTIMEO (IOTimeout) passed
    if (Result=GNUTLS_E_AGAIN) and (Socket.IOTimeout>0) then
      begin
      FLastError:=EsockEWOULDBLOCK;
      Exit(-1);
      end;
  until (Result <> GNUTLS_E_AGAIN) and (Result <> GNUTLS_E_INTERRUPTED);
  if Result<0 then
    Result:=-1;
end;

function TGNUTLSSocketHandler.Recv(Const Buffer; Count: Integer): Integer;

Var
  P : PByte;

begin
  P:=PByte(@Buffer);
  repeat
    Result:=Check(gnutls_record_recv(FSession,P,Count));
    // On the blocking socket GNUTLS_E_AGAIN means that SO_RCVTIMEO (IOTimeout) passed
    if (Result=GNUTLS_E_AGAIN) and (Socket.IOTimeout>0) then
      begin
      FLastError:=EsockEWOULDBLOCK;
      Exit(-1);
      end;
  until (Result <> GNUTLS_E_AGAIN) and (Result <> GNUTLS_E_INTERRUPTED);
  if Result<0 then
    Result:=-1;
end;

function TGNUTLSSocketHandler.BytesAvailable: Integer;
begin
  if Assigned(FSession) then
    Result:=gnutls_record_check_pending(FSession)
  else
    Result:=0;
end;

Function TGNUTLSSocketHandler.GNUTLSLastError: integer;
begin
  Result:=FGNUTLSLastError;
end;

function TGNUTLSSocketHandler.GetLastSSLErrorString: String;
begin
  Result:=FGNUTLSLastErrorString;
end;

function TGNUTLSSocketHandler.GetLastSSLErrorCode: Integer;
begin
  Result:=FGNUTLSLastError;
end;

initialization
  TSSLSocketHandler.SetDefaultHandlerClass(TGNUTLSSocketHandler);
end.

