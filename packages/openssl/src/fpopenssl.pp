{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 1999-2000 by the Free Pascal development team

    Small OOP wrapper around OpenSSL unit.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpopenssl;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{.$DEFINE DUMPCERT}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Net.Sslbase, Api.Openssl, System.CTypes;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, sslbase, openssl, ctypes;
{$ENDIF FPC_DOTTEDUNITS}

{$IFDEF DUMPCERT}
Const
  DumpCertFile = 'x509.txt';
{$ENDIF}

Type
  { TSSLContext }

  TSSLContext = Class;
  TRTlsExtCtx = record
    CTX: TSSLContext;
    domains: array of string; // SSL Certificate with one or more alternative names (SAN)
  end;
  TTlsExtCtx = array of TRTlsExtCtx;
  PTlsExtCtx = ^TTlsExtCtx;

  TSSLContext = Class(TObject)
  private
    FCTX: PSSL_CTX;
    FSNIHosts: TTlsExtCtx;
    FALPNWire : TBytes;   // ALPN preference list, [len][bytes]… wire form (RFC 7301); read by the unit-level ALPN select callback
    function UsePrivateKey(pkey: SslPtr): cInt;
    function UsePrivateKeyASN1(pk: cInt; d: String; len: cLong): cInt;
    function UsePrivateKeyASN1(pk: cInt; d: TBytes; len: cLong): cInt;
    function UsePrivateKeyFile(const Afile: String; Atype: cInt): cInt;
  Public
    Constructor Create(AContext : PSSL_CTX = Nil); overload;
    // New context for AType: stAny negotiates the highest common version from TLS 1.2 on, stTLSv1_3 only TLS 1.3,
    // the other values only their own version
    Constructor Create(AType : TSSLType); overload;
    Destructor Destroy; override;
    Function SetCipherList(Var ACipherList : AnsiString) : Integer;
    // Install an ALPN protocol list (comma-separated, e.g. 'h2,http/1.1'): builds the
    // [len][bytes]… wire buffer, sets the client offer and the server select callback.
    // Returns the underlying SslCtxSetAlpnProtos result (0 == success, inverted!); an
    // empty/whitespace-only list installs nothing and returns non-zero (failure).
    Function SetALPNProtocols(const aProtocols: AnsiString): Integer;
    procedure SetVerify(mode: Integer; arg2: TSSLCTXVerifyCallback);
    procedure SetDefaultPasswdCb(cb: PPasswdCb);
    procedure SetDefaultPasswdCbUserdata(u: SslPtr);
    Function UsePrivateKey(Data : TSSLData) : cint;
    // Use certificate.
    Function UseCertificate(Data : TSSLData) : cint;
    function UseCertificateASN1(len: cLong; d: String):cInt; overload; deprecated 'use TBytes overload';
    function UseCertificateASN1(len: cLong; buf: TBytes):cInt; overload;
    function UseCertificateFile(const Afile: String; Atype: cInt):cInt;
    function UseCertificateChainFile(const Afile: PAnsiChar):cInt;
    function UseCertificate(x: SslPtr):cInt;
    function LoadVerifyLocations(const CAfile: String; const CApath: String):cInt;
    // OpenSSL's own trust store: the system's CA certificates on most Unix systems
    function SetDefaultVerifyPaths:cInt;
    function LoadPFX(Const S,APassword : AnsiString) : cint; deprecated 'use TBytes overload';
    // Loads key, certificate and chain from PKCS#12 data; 1 on success, 0 or -1 on failure. On OpenSSL 3 a file
    // with legacy encryption (RC2, 3DES) is read with the legacy provider, loaded for this call only.
    function LoadPFX(Const Buf : TBytes;APassword : AnsiString) : cint;
    // Loads key, certificate and chain from Data.Value, or from file Data.FileName; -1 when Data is empty.
    // ESSL when the file cannot be read.
    function LoadPFX(Data : TSSLData; Const APAssword : Ansistring) : cint;
    function SetOptions(AOptions: cLong): cLong;
    // Set the minimum negotiated TLS protocol version (e.g. TLS1_2_VERSION).
    // Returns the SslCTXCtrl result (1 == success). Used to enforce the RFC 9113
    // §9.2 floor (TLS >= 1.2) when h2 is offered (Story 4.5).
    Function SetMinProtoVersion(aVersion : cInt) : cLong;
    procedure SetTlsextServernameCallback(cb: PCallbackCb);
    procedure SetTlsextServernameArg(ATlsextcbp: SslPtr);
    // Switch to the context in ATlsextcbp whose domains contain the client's SNI name, compared case-insensitively.
    // Entry 0 is this context; an unknown name is not acknowledged and keeps this context.
    // This context keeps a reference to the table; the contexts in it must outlive this context.
    // Each context needs its own settings (ALPN, verification, protocol versions): they are not inherited.
    procedure ActivateServerSNI(ATlsextcbp: TTlsExtCtx);
    procedure SetEcdhAuto(const onoff: boolean);
    Property CTX: PSSL_CTX Read FCTX;
  end;

  TSSL = Class(TObject)
  Public
    FSSL : PSSL;
  Public
    Constructor Create(ASSL : PSSL = Nil);
    Constructor Create(AContext : TSSLContext);
    destructor Destroy; override;
    function SetFd(fd: cInt):cInt;
    function Accept : cInt;
    function Connect : cInt;
    function Shutdown : cInt;
    function Read(buf: SslPtr; num: cInt):cInt;
    function Peek(buf: SslPtr; num: cInt):cInt;
    function Write(buf: SslPtr; num: cInt):cInt;
    Function PeerCertificate : PX509;
    function Ctrl(cmd: cInt; larg: clong; parg: Pointer): cInt;
    // Sets the SNI host name sent to the server
    function SetTlsextHostName(const aHostName: AnsiString): cInt;
    function Pending:cInt;
    Function GetError(AResult :cint) : cint;
    function GetCurrentCipher :SslPtr;
    function Version: String;
    function PeerName: string;
    // Subject name hash of the peer certificate, as in openssl x509 -subject_hash; 0 without peer certificate
    function PeerNameHash: cardinal;
    function PeerSubject : String;
    Function PeerIssuer : String;
    // Serial number of the peer certificate; -1 without peer certificate or when it does not fit in an Integer
    Function PeerSerialNo : Integer;
    // Serial number of the peer certificate as upper case hexadecimal digits; '' without peer certificate
    Function PeerSerialNoHex : String;
    // Raw MD5 digest of the peer certificate
    Function PeerFingerprint : String; overload; deprecated 'pass a digest name, e.g. SHA256';
    // Raw digest of the peer certificate with digest algorithm name; '' without peer certificate or when the digest is unavailable
    Function PeerFingerprint(const name: string) : String; overload;
    Function CertInfo : String;
    function CipherName: string;
    function CipherBits: integer;
    function CipherAlgBits: integer;
    Function VerifyResult : Integer;
    function Set1Host(const hostname: string): Integer;
    // Negotiated ALPN protocol after a completed handshake; '' when nothing negotiated.
    function GetSelectedALPNProtocol: AnsiString;
    Property SSL: PSSL Read FSSL;
  end;


  TOpenSSLX509Certificate = Class (TX509Certificate)
  Protected
    // New RSA key of KeySize bits; ESSL when it cannot be generated
    function CreateKey: PEVP_PKEY; virtual;
    procedure SetNameData(x: PX509); virtual;
    procedure SetTimes(x: PX509); virtual;
    // Sets Serial, or a random positive 128-bit serial when Serial is 0
    procedure SetSerial(x: PX509); virtual;
    // Adds basicConstraints, keyUsage and subjectAltName for HostName
    procedure SetExtensions(x: PX509); virtual;
    // subjectAltName value for HostName: DNS or IP entries
    function SubjectAltName: AnsiString; virtual;
  Public
    Function CreateCertificateAndKey : TCertAndKey; override;
  end;

  ESSL = Class(Exception);

Function BioToString(B : PBIO; FreeBIO : Boolean = False) : AnsiString;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.DateUtils;
{$ELSE FPC_DOTTEDUNITS}
uses dateutils;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrCountNotGetContext = 'Failed to create SSL Context';
  SErrFailedToCreateSSL = 'Failed to create SSL';
  SErrCertSerial = 'Failed to set the certificate serial number';
  SErrCertExtension = 'Failed to add certificate extension %s';
  SErrCertSign = 'Failed to sign the certificate';
  SErrKeyGen = 'Failed to generate an RSA key of %d bits';
  SErrCertTime = 'Failed to set the certificate validity period';
  SErrReadPFX = 'Cannot read PKCS#12 file "%s": %s';


Function BioToString(B : PBIO; FreeBIO : Boolean = False) : AnsiString;

Var
  L,RL : Integer;
begin
  l:=bioctrlpending(B);
  Result:=StringOfChar(#0,l);
  RL:=BioRead(B,Result,L);
  if (RL>0) then
    SetLength(Result,RL)
  else
    SetLength(Result,0);
  if FreeBio then
    BioFreeAll(B);
end;

Function BioToTBytes(B : PBIO; FreeBIO : Boolean = False) : TBytes;

Var
  L,RL : Integer;
begin
  l:=bioctrlpending(B);
  SetLength(Result,l);
  FillChar(Result[0],L,0);
  RL:=BioRead(B,Result,L);
  if (RL>0) then
    SetLength(Result,RL)
  else
    SetLength(Result,0);
  if FreeBio then
    BioFreeAll(B);
end;

// OpenSSL servername callback: switches aSSL to the context of the TTlsExtCtx entry at aArg matching the SNI name.
function SelectSNIContextCallback(aSSL: PSSL; aAlert: PCInt; aArg: Pointer): cInt; cdecl;

var
  lHostName: AnsiString;
  lIdx, lDom, lFound: Integer;
  lHosts: TTlsExtCtx;

begin
  Result := SSL_TLSEXT_ERR_OK;
  lHostName := SSLGetServername(aSSL, TLSEXT_NAMETYPE_host_name);
  if (lHostName = '') or (aArg = nil) then
    Exit;
  lFound := -1;
  // Borrow the table without reference counting
  Pointer(lHosts) := aArg;
  try
    for lIdx := 0 to Length(lHosts)-1 do
    begin
      for lDom := 0 to Length(lHosts[lIdx].domains)-1 do
        if SameText(lHostName, lHosts[lIdx].domains[lDom]) then
        begin
          lFound := lIdx;
          Break;
        end;
      if lFound <> -1 then
        Break;
    end;
    if lFound = -1 then
      Result := SSL_TLSEXT_ERR_NOACK
    else if lFound > 0 then // first one should be the main certificate
      if SslSetSslCtx(aSSL, lHosts[lFound].CTX.CTX) = nil then
        Result := SSL_TLSEXT_ERR_ALERT_FATAL;
  finally
    Pointer(lHosts) := nil;
  end;
end;

{ TOpenSSLX509Certificate }


procedure TOpenSSLX509Certificate.SetNameData(x: PX509);

Var
  ND : PX509_NAME;
  S : AnsiString;

  Procedure SetEntry(aCode,aValue : AnsiString);

  begin
    if (AValue<>'') then
      X509NameAddEntryByTxt(ND, aCode, $1001, aValue, -1, -1, 0);
  end;

begin
  ND:=X509GetSubjectName(x);
  S:=Country;
  if S='' then
    S:='BE';
  SetEntry('C',S);
  S:=CommonName;
  if S='' then
    S:=HostName;
  if S='' then
    S:='localhost';
  SetEntry('CN',S);
  SetEntry('O',Organization);
  x509SetIssuerName(x,ND);
end;

// ASN.1 time string for local time aLocal in UTC: UTCTime for 1950-2049, GeneralizedTime otherwise (RFC 5280)
function CertTimeString(aLocal: TDateTime): AnsiString;

var
  lUTC: TDateTime;
  lYear: Word;

begin
  lUTC:=LocalTimeToUniversal(aLocal);
  lYear:=YearOf(lUTC);
  if (lYear>=1950) and (lYear<=2049) then
    Result:=FormatDateTime('yymmddhhnnss"Z"',lUTC)
  else
    Result:=FormatDateTime('yyyymmddhhnnss"Z"',lUTC);
end;


Procedure TOpenSSLX509Certificate.SetTimes(x : PX509);

var
  lTime : PASN1_TIME;

begin
  lTime:=PASN1_TIME(Asn1UtctimeNew);
  if lTime=nil then
    raise ESSL.Create(SErrCertTime);
  try
    if (ASN1TimeSetString(lTime,PAnsiChar(CertTimeString(ValidFrom)))<>1)
       or (X509SetNotBefore(x,lTime)<>1) then
      raise ESSL.Create(SErrCertTime);
    if (ASN1TimeSetString(lTime,PAnsiChar(CertTimeString(ValidTo)))<>1)
       or (X509SetNotAfter(x,lTime)<>1) then
      raise ESSL.Create(SErrCertTime);
  finally
    Asn1UtctimeFree(PASN1_UTCTIME(lTime));
  end;
end;


procedure TOpenSSLX509Certificate.SetSerial(x: PX509);

var
  lBuf: array[0..15] of Byte;
  lBN: PBIGNUM;

begin
  if Serial>0 then
    begin
    if Asn1IntegerSet(X509GetSerialNumber(x),Serial)<>1 then
      raise ESSL.Create(SErrCertSerial);
    Exit;
    end;
  if RAND_bytes(@lBuf[0],SizeOf(lBuf))<>1 then
    raise ESSL.Create(SErrCertSerial);
  // Positive, and without a leading zero byte in the DER encoding
  lBuf[0]:=(lBuf[0] and $7F) or $40;
  lBN:=BN_bin2bn(@lBuf[0],SizeOf(lBuf),nil);
  if lBN=nil then
    raise ESSL.Create(SErrCertSerial);
  try
    if BN_to_ASN1_INTEGER(lBN,X509GetSerialNumber(x))=nil then
      raise ESSL.Create(SErrCertSerial);
  finally
    BN_free(lBN);
  end;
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


function TOpenSSLX509Certificate.SubjectAltName: AnsiString;

var
  lHost: AnsiString;

begin
  lHost:=HostName;
  if (lHost='') or SameText(lHost,'localhost') then
    Result:='DNS:localhost,IP:127.0.0.1,IP:::1'
  else if IsIPv4Address(lHost) or (Pos(':',lHost)>0) then
    Result:='IP:'+lHost
  else
    Result:='DNS:'+lHost;
end;


procedure TOpenSSLX509Certificate.SetExtensions(x: PX509);

  procedure AddExtension(aNid: cint; const aName, aValue: AnsiString);

  var
    lCtx: TX509V3_CTX;
    lExt: PX509_EXTENSION;

  begin
    FillChar(lCtx,SizeOf(lCtx),0);
    X509V3_set_ctx(@lCtx,x,x,nil,nil,0);
    lExt:=X509V3_EXT_conf_nid(nil,@lCtx,aNid,PAnsiChar(aValue));
    if lExt=nil then
      raise ESSL.CreateFmt(SErrCertExtension,[aName]);
    try
      if X509_add_ext(x,lExt,-1)<>1 then
        raise ESSL.CreateFmt(SErrCertExtension,[aName]);
    finally
      X509_EXTENSION_free(lExt);
    end;
  end;

begin
  AddExtension(NID_basic_constraints,'basicConstraints','critical,CA:FALSE');
  AddExtension(NID_key_usage,'keyUsage','critical,digitalSignature,keyEncipherment');
  AddExtension(NID_subject_alt_name,'subjectAltName',SubjectAltName);
end;


function TOpenSSLX509Certificate.CreateKey : PEVP_PKEY;

Var
  lCtx: PEVP_PKEY_CTX;

begin
  Result:=nil;
  lCtx:=EVP_PKEY_CTX_new_id(EVP_PKEY_RSA,nil);
  if lCtx=nil then
    raise ESSL.CreateFmt(SErrKeyGen,[KeySize]);
  try
    if (EVP_PKEY_keygen_init(lCtx)<=0)
       or (EVP_PKEY_CTX_ctrl(lCtx,EVP_PKEY_RSA,EVP_PKEY_OP_KEYGEN,EVP_PKEY_CTRL_RSA_KEYGEN_BITS,KeySize,nil)<=0)
       or (EVP_PKEY_keygen(lCtx,Result)<=0) then
      raise ESSL.CreateFmt(SErrKeyGen,[KeySize]);
  finally
    EVP_PKEY_CTX_free(lCtx);
  end;
end;

function TOpenSSLX509Certificate.CreateCertificateAndKey: TCertAndKey;

var
  pk: PEVP_PKEY;
  x: PX509;
  b: PBIO;
{$IFDEF DUMPCERT}
  s : string;
{$ENDIF}

begin
  SetLength(Result.Certificate,0);
  SetLength(Result.PrivateKey,0);
  pk := nil;
  x := X509New;
  try
    X509SetVersion(x, Version-1);
    SetSerial(x);
    SetTimes(X);
    pk:=CreateKey;
    if (pk=nil) or (X509SetPubkey(x, pk)<>1) then
      raise ESSL.CreateFmt(SErrKeyGen,[KeySize]);
    SetNameData(x);
    if Version>=3 then
      SetExtensions(x);
    if x509Sign(x,pk,EvpGetDigestByName('SHA256'))<=0 then
      raise ESSL.Create(SErrCertSign);
    // Certificate
    b := BioNew(BioSMem);
    i2dX509Bio(b, x);
    Result.Certificate:=BioToTbytes(B,True);
    // Private key
    b := BioNew(BioSMem);
    i2dPrivatekeyBio(b, pk);
    Result.PrivateKey:=BioToTbytes(B,True);
{$IFDEF DUMPCERT}
    b := BioNew(BioSMem);
    PEM_write_bio_X509(b,x);
    S:=BioToString(B,True);
    With TStringList.Create do
      try
        Add(S);
        SaveToFile(IncludeTrailingPathDelimiter(GetTempDir)+DumpCertFile);
      finally
        Free;
      end;
{$ENDIF}
  finally
    X509free(x);
    EvpPkeyFree(pk);
  end;
end;

{ TSSLContext }

Constructor TSSLContext.Create(AContext: PSSL_CTX);
begin
  FCTX:=AContext
end;

Constructor TSSLContext.Create(AType: TSSLType);

Var
  C : PSSL_CTX;

begin
  C := nil;
  Case AType of
    stAny:
      begin
        if Assigned(SslTLSMethod) then
          C := SslCtxNew(SslTLSMethod)
        else
          C := SslCtxNew(SslMethodV23);
        if C<>nil then
          SslCtxSetMinProtoVersion(C,TLS1_2_VERSION);
      end;
    stSSLv2: C := SslCtxNew(SslMethodV2);
    stSSLv3: C := SslCtxNew(SslMethodV3);
    stTLSv1: C := SslCtxNew(SslMethodTLSV1);
    stTLSv1_1: C := SslCtxNew(SslMethodTLSV1_1);
    stTLSv1_2: C := SslCtxNew(SslMethodTLSV1_2);
    stTLSv1_3:
      begin
        // there is no TLSv1_3_method, use TLS_method with minimum TLS 1.3
        if Assigned(SslTLSMethod) then
          C := SslCtxNew(SslTLSMethod)
        else
          C := SslCtxNew(SslMethodV23);
        if C<>nil then
          SslCtxSetMinProtoVersion(C,TLS1_3_VERSION);
      end;
  end;
  if (C=Nil) then
     Raise ESSL.Create(SErrCountNotGetContext);
  Create(C);
end;

Destructor TSSLContext.Destroy;
begin
  if Length(FSNIHosts)>0 then
    SetTlsextServernameArg(nil);
  FSNIHosts:=nil;
  SslCtxFree(FCTX);
  inherited Destroy;
end;

Function TSSLContext.SetCipherList(Var ACipherList: AnsiString): Integer;

begin
  Result:=SSLCTxSetCipherList(FCTX,ACipherList);
end;

{ Server-side ALPN select callback (plain cdecl function — no implicit Self — typed
  exactly as openssl.pas's TAlpnSelectCb). Recovers the TSSLContext from arg (Self,
  passed at install time) and lets OpenSSL pick from the client offer (in_/inlen) using
  our server preference wire list (FALPNWire). Returns SSL_TLSEXT_ERR_OK to accept; on
  no-overlap returns SSL_TLSEXT_ERR_ALERT_FATAL (RFC 7301 §3.2 no_application_protocol —
  NOT NOACK, which is the wrong NPN-era "continue without ALPN" semantics for h2). }
function ALPNSelectCallback(ssl: PSSL; out_: PPByte; outlen: PByte;
                            in_: PByte; inlen: cuint; arg: Pointer): cint; cdecl;
var
  Ctx : TSSLContext;
  r   : cint;
begin
  Ctx := TSSLContext(arg);
  if (Ctx = nil) or (Length(Ctx.FALPNWire) = 0) then
    Exit(SSL_TLSEXT_ERR_ALERT_FATAL);
  r := SslSelectNextProto(out_, outlen,
                          @Ctx.FALPNWire[0], Length(Ctx.FALPNWire),  // server prefs
                          in_, inlen);                               // client offer
  if r = OPENSSL_NPN_NEGOTIATED then
    Result := SSL_TLSEXT_ERR_OK            // 0 — accept; OpenSSL copies out_ itself
  else
    Result := SSL_TLSEXT_ERR_ALERT_FATAL;  // 2 — RFC 7301 §3.2 no_application_protocol
end;

Function TSSLContext.SetALPNProtocols(const aProtocols: AnsiString): Integer;

  // Append one length-prefixed token ([len][bytes]) to FALPNWire after trimming;
  // empty tokens are skipped. Raises ESSL for a token that cannot be length-prefixed.
  procedure AppendToken(const aToken: AnsiString);
  var
    Tok : AnsiString;
    L : Integer;
  begin
    Tok:=Trim(aToken);
    if Tok='' then
      Exit;                              // skip empty tokens
    if Length(Tok)>255 then              // cannot length-prefix in a single byte
      Raise ESSL.CreateFmt('ALPN protocol name too long (%d bytes): %s',[Length(Tok),Tok]);
    L:=Length(FALPNWire);
    SetLength(FALPNWire,L+1+Length(Tok));
    FALPNWire[L]:=Byte(Length(Tok));     // [len]
    Move(Tok[1],FALPNWire[L+1],Length(Tok)); // [bytes]  (1-based string -> 0-based TBytes)
  end;

var
  I,Start : Integer;
begin
  SetLength(FALPNWire,0);
  // Manual comma split (no type-helper dependency): emit each [Start..I-1] slice.
  Start:=1;
  for I:=1 to Length(aProtocols) do
    if aProtocols[I]=',' then
      begin
      AppendToken(Copy(aProtocols,Start,I-Start));
      Start:=I+1;
      end;
  AppendToken(Copy(aProtocols,Start,Length(aProtocols)-Start+1)); // trailing token
  if Length(FALPNWire)=0 then
    begin
    // No valid tokens: install nothing, signal failure (non-zero) — never a false success.
    Result:=1;
    Exit;
    end;
  { NB: SSL_CTX_set_alpn_protos returns 0 on SUCCESS (inverted!) }
  Result:=SslCtxSetAlpnProtos(FCTX,@FALPNWire[0],Length(FALPNWire)); // client offer
  SslCtxSetAlpnSelectCb(FCTX,@ALPNSelectCallback,Self);             // server side
end;

procedure TSSLContext.SetVerify(mode: Integer; arg2: TSSLCTXVerifyCallback);
begin
  SslCtxSetVerify(FCtx,Mode,arg2);
end;

procedure TSSLContext.SetDefaultPasswdCb(cb: PPasswdCb);
begin
  SslCtxSetDefaultPasswdCb(Fctx,cb)
end;

procedure TSSLContext.SetDefaultPasswdCbUserdata(u: SslPtr);
begin
  SslCtxSetDefaultPasswdCbUserdata(FCTX,u);
end;

function TSSLContext.UsePrivateKey(pkey: SslPtr):cInt;
begin
  Result:=SslCtxUsePrivateKey(FCTX,pkey);
end;

function TSSLContext.UsePrivateKeyASN1(pk: cInt; d: String; len: cLong):cInt;
begin
  Result:=SslCtxUsePrivateKeyASN1(pk,FCtx,d,len);
end;

function TSSLContext.UsePrivateKeyASN1(pk: cInt; d: TBytes; len: cLong): cInt;
begin
  Result:=SslCtxUsePrivateKeyASN1(pk,FCtx,d,len);
end;

function TSSLContext.UsePrivateKeyFile(const Afile: String; Atype: cInt):cInt;
begin
  Result:=SslCtxUsePrivateKeyFile(FCTX,AFile,AType);
end;


Function TSSLContext.UsePrivateKey(Data: TSSLData): cint;

Var
  FN : String;
  l : integer;
  lKey : PEVP_PKEY;
  lData : PByte;

begin
  Result:=-1;
  L:=Length(Data.Value);
  If (l<>0) then
    begin
    lData:=PByte(Data.Value);
    lKey:=d2i_AutoPrivateKey(Nil,@lData,L);
    if lKey=Nil then
      Exit(0);
    try
      Result:=UsePrivateKey(lKey);
    finally
      EvpPkeyFree(lKey);
    end;
    end
  else if (Data.FileName<>'') then
    begin
    FN:=Data.FileName;
    Result:=UsePrivateKeyFile(FN,SSL_FILETYPE_PEM);
    if (Result<>1) then
      begin
      Result:=UsePrivateKeyFile(FN,SSL_FILETYPE_ASN1);
      if Result=1 then
        ErrClearError;
      end;
    end;
end;

Function TSSLContext.UseCertificate(Data: TSSLData): cint;

Var
  l : integer;
  FN : String;

begin
  Result:=-1;
  L:=Length(Data.Value);
  if (L<>0) then
    Result:=UseCertificateASN1(length(Data.Value),Data.Value)
  else if (Data.FileName<>'') then
    begin
    FN:=Data.FileName;
    Result:=UseCertificateChainFile(PAnsiChar(FN));
    if Result<>1 then
       begin
       Result:=UseCertificateFile(FN,SSL_FILETYPE_PEM);
       if (Result<>1) then
         Result:=UseCertificateFile(FN,SSL_FILETYPE_ASN1);
       end;
    end
end;

function TSSLContext.UseCertificateASN1(len: cLong; d: String): cInt;
begin
  Result:=sslctxUseCertificateASN1(FCTX,len,d);
end;

function TSSLContext.UseCertificateASN1(len: cLong; buf: TBytes): cInt;
begin
  Result:=sslctxUseCertificateASN1(FCTX,len,Buf);
end;

function TSSLContext.UseCertificateFile(const Afile: String; Atype: cInt): cInt;
begin
  Result:=sslctxUseCertificateFile(FCTX,Afile,Atype);
end;

function TSSLContext.UseCertificateChainFile(const Afile: PAnsiChar): cInt;
begin
  Result:=sslctxUseCertificateChainFile(FCTX,Afile);
end;

function TSSLContext.UseCertificate(x: SslPtr): cInt;
begin
  Result:=SSLCTXusecertificate(FCTX,X);
end;

function TSSLContext.LoadVerifyLocations(const CAfile: String; const CApath: String): cInt;
begin
  Result:=SslCtxLoadVerifyLocations(FCTX,CAfile,CApath);
end;

function TSSLContext.SetDefaultVerifyPaths: cInt;
begin
  Result:=SslCtxSetDefaultVerifyPaths(FCTX);
end;

function TSSLContext.LoadPFX(Const S, APassword: AnsiString): cint;

var
  Buf : TBytes;

begin
  Buf:=Default(TBytes);
  SetLength(Buf,Length(S));
  if Length(S)>0 then
    Move(S[1],Buf[0],Length(S));
  Result:=LoadPFX(Buf,APAssword);
end;

function TSSLContext.LoadPFX(const Buf: TBytes; APassword: AnsiString): cint;

var
  b: PBIO;
  p12,c,pk,ca: SslPtr;
  lLegacy: Pointer;
  lParsed: Boolean;

begin
  Result:=-1;
  c:=nil;
  pk:=nil;
  ca:=nil;
  p12:=Nil;
  if Length(Buf)=0 then
    Exit;
  b:=BioNew(BioSMem);
  if b=Nil then
    Exit;
  try
    if BioWrite(b,Buf,Length(Buf))<>Length(Buf) then
      Exit;
    p12:=d2iPKCS12bio(b,nil);
    if Assigned(p12) then
      begin
      lParsed:=PKCS12parse(p12,APassword,pk,c,ca)>0;
      if not lParsed then
        begin
        // Retry with the OpenSSL 3 legacy provider (RC2, 3DES), loaded only for this call
        lLegacy:=OSSL_PROVIDER_try_load(nil,'legacy',1);
        if lLegacy<>nil then
          try
            ErrClearError;
            lParsed:=PKCS12parse(p12,APassword,pk,c,ca)>0;
          finally
            OSSL_PROVIDER_unload(lLegacy);
          end;
        end;
      if lParsed then
        begin
        Result:=UseCertificate(c);
        if (Result>0) then
          Result:=UsePrivateKey(pk);
        // SSL_CTX_set1_chain: the context takes its own references to the certificates
        if (Result>0) and (ca<>nil) then
          if SslCTXCtrl(FCTX,SSL_CTRL_CHAIN,1,ca)<>1 then
            Result:=0;
        // Clear error queue entries that PKCS12_parse leaves on success
        if Result>0 then
          ErrClearError;
        end;
      end;
  finally
    if pk<>Nil then
      EvpPkeyFree(pk);
    if c<>nil then
      X509free(c);
    if ca<>nil then
      SkX509PopFree(ca);
    if p12<>Nil then
      PKCS12free(p12);
    BioFreeAll(b);
  end;
end;

function TSSLContext.LoadPFX(Data: TSSLData; Const APAssword : Ansistring): cint;

Var
  B : TBytes;

begin
  Result:=-1;
  B:=Default(TBytes);
  if (Length(Data.Value)<>0) then
    B:=Data.Value
  else if (Data.FileName<>'') then
    try
      With TFileStream.Create(Data.FileName,fmOpenRead or fmShareDenyNone) do
        Try
          SetLength(B,Size);
          if Size>0 then
            ReadBuffer(B[0],Size);
        finally
          Free;
        end;
    except
      on E: Exception do
        raise ESSL.CreateFmt(SErrReadPFX,[Data.FileName,E.Message]);
    end
  else
    Exit;
  Result:=LoadPFX(B,APassword);
end;

function TSSLContext.SetOptions(AOptions: cLong): cLong;
begin
  result := SslCtxSetOptions(FCTX, AOptions);
end;

function TSSLContext.SetMinProtoVersion(aVersion: cInt): cLong;
begin
  Result := SslCtxSetMinProtoVersion(FCTX, aVersion);
end;

procedure TSSLContext.SetTlsextServernameCallback(cb: PCallbackCb);
begin
  SslCtxSetTlsextServernameCallback(FCTX, cb);
end;

procedure TSSLContext.SetTlsextServernameArg(ATlsextcbp: SslPtr);
begin
  SslCtxSetTlsextServernameArg(FCTX, ATlsextcbp);
end;

procedure TSSLContext.ActivateServerSNI(ATlsextcbp: TTlsExtCtx);
begin
  FSNIHosts := ATlsextcbp;
  SetTlsextServernameCallback(@SelectSNIContextCallback);
  SetTlsextServernameArg(Pointer(FSNIHosts));
end;

procedure TSSLContext.SetEcdhAuto(const onoff: boolean);
var larg: clong;
begin
  if onoff then
    larg := 1
  else
    larg := 0;
  SslCtxCtrl(FCTX, SSL_CTRL_SET_ECDH_AUTO, larg, nil);
end;

{ TSSL }

Constructor TSSL.Create(ASSL: PSSL);
begin
  FSSL:=ASSL;
end;

Constructor TSSL.Create(AContext: TSSLContext);
begin
  FSSL:=Nil;
  if Assigned(AContext) and Assigned(AContext.CTX) then
    FSSL:=sslNew(AContext.CTX);
  If (FSSL=Nil) then
    Raise ESSL.Create(SErrFailedToCreateSSL)
end;

destructor TSSL.Destroy;
begin
  sslfree(FSSL);
  inherited Destroy;
end;

function TSSL.Ctrl(cmd: cInt; larg: clong; parg: Pointer): cInt;

begin
  Result:=sslCtrl(fSSL,cmd,larg,parg);
end;

function TSSL.SetTlsextHostName(const aHostName: AnsiString): cInt;

begin
  Result:=SslSetTlsextHostName(fSSL,PAnsiChar(aHostName));
end;


function TSSL.SetFd(fd: cInt): cInt;
begin
  Result:=sslSetFD(fSSL,fd);
end;

function TSSL.Accept: cInt;
begin
  Result:=sslAccept(fSSL);
end;

function TSSL.Connect: cInt;
begin
  Result:=sslConnect(fSSL);
end;

function TSSL.Shutdown: cInt;
begin
  Result:=sslShutDown(fSSL);
end;

function TSSL.Read(buf: SslPtr; num: cInt): cInt;
begin
  Result:=sslRead(FSSL,buf,num);
end;

function TSSL.Peek(buf: SslPtr; num: cInt): cInt;
begin
  Result:=sslPeek(FSSL,buf,num);
end;

function TSSL.Write(buf: SslPtr; num: cInt): cInt;
begin
  Result:=sslWrite(FSSL,buf,num);
end;

Function TSSL.PeerCertificate: PX509;
begin
  Result:=sslGetPeercertificate(FSSL);
end;

function TSSL.Pending: cInt;
begin
  Result:=sslPending(FSSL);
end;

Function TSSL.GetError(AResult: cint): cint;
begin
  Result:=SslGetError(FSsl,AResult);
end;

function TSSL.GetCurrentCipher: SslPtr;
begin
  Result:=SSLGetCurrentCipher(FSSL);
end;

function TSSL.Version: String;
begin
  Result:=SSlGetVersion(FSsl);
end;

function TSSL.PeerName: string;
var
  s : ansistring;
  p : Integer;
begin
  Result:='';
  S:=PeerSubject;
  P:=Pos('/CN=', S);
  if (P>0) then
    begin
    Delete(S,1,P+3);
    P:=Pos('/',S);
    if (P>0) then
      Result:=Copy(S,1,P-1)
    else
      Result := S;
    end
end;

function TSSL.PeerNameHash: cardinal;
var
  C : PX509;
begin
  Result:=0;
  c:=PeerCertificate;
  if (C=Nil) then
    exit;
  try
    Result:=X509NameHash(X509GetSubjectName(C));
  finally
    X509Free(C);
  end;
end;

function TSSL.PeerSubject: String;
var
  c : PX509;
  s : ansistring;

begin
  Result:='';
  S:='';
  c:=PeerCertificate;
  if Assigned(c) then
    try
      setlength(s, 4096);
      Result:=X509NameOneline(X509GetSubjectName(c),s,Length(s));
    finally
      X509Free(c);
    end;
end;

Function TSSL.PeerIssuer: String;

var
  C: PX509;
  S: ansistring;

begin
  Result:='';
  C:=PeerCertificate;
  if (C=Nil) then
    Exit;
  try
    S:=StringOfChar(#0,4096);
    Result:=X509NameOneline(X509GetIssuerName(C),S,4096);
  finally
    X509Free(C);
  end;
end;

Function TSSL.PeerSerialNo: Integer;
var
  C : PX509;
  SN : PASN1_INTEGER;

begin
  Result:=-1;
  C:=PeerCertificate;
  if (C=Nil) then
    exit;
  try
    SN:=X509GetSerialNumber(C);
    Result:=Asn1IntegerGet(SN);
  finally
    X509Free(C);
  end;
end;

Function TSSL.PeerSerialNoHex: String;
var
  C : PX509;
  B : PBIO;

begin
  Result:='';
  C:=PeerCertificate;
  if (C=Nil) then
    exit;
  try
    B:=BioNew(BioSMem);
    if B=Nil then
      exit;
    if i2aAsn1Integer(B,X509GetSerialNumber(C))>0 then
      Result:=BioToString(B,True)
    else
      BioFreeAll(B);
  finally
    X509Free(C);
  end;
end;

Function TSSL.PeerFingerprint: String;

begin
  Result:=PeerFingerprint('MD5');
end;

Function TSSL.PeerFingerprint(const name: string): String;
var
  C : PX509;
  L : integer;
  MD : PEVP_MD;

begin
  Result:='';
  MD:=EvpGetDigestByName(name);
  if MD=Nil then
    Exit;
  C:=PeerCertificate;
  if (C=Nil) then
    Exit;
  try
    Result:=StringOfChar(#0,EVP_MAX_MD_SIZE);
    L:=0;
    if X509Digest(C,MD,Result,L)<>1 then
      L:=0;
    SetLength(Result,L);
  finally
    X509Free(C);
  end;
end;

Function TSSL.CertInfo: String;
var
  C : PX509;
  B : PBIO;

begin
  Result:='';
  C:=PeerCertificate;
  if (C=Nil)  then
    Exit;
  try
    B:=BioNew(BioSMem);
    try
      X509Print(B,C);
      Result:=BioToString(B);
    finally
      BioFreeAll(B);
    end;
  finally
    X509Free(C);
  end;
end;

function TSSL.CipherName: string;
begin
  Result:=SslCipherGetName(GetCurrentCipher);
end;

function TSSL.CipherBits: integer;

var
  x: integer;

begin
  x:=0;
  Result:=SSLCipherGetBits(GetCurrentCipher,x);
end;

function TSSL.CipherAlgBits: integer;

begin
  Result:=0;
  SSLCipherGetBits(GetCurrentCipher,Result);
end;

Function TSSL.VerifyResult: Integer;

begin
  Result:=SslGetVerifyResult(FSsl);
end;

function TSSL.Set1Host(const hostname: string): Integer;
begin
  Result := SslSet1Host(FSsl, hostname);
end;

function TSSL.GetSelectedALPNProtocol: AnsiString;
var
  data : PByte;
  len  : cuint;
begin
  Result := '';
  data := nil;
  len  := 0;
  SslGet0AlpnSelected(FSSL, @data, @len);          // public wrapper nils/zeros when unavailable
  if (len > 0) and (data <> nil) then
    SetString(Result, PAnsiChar(data), len);       // copy; NEVER free data (OpenSSL-owned)
end;

end.

