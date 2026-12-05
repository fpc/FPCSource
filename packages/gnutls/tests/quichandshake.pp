program quichandshake;

{ Runs TLS 1.3 handshakes between a GnuTLS client and server session in memory through the QUIC
  handshake functions, and checks the secrets, transport parameters and ALPN both sides agree on. }

{$mode objfpc}{$H+}

uses
  SysUtils, DateUtils, gnutls;

const
  TransportParamsExt = $39;
  AlpnProtocol = 'h3';
  MaxRounds = 20;

type
  TLevelBytes = array[GNUTLS_ENCRYPTION_LEVEL_INITIAL..GNUTLS_ENCRYPTION_LEVEL_APPLICATION] of TBytes;

  TPeer = record
    Name : String;
    Session : Tgnutls_session_t;
    LocalParams : TBytes;
    PeerParams : TBytes;
    Pending : TLevelBytes;
    ReadSecrets : TLevelBytes;
    WriteSecrets : TLevelBytes;
    Sent : array[GNUTLS_ENCRYPTION_LEVEL_INITIAL..GNUTLS_ENCRYPTION_LEVEL_APPLICATION] of SizeInt;
    Alerts : Integer;
    TransportCalls : Integer;
    Complete : Boolean;
  end;
  PPeer = ^TPeer;

var
  gFailed : Boolean;
  gServerCredentials : Tgnutls_certificate_credentials_t;
  gClientCredentials : Tgnutls_certificate_credentials_t;

// Writes aMessage and marks the run as failed when aCondition is False
procedure Check(aCondition : Boolean; const aMessage : String);

begin
  if not aCondition then
    begin
    Writeln('FAIL: ',aMessage);
    gFailed:=True;
    end;
end;


// Raises an exception naming aCall when aResult is a GnuTLS error code
procedure Need(aResult : Longint; const aCall : String);

begin
  if aResult<0 then
    raise Exception.CreateFmt('%s failed: %s',[aCall,String(AnsiString(gnutls_strerror(aResult)))]);
end;


// Returns aSize bytes at aData as a byte array
function ToBytes(aData : Pointer; aSize : SizeInt) : TBytes;

begin
  Result:=nil;
  SetLength(Result,aSize);
  if aSize>0 then
    Move(aData^,Result[0],aSize);
end;


// Returns True when aLeft and aRight hold the same bytes
function SameBytes(const aLeft, aRight : TBytes) : Boolean;

begin
  Result:=(Length(aLeft)=Length(aRight))
          and ((Length(aLeft)=0) or (CompareByte(aLeft[0],aRight[0],Length(aLeft))=0));
end;


// Returns the peer attached to aSession
function PeerOf(aSession : Tgnutls_session_t) : PPeer;

begin
  Result:=PPeer(gnutls_session_get_ptr(aSession));
end;


// Queues a handshake message produced by GnuTLS for the other peer
function HandshakeRead(session : Tgnutls_session_t; level : Tgnutls_record_encryption_level_t;
  htype : Tgnutls_handshake_description_t; data : Pointer; data_size : Tsize_t) : Longint; cdecl;

var
  lPeer : PPeer;

begin
  lPeer:=PeerOf(session);
  lPeer^.Pending[level]:=Concat(lPeer^.Pending[level],ToBytes(data,data_size));
  Inc(lPeer^.Sent[level],data_size);
  Result:=0;
end;


// Stores the traffic secrets GnuTLS installs for an encryption level
function HandshakeSecret(session : Tgnutls_session_t; level : Tgnutls_record_encryption_level_t;
  secret_read : Pointer; secret_write : Pointer; secret_size : Tsize_t) : Longint; cdecl;

var
  lPeer : PPeer;

begin
  lPeer:=PeerOf(session);
  if secret_read<>nil then
    lPeer^.ReadSecrets[level]:=ToBytes(secret_read,secret_size);
  if secret_write<>nil then
    lPeer^.WriteSecrets[level]:=ToBytes(secret_write,secret_size);
  Result:=0;
end;


// Counts and reports an alert GnuTLS wants to send
function AlertRead(session : Tgnutls_session_t; level : Tgnutls_record_encryption_level_t;
  alert_level : Tgnutls_alert_level_t; alert_desc : Tgnutls_alert_description_t) : Longint; cdecl;

var
  lPeer : PPeer;

begin
  lPeer:=PeerOf(session);
  Inc(lPeer^.Alerts);
  Writeln(lPeer^.Name,' alert: ',gnutls_alert_get_name(alert_desc));
  Result:=0;
end;


// Writes the local transport parameters into the extension data
function TransportParamsSend(session : Tgnutls_session_t; extdata : Tgnutls_buffer_t) : Longint; cdecl;

var
  lPeer : PPeer;

begin
  lPeer:=PeerOf(session);
  Result:=gnutls_buffer_append_data(extdata,Pointer(lPeer^.LocalParams),Length(lPeer^.LocalParams));
end;


// Stores the transport parameters received from the other peer
function TransportParamsRecv(session : Tgnutls_session_t; data : PByte; len : Tsize_t) : Longint; cdecl;

begin
  PeerOf(session)^.PeerParams:=ToBytes(data,len);
  Result:=0;
end;


// Counts a write to the record layer, which a QUIC session does not use
function TransportPush(ptr : Tgnutls_transport_ptr_t; data : Pointer; size : Tsize_t) : Tssize_t; cdecl;

begin
  Inc(PPeer(ptr)^.TransportCalls);
  Result:=-1;
end;


// Counts a read from the record layer, which a QUIC session does not use
function TransportPull(ptr : Tgnutls_transport_ptr_t; data : Pointer; size : Tsize_t) : Tssize_t; cdecl;

begin
  Inc(PPeer(ptr)^.TransportCalls);
  Result:=-1;
end;


// Creates certificate credentials with a self-signed ECDSA P-256 certificate for localhost
function CreateServerCredentials : Tgnutls_certificate_credentials_t;

var
  lKey : Tgnutls_x509_privkey_t;
  lCrt : Tgnutls_x509_crt_t;
  lSerial : Byte;
  lNow : Int64;

begin
  Result:=nil;
  Need(gnutls_x509_privkey_init(@lKey),'gnutls_x509_privkey_init');
  Need(gnutls_x509_crt_init(@lCrt),'gnutls_x509_crt_init');
  try
    Need(gnutls_x509_privkey_generate(lKey,GNUTLS_PK_EC,256,0),'gnutls_x509_privkey_generate');
    Need(gnutls_x509_crt_set_version(lCrt,3),'gnutls_x509_crt_set_version');
    lSerial:=1;
    Need(gnutls_x509_crt_set_serial(lCrt,@lSerial,1),'gnutls_x509_crt_set_serial');
    Need(gnutls_x509_crt_set_dn(lCrt,'CN=localhost',nil),'gnutls_x509_crt_set_dn');
    Need(gnutls_x509_crt_set_key(lCrt,lKey),'gnutls_x509_crt_set_key');
    lNow:=DateTimeToUnix(Now,False);
    Need(gnutls_x509_crt_set_activation_time(lCrt,lNow-3600),'gnutls_x509_crt_set_activation_time');
    Need(gnutls_x509_crt_set_expiration_time(lCrt,lNow+86400),'gnutls_x509_crt_set_expiration_time');
    Need(gnutls_x509_crt_sign2(lCrt,lCrt,lKey,GNUTLS_DIG_SHA256,0),'gnutls_x509_crt_sign2');
    Need(gnutls_certificate_allocate_credentials(@Result),'gnutls_certificate_allocate_credentials');
    Need(gnutls_certificate_set_x509_key(Result,@lCrt,1,lKey),'gnutls_certificate_set_x509_key');
  finally
    gnutls_x509_crt_deinit(lCrt);
    gnutls_x509_privkey_deinit(lKey);
  end;
end;


// Creates the session of aPeer with the QUIC callbacks, restricted to TLS 1.3 and the cipher aCipher
procedure InitPeer(var aPeer : TPeer; const aName : String; aFlags : DWord;
  aCredentials : Tgnutls_certificate_credentials_t; const aCipher : String);

var
  lPriority, lProtocol : AnsiString;
  lAlpn : Tgnutls_datum_t;

begin
  aPeer:=Default(TPeer);
  aPeer.Name:=aName;
  aPeer.LocalParams:=BytesOf(aName+' transport parameters');
  Need(gnutls_init(@aPeer.Session,aFlags),'gnutls_init');
  gnutls_session_set_ptr(aPeer.Session,@aPeer);
  gnutls_transport_set_ptr(aPeer.Session,@aPeer);
  gnutls_transport_set_push_function(aPeer.Session,@TransportPush);
  gnutls_transport_set_pull_function(aPeer.Session,@TransportPull);
  lPriority:='NORMAL:-VERS-ALL:+VERS-TLS1.3:-CIPHER-ALL:+'+AnsiString(aCipher)+':%DISABLE_TLS13_COMPAT_MODE';
  Need(gnutls_priority_set_direct(aPeer.Session,PAnsiChar(lPriority),nil),'gnutls_priority_set_direct');
  Need(gnutls_credentials_set(aPeer.Session,GNUTLS_CRD_CERTIFICATE,aCredentials),'gnutls_credentials_set');
  lProtocol:=AlpnProtocol;
  lAlpn.data:=PByte(lProtocol);
  lAlpn.size:=Length(lProtocol);
  Need(gnutls_alpn_set_protocols(aPeer.Session,@lAlpn,1,0),'gnutls_alpn_set_protocols');
  gnutls_handshake_set_read_function(aPeer.Session,@HandshakeRead);
  gnutls_handshake_set_secret_function(aPeer.Session,@HandshakeSecret);
  gnutls_alert_set_read_function(aPeer.Session,@AlertRead);
  Need(gnutls_session_ext_register(aPeer.Session,'QUIC Transport Parameters',TransportParamsExt,GNUTLS_EXT_TLS,
                                   @TransportParamsRecv,@TransportParamsSend,nil,nil,nil,
                                   GNUTLS_EXT_FLAG_TLS or GNUTLS_EXT_FLAG_CLIENT_HELLO or GNUTLS_EXT_FLAG_EE),
       'gnutls_session_ext_register');
end;


// Continues the handshake of aPeer; returns False on a fatal error
function Step(var aPeer : TPeer) : Boolean;

var
  lResult : Longint;

begin
  Result:=True;
  if aPeer.Complete then
    Exit;
  lResult:=gnutls_handshake(aPeer.Session);
  if lResult=0 then
    aPeer.Complete:=True
  else if gnutls_error_is_fatal(lResult)<>0 then
    begin
    Writeln(aPeer.Name,' handshake: ',gnutls_strerror(lResult));
    Result:=False;
    end;
end;


// Passes the queued handshake messages of aFrom to aTo, setting aMoved when there were any; returns False on an error
function Deliver(var aFrom, aTo : TPeer; var aMoved : Boolean) : Boolean;

var
  lLevel : Integer;
  lData : TBytes;
  lResult : Longint;

begin
  Result:=True;
  for lLevel:=Low(aFrom.Pending) to High(aFrom.Pending) do
    if Length(aFrom.Pending[lLevel])>0 then
      begin
      lData:=aFrom.Pending[lLevel];
      aFrom.Pending[lLevel]:=nil;
      aMoved:=True;
      lResult:=gnutls_handshake_write(aTo.Session,lLevel,@lData[0],Length(lData));
      if lResult<0 then
        begin
        Writeln(aTo.Name,' handshake_write: ',gnutls_strerror(lResult));
        Exit(False);
        end;
      end;
end;


// Returns the ALPN protocol selected on aSession
function SelectedAlpn(aSession : Tgnutls_session_t) : String;

var
  lDatum : Tgnutls_datum_t;

begin
  Result:='';
  if gnutls_alpn_get_selected_protocol(aSession,@lDatum)=0 then
    SetString(Result,PAnsiChar(lDatum.data),lDatum.size);
end;


// Runs a handshake limited to aCipher and checks the result against aExpectedCipher and aSecretSize
procedure RunHandshake(const aCipher : String; aExpectedCipher : Tgnutls_cipher_algorithm_t; aSecretSize : Integer);

var
  lClient, lServer : TPeer;
  lRound, lLevel : Integer;
  lOK, lMoved : Boolean;

begin
  InitPeer(lServer,'server',GNUTLS_SERVER,gServerCredentials,aCipher);
  try
    InitPeer(lClient,'client',GNUTLS_CLIENT,gClientCredentials,aCipher);
    try
      lOK:=Step(lClient);
      lRound:=0;
      while lOK and (lRound<MaxRounds) do
        begin
        Inc(lRound);
        lMoved:=False;
        lOK:=Deliver(lClient,lServer,lMoved) and Step(lServer)
             and Deliver(lServer,lClient,lMoved) and Step(lClient);
        if not lMoved and lClient.Complete and lServer.Complete then
          Break;
        end;
      Writeln(aCipher,': ',lRound,' rounds, cipher ',gnutls_cipher_get_name(gnutls_cipher_get(lClient.Session)));
      Check(lOK,aCipher+': no fatal error');
      Check(lClient.Complete,aCipher+': client handshake complete');
      Check(lServer.Complete,aCipher+': server handshake complete');
      Check(lClient.Alerts+lServer.Alerts=0,aCipher+': no alerts');
      Check(lClient.TransportCalls+lServer.TransportCalls=0,aCipher+': record layer transport not used');
      Check(gnutls_cipher_get(lClient.Session)=aExpectedCipher,aCipher+': client cipher');
      Check(gnutls_cipher_get(lServer.Session)=aExpectedCipher,aCipher+': server cipher');
      Check((lClient.Sent[GNUTLS_ENCRYPTION_LEVEL_INITIAL]>0) and (lServer.Sent[GNUTLS_ENCRYPTION_LEVEL_INITIAL]>0),
            aCipher+': both peers send Initial handshake data');
      Check((lClient.Sent[GNUTLS_ENCRYPTION_LEVEL_HANDSHAKE]>0) and (lServer.Sent[GNUTLS_ENCRYPTION_LEVEL_HANDSHAKE]>0),
            aCipher+': both peers send Handshake handshake data');
      Check(lClient.Sent[GNUTLS_ENCRYPTION_LEVEL_EARLY]+lServer.Sent[GNUTLS_ENCRYPTION_LEVEL_EARLY]=0,
            aCipher+': no early data level handshake data');
      for lLevel:=GNUTLS_ENCRYPTION_LEVEL_HANDSHAKE to GNUTLS_ENCRYPTION_LEVEL_APPLICATION do
        begin
        Check(Length(lClient.WriteSecrets[lLevel])=aSecretSize,Format('%s: client write secret size at level %d',[aCipher,lLevel]));
        Check(Length(lServer.WriteSecrets[lLevel])=aSecretSize,Format('%s: server write secret size at level %d',[aCipher,lLevel]));
        Check(SameBytes(lClient.WriteSecrets[lLevel],lServer.ReadSecrets[lLevel]),
              Format('%s: client write secret equals server read secret at level %d',[aCipher,lLevel]));
        Check(SameBytes(lServer.WriteSecrets[lLevel],lClient.ReadSecrets[lLevel]),
              Format('%s: server write secret equals client read secret at level %d',[aCipher,lLevel]));
        Check(not SameBytes(lClient.WriteSecrets[lLevel],lServer.WriteSecrets[lLevel]),
              Format('%s: client and server write secrets differ at level %d',[aCipher,lLevel]));
        end;
      Check(SameBytes(lServer.PeerParams,lClient.LocalParams),aCipher+': server receives the client transport parameters');
      Check(SameBytes(lClient.PeerParams,lServer.LocalParams),aCipher+': client receives the server transport parameters');
      Check(SelectedAlpn(lClient.Session)=AlpnProtocol,aCipher+': client selects ALPN '+AlpnProtocol);
      Check(SelectedAlpn(lServer.Session)=AlpnProtocol,aCipher+': server selects ALPN '+AlpnProtocol);
    finally
      gnutls_deinit(lClient.Session);
    end;
  finally
    gnutls_deinit(lServer.Session);
  end;
end;


begin
  gFailed:=False;
  if not TryLoadGnuTLS(ParamStr(1)) then
    begin
    Writeln('GnuTLS library could not be loaded');
    Halt(1);
    end;
  Writeln('GnuTLS version: ',GnuTLSVersion);
  if not GnuTLSHasQUIC then
    begin
    Writeln('SKIP: the GnuTLS library has no QUIC functions');
    Halt(0);
    end;
  try
    gServerCredentials:=CreateServerCredentials;
    Need(gnutls_certificate_allocate_credentials(@gClientCredentials),'gnutls_certificate_allocate_credentials');
    try
      RunHandshake('AES-128-GCM',GNUTLS_CIPHER_AES_128_GCM,32);
      RunHandshake('AES-256-GCM',GNUTLS_CIPHER_AES_256_GCM,48);
      RunHandshake('CHACHA20-POLY1305',GNUTLS_CIPHER_CHACHA20_POLY1305,32);
    finally
      gnutls_certificate_free_credentials(gClientCredentials);
      gnutls_certificate_free_credentials(gServerCredentials);
    end;
  except
    on E : Exception do
      begin
      Writeln('FAIL: ',E.Message);
      gFailed:=True;
      end;
  end;
  FreeGnuTLS;
  if gFailed then
    Halt(1);
  Writeln('PASS');
end.
