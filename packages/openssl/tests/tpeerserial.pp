{ Asn1IntegerSet stores negative values as negative, Asn1IntegerGet returns -1 instead of a truncated value for
  integers that do not fit in an Integer, and i2aAsn1Integer, TSSL.PeerSerialNo and TSSL.PeerSerialNoHex give
  the serial of a peer certificate. Exit code is the number of failed checks. }
program tpeerserial;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads, baseunix,{$endif}
  Classes, SysUtils, dynlibs, ssockets, sslbase, openssl, fpopenssl;

const
  ServerPort = 44405;

type

  { TSerialServer }

  TSerialServer = class(TThread)
  private
    FServer: TInetServer;
    FContext: TSSLContext;
    procedure DoConnect(Sender: TObject; aData: TSocketStream);
  protected
    procedure Execute; override;
  public
    // Creates a TLS server on 127.0.0.1:aPort with a generated certificate with serial aSerial (0 for random)
    constructor Create(aPort: Word; aSerial: Integer);
    // Stops accepting and frees the server and its context
    destructor Destroy; override;
  end;

var
  gFailures: Integer;
  ASN1_INTEGER_free: procedure(a: PASN1_INTEGER); cdecl;
  ASN1_INTEGER_new: function: PASN1_INTEGER; cdecl;


{ TSerialServer }

constructor TSerialServer.Create(aPort: Word; aSerial: Integer);

var
  lGen: TOpenSSLX509Certificate;
  lCertAndKey: TCertAndKey;
  lData: TSSLData;

begin
  lGen:=TOpenSSLX509Certificate.Create;
  try
    lGen.Serial:=aSerial;
    lCertAndKey:=lGen.CreateCertificateAndKey;
  finally
    lGen.Free;
  end;
  FContext:=TSSLContext.Create(stAny);
  lData:=TSSLData.Create;
  try
    lData.Value:=lCertAndKey.Certificate;
    FContext.UseCertificate(lData);
    lData.Value:=lCertAndKey.PrivateKey;
    FContext.UsePrivateKey(lData);
  finally
    lData.Free;
  end;
  FServer:=TInetServer.Create('127.0.0.1',aPort);
  FServer.ReuseAddress:=True;
  FServer.OnConnect:=@DoConnect;
  inherited Create(False);
end;


destructor TSerialServer.Destroy;

begin
  if not Finished then
    begin
    FServer.StopAccepting(True);
    WaitFor;
    end;
  FServer.Free;
  FContext.Free;
  inherited Destroy;
end;


procedure TSerialServer.DoConnect(Sender: TObject; aData: TSocketStream);

var
  lSSL: TSSL;

begin
  lSSL:=TSSL.Create(FContext);
  try
    lSSL.SetFd(aData.Handle);
    if lSSL.Accept=1 then
      lSSL.Shutdown;
  finally
    lSSL.Free;
    aData.Free;
  end;
end;


procedure TSerialServer.Execute;

begin
  try
    FServer.StartAccepting;
  except
    on E: Exception do
      Writeln('server exception ',E.ClassName,': ',E.Message);
  end;
end;


// Records the outcome of one check
procedure Check(aOK: Boolean; const aMessage: String);

begin
  if aOK then
    Writeln('ok    ',aMessage)
  else
    begin
    Writeln('FAIL  ',aMessage);
    Inc(gFailures);
    end;
end;


// Checks Asn1IntegerGet and i2aAsn1Integer for the big-endian bytes aBytes
procedure CheckInteger(const aBytes: array of Byte; aExpectedGet: Integer; const aExpectedHex: String);

var
  lBN: PBIGNUM;
  lInt: PASN1_INTEGER;
  lBio: PBIO;
  lHex: String;

begin
  lBN:=BN_bin2bn(@aBytes[0],Length(aBytes),nil);
  lInt:=BN_to_ASN1_INTEGER(lBN,nil);
  BN_free(lBN);
  Check(Asn1IntegerGet(lInt)=aExpectedGet,'Asn1IntegerGet of '+aExpectedHex+' is '+IntToStr(aExpectedGet)
        +' (got '+IntToStr(Asn1IntegerGet(lInt))+')');
  lBio:=BioNew(BioSMem);
  lHex:='';
  if i2aAsn1Integer(lBio,lInt)>0 then
    lHex:=BioToString(lBio,True)
  else
    BioFreeAll(lBio);
  Check(lHex=aExpectedHex,'i2aAsn1Integer gives '+aExpectedHex+' (got '+lHex+')');
  ASN1_INTEGER_free(lInt);
end;


// Checks that Asn1IntegerSet stores aValue: read back with Asn1IntegerGet and as hexadecimal digits aExpectedHex
procedure CheckSet(aValue: Integer; const aExpectedHex: String);

var
  lInt: PASN1_INTEGER;
  lBio: PBIO;
  lHex: String;

begin
  lInt:=ASN1_INTEGER_new();
  Check(Asn1IntegerSet(lInt,aValue)=1,'Asn1IntegerSet '+IntToStr(aValue));
  Check(Asn1IntegerGet(lInt)=aValue,'Asn1IntegerGet after setting '+IntToStr(aValue)+' (got '
        +IntToStr(Asn1IntegerGet(lInt))+')');
  lBio:=BioNew(BioSMem);
  lHex:='';
  if i2aAsn1Integer(lBio,lInt)>0 then
    lHex:=BioToString(lBio,True)
  else
    BioFreeAll(lBio);
  Check(lHex=aExpectedHex,IntToStr(aValue)+' is stored as '+aExpectedHex+' (got '+lHex+')');
  ASN1_INTEGER_free(lInt);
end;


// Connects to a server whose certificate has serial aSerial (0 for random) and returns the peer serial in both forms
procedure PeerSerial(aSerial: Integer; out aNumber: Integer; out aHex: String);

var
  lServer: TSerialServer;
  lClientCtx: TSSLContext;
  lSocket: TInetSocket;
  lSSL: TSSL;

begin
  aNumber:=0;
  aHex:='';
  lClientCtx:=TSSLContext.Create(stAny);
  lServer:=TSerialServer.Create(ServerPort,aSerial);
  try
    Sleep(200);
    lSocket:=TInetSocket.Create('127.0.0.1',ServerPort);
    try
      lSSL:=TSSL.Create(lClientCtx);
      try
        lSSL.SetFd(lSocket.Handle);
        if lSSL.Connect=1 then
          begin
          aNumber:=lSSL.PeerSerialNo;
          aHex:=lSSL.PeerSerialNoHex;
          lSSL.Shutdown;
          end;
      finally
        lSSL.Free;
      end;
    finally
      lSocket.Free;
    end;
  finally
    lServer.Free;
    lClientCtx.Free;
  end;
end;


var
  lNumber: Integer;
  lHex: String;

begin
  {$ifdef unix}
  fpSignal(SIGPIPE,SignalHandler(SIG_IGN));
  {$endif}
  if not InitSSLInterface then
    begin
    Writeln('OpenSSL not available');
    Halt(1);
    end;
  Pointer(ASN1_INTEGER_free):=GetProcedureAddress(SSLUtilHandle,'ASN1_INTEGER_free');
  Pointer(ASN1_INTEGER_new):=GetProcedureAddress(SSLUtilHandle,'ASN1_INTEGER_new');
  CheckSet(-5,'-05');
  CheckSet(0,'00');
  CheckSet(High(Integer),'7FFFFFFF');
  CheckInteger([$30,$39],12345,'3039');
  CheckInteger([$12,$34,$56,$78,$9A],-1,'123456789A');
  CheckInteger([$5C,$3A,$9F,$0E,$1D,$2B,$4C,$6A,$8E,$7F,$10,$29,$38,$47,$56,$AB],-1,
               '5C3A9F0E1D2B4C6A8E7F1029384756AB');

  PeerSerial(12345,lNumber,lHex);
  Check(lNumber=12345,'PeerSerialNo of serial 12345 (got '+IntToStr(lNumber)+')');
  Check(lHex='3039','PeerSerialNoHex of serial 12345 (got '+lHex+')');
  PeerSerial(0,lNumber,lHex);
  Check(lNumber=-1,'PeerSerialNo of a random 128-bit serial is -1 (got '+IntToStr(lNumber)+')');
  Check(Length(lHex)=32,'PeerSerialNoHex of a random 128-bit serial has 32 digits (got '+lHex+')');
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
