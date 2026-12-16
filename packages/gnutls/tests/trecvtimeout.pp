{ Read and write on a GnuTLS connection with IOTimeout: when the peer sends some bytes and stalls, the read
  fails after the timeout with -1 and EsockEWOULDBLOCK; when the peer closes, it returns 0; a write to a peer
  that stops reading fails after the timeout. Exit code is the number of failed checks. }
program trecvtimeout;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads, baseunix,{$endif}
  Classes, SysUtils, sockets, ssockets, sslbase, sslsockets, gnutlssockets;

const
  ServerPort = 44409;
  Timeout = 1000;
  PartialText = 'partial';
  BlockSize = 16384;

type
  TPeerMode = (pmStall, pmClose);

  { TPeerServer }

  TPeerServer = class(TThread)
  private
    FServer: TInetServer;
    procedure DoCreateHandler(Sender: TObject; out aHandler: TSocketHandler);
    procedure DoConnect(Sender: TObject; aData: TSocketStream);
  protected
    procedure Execute; override;
  public
    // Creates a TLS server on 127.0.0.1:aPort that sends PartialText, then stalls or closes as set by gPeerMode
    constructor Create(aPort: Word);
    // Stops accepting and frees the server
    destructor Destroy; override;
  end;

  { TClient }

  TClient = class(TThread)
  private
    FWrite: Boolean;
  protected
    procedure Execute; override;
  public
    // Connects and reads until a read returns 0 or less, or writes until a write fails
    constructor Create(aWrite: Boolean);
  end;

var
  gFailures: Integer;
  gCertAndKey: TCertAndKey;
  gPeerMode: TPeerMode;
  gReleasePeer: Boolean;
  gDone: Boolean;
  gResult: Integer;
  gLastError: Integer;
  gTotal: Int64;
  gLastProgress: QWord;
  gEnd: QWord;
  gMessage: String;


// Creates a server handler with the generated certificate
function NewServerHandler: TSSLSocketHandler;

begin
  Result:=TGNUTLSSocketHandler.Create;
  Result.CertificateData.HostName:='localhost';
  Result.CertificateData.Certificate.Value:=gCertAndKey.Certificate;
  Result.CertificateData.PrivateKey.Value:=gCertAndKey.PrivateKey;
end;


{ TPeerServer }

constructor TPeerServer.Create(aPort: Word);

begin
  FServer:=TInetServer.Create('127.0.0.1',aPort,NewServerHandler);
  FServer.ReuseAddress:=True;
  FServer.OnCreateClientSocketHandler:=@DoCreateHandler;
  FServer.OnConnect:=@DoConnect;
  inherited Create(False);
end;


destructor TPeerServer.Destroy;

begin
  gReleasePeer:=True;
  if not Finished then
    begin
    FServer.StopAccepting(True);
    WaitFor;
    end;
  FServer.Free;
  inherited Destroy;
end;


procedure TPeerServer.DoCreateHandler(Sender: TObject; out aHandler: TSocketHandler);

begin
  aHandler:=NewServerHandler;
end;


procedure TPeerServer.DoConnect(Sender: TObject; aData: TSocketStream);

var
  lText: AnsiString;

begin
  try
    lText:=PartialText;
    aData.Write(lText[1],Length(lText));
    if gPeerMode=pmStall then
      while not gReleasePeer do
        Sleep(20);
  finally
    aData.Free;
  end;
end;


procedure TPeerServer.Execute;

begin
  try
    FServer.StartAccepting;
  except
    on E: Exception do
      Writeln('server exception ',E.ClassName,': ',E.Message);
  end;
end;


{ TClient }

constructor TClient.Create(aWrite: Boolean);

begin
  FWrite:=aWrite;
  FreeOnTerminate:=True;
  inherited Create(False);
end;


procedure TClient.Execute;

var
  lHandler: TSocketHandler;
  lSocket: TInetSocket;
  lBuf: array of Byte;

begin
  try
    lHandler:=TGNUTLSSocketHandler.Create;
    lSocket:=TInetSocket.Create('127.0.0.1',ServerPort,lHandler);
    try
      lSocket.Connect;
      lSocket.IOTimeout:=Timeout;
      SetLength(lBuf,BlockSize);
      FillChar(lBuf[0],Length(lBuf),65);
      gLastProgress:=GetTickCount64;
      repeat
        if FWrite then
          gResult:=lSocket.Write(lBuf[0],Length(lBuf))
        else
          gResult:=lSocket.Read(lBuf[0],64);
        if gResult>0 then
          begin
          Inc(gTotal,gResult);
          gLastProgress:=GetTickCount64;
          end;
      until gResult<=0;
      gEnd:=GetTickCount64;
      gLastError:=lHandler.LastError;
    finally
      lSocket.Free;
    end;
  except
    on E: Exception do
      gMessage:=E.ClassName+': '+E.Message;
  end;
  gDone:=True;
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


// Runs a client against a peer in mode aMode; False when it does not finish within 20 seconds
function RunClient(aMode: TPeerMode; aWrite: Boolean): Boolean;

var
  lStart: QWord;

begin
  gPeerMode:=aMode;
  gReleasePeer:=False;
  gDone:=False;
  gResult:=0;
  gLastError:=0;
  gTotal:=0;
  gMessage:='';
  TClient.Create(aWrite);
  lStart:=GetTickCount64;
  while not gDone and (GetTickCount64-lStart<20000) do
    Sleep(20);
  Result:=gDone;
  gReleasePeer:=True;
  if gMessage<>'' then
    Writeln('      client exception ',gMessage);
  Sleep(100);
end;


// Checks that the time between the last progress and the failure is about the timeout
procedure CheckIdle(const aWhat: String);

var
  lIdle: QWord;

begin
  lIdle:=gEnd-gLastProgress;
  Check((lIdle>=Timeout-200) and (lIdle<Timeout+3000),aWhat+' fails after the timeout ('+IntToStr(lIdle)+' ms after the last progress)');
end;


var
  lServer: TPeerServer;
  lGenerator: TGNUTLSSocketHandler;

begin
  {$ifdef unix}
  fpSignal(SIGPIPE,SignalHandler(SIG_IGN));
  {$endif}
  lGenerator:=TGNUTLSSocketHandler.Create;
  try
    lGenerator.CertGenerator.HostName:='localhost';
    gCertAndKey:=lGenerator.CertGenerator.CreateCertificateAndKey;
  finally
    lGenerator.Free;
  end;
  lServer:=TPeerServer.Create(ServerPort);
  try
    Sleep(200);
    if not RunClient(pmStall,False) then
      Check(False,'read from a stalled peer still blocked after 20 s')
    else
      begin
      Check(gTotal=Length(PartialText),'the bytes sent before the stall are read (got '+IntToStr(gTotal)+')');
      Check(gResult=-1,'read from a stalled peer returns -1 (got '+IntToStr(gResult)+')');
      Check(gLastError=EsockEWOULDBLOCK,'read: LastError is EsockEWOULDBLOCK (got '+IntToStr(gLastError)+')');
      CheckIdle('read');
      end;
    if not RunClient(pmClose,False) then
      Check(False,'read from a closing peer still blocked after 20 s')
    else
      begin
      Check(gTotal=Length(PartialText),'the bytes sent before the close are read (got '+IntToStr(gTotal)+')');
      Check(gResult=0,'read after the peer closed returns 0 (got '+IntToStr(gResult)+')');
      end;
    if not RunClient(pmStall,True) then
      Check(False,'write to a stalled peer still blocked after 20 s ('+IntToStr(gTotal)+' bytes)')
    else
      begin
      Check(gResult=-1,'write to a stalled peer returns -1 (got '+IntToStr(gResult)+')');
      Check(gLastError=EsockEWOULDBLOCK,'write: LastError is EsockEWOULDBLOCK (got '+IntToStr(gLastError)+')');
      CheckIdle('write');
      end;
  finally
    lServer.Free;
  end;
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
