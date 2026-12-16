{ Read on a TLS connection with IOTimeout: when the peer sends some bytes and stalls, the read fails
  after the timeout with -1 and EsockEWOULDBLOCK; when the peer closes, it returns 0.
  Base and duplex OpenSSL handler. Exit code is the number of failed checks. }
program trecvtimeout;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads, baseunix,{$endif}
  Classes, SysUtils, sockets, ssockets, sslbase, sslsockets, openssl, opensslsockets, opensslduplexsockets;

const
  ServerPort = 44408;
  Timeout = 1000;
  PartialText = 'partial';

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

  { TReader }

  TReader = class(TThread)
  private
    FDuplex: Boolean;
  protected
    procedure Execute; override;
  public
    // Connects with the base or duplex handler and reads until a read returns 0 or less
    constructor Create(aDuplex: Boolean);
  end;

var
  gFailures: Integer;
  gPeerMode: TPeerMode;
  gReleasePeer: Boolean;
  gDone: Boolean;
  gResult: Integer;
  gLastError: Integer;
  gTotal: Integer;
  gLastProgress: QWord;
  gEnd: QWord;
  gMessage: String;


{ TPeerServer }

constructor TPeerServer.Create(aPort: Word);

begin
  FServer:=TInetServer.Create('127.0.0.1',aPort,TOpenSSLSocketHandler.Create);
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
  aHandler:=TOpenSSLSocketHandler.Create;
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


{ TReader }

constructor TReader.Create(aDuplex: Boolean);

begin
  FDuplex:=aDuplex;
  FreeOnTerminate:=True;
  inherited Create(False);
end;


procedure TReader.Execute;

var
  lHandler: TSocketHandler;
  lSocket: TInetSocket;
  lBuf: array[0..63] of Byte;

begin
  try
    if FDuplex then
      lHandler:=TOpenSSLDuplexSocketHandler.Create
    else
      lHandler:=TOpenSSLSocketHandler.Create;
    lSocket:=TInetSocket.Create('127.0.0.1',ServerPort,lHandler);
    try
      lSocket.Connect;
      lSocket.IOTimeout:=Timeout;
      gLastProgress:=GetTickCount64;
      repeat
        gResult:=lSocket.Read(lBuf[0],SizeOf(lBuf));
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


// Runs a reader against a peer in mode aMode; False when it does not finish within 20 seconds
function RunReader(aMode: TPeerMode; aDuplex: Boolean): Boolean;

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
  TReader.Create(aDuplex);
  lStart:=GetTickCount64;
  while not gDone and (GetTickCount64-lStart<20000) do
    Sleep(20);
  Result:=gDone;
  gReleasePeer:=True;
  if gMessage<>'' then
    Writeln('      reader exception ',gMessage);
  Sleep(100);
end;


// Checks a reader against a peer that stalls and one that closes
procedure CheckHandler(aDuplex: Boolean);

var
  lName: String;
  lIdle: QWord;

begin
  if aDuplex then
    lName:='duplex handler'
  else
    lName:='base handler';
  if not RunReader(pmStall,aDuplex) then
    Check(False,lName+': read from a stalled peer still blocked after 20 s')
  else
    begin
    lIdle:=gEnd-gLastProgress;
    Check(gTotal=Length(PartialText),lName+': the bytes sent before the stall are read (got '+IntToStr(gTotal)+')');
    Check(gResult=-1,lName+': read from a stalled peer returns -1 (got '+IntToStr(gResult)+')');
    Check(gLastError=EsockEWOULDBLOCK,lName+': LastError is EsockEWOULDBLOCK (got '+IntToStr(gLastError)+')');
    Check((lIdle>=Timeout-200) and (lIdle<Timeout+3000),lName+': read fails after the timeout ('+IntToStr(lIdle)+' ms after the last data)');
    end;
  if not RunReader(pmClose,aDuplex) then
    Check(False,lName+': read from a closing peer still blocked after 20 s')
  else
    begin
    Check(gTotal=Length(PartialText),lName+': the bytes sent before the close are read (got '+IntToStr(gTotal)+')');
    Check(gResult=0,lName+': read after the peer closed returns 0 (got '+IntToStr(gResult)+')');
    end;
end;


var
  lServer: TPeerServer;

begin
  {$ifdef unix}
  fpSignal(SIGPIPE,SignalHandler(SIG_IGN));
  {$endif}
  lServer:=TPeerServer.Create(ServerPort);
  try
    Sleep(200);
    CheckHandler(False);
    CheckHandler(True);
  finally
    lServer.Free;
  end;
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
