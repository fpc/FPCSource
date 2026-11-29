{ TSocketHandler.HandleSigPipe on Unix: a server writing to a client that closed its connection survives with
  hspLocal (TLS and plain) and hspGlobal, and is ended by SIGPIPE with hspNone. The signal disposition only
  changes with hspGlobal. Exit code is the number of failed checks. }
program tsigpipe;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads, baseunix,{$endif}
  Classes, SysUtils, ssockets, sslbase, sslsockets, openssl, opensslsockets;

{$ifdef unix}
const
  TLSPort = 44401;
  PlainPort = 44402;

type

  { TWriteServer }

  TWriteServer = class(TThread)
  private
    FServer: TInetServer;
    FTLS: Boolean;
    procedure DoCreateHandler(Sender: TObject; out aHandler: TSocketHandler);
    procedure DoConnect(Sender: TObject; aData: TSocketStream);
  protected
    procedure Execute; override;
  public
    // Creates a TLS or plain server on 127.0.0.1:aPort that writes to each client until a write fails
    constructor Create(aPort: Word; aTLS: Boolean);
    // Stops accepting and frees the server
    destructor Destroy; override;
  end;

var
  gFailures: Integer;
  gWriteFailed: Boolean;
  gServerDone: Boolean;


{ TWriteServer }

constructor TWriteServer.Create(aPort: Word; aTLS: Boolean);

begin
  FTLS:=aTLS;
  if aTLS then
    begin
    FServer:=TInetServer.Create('127.0.0.1',aPort,TOpenSSLSocketHandler.Create);
    FServer.OnCreateClientSocketHandler:=@DoCreateHandler;
    end
  else
    FServer:=TInetServer.Create('127.0.0.1',aPort);
  FServer.ReuseAddress:=True;
  FServer.OnConnect:=@DoConnect;
  inherited Create(False);
end;


destructor TWriteServer.Destroy;

begin
  if not Finished then
    begin
    FServer.StopAccepting(True);
    WaitFor;
    end;
  FServer.Free;
  inherited Destroy;
end;


procedure TWriteServer.DoCreateHandler(Sender: TObject; out aHandler: TSocketHandler);

begin
  aHandler:=TOpenSSLSocketHandler.Create;
end;


procedure TWriteServer.DoConnect(Sender: TObject; aData: TSocketStream);

var
  lBuf: array[0..16383] of Byte;
  I: Integer;

begin
  FillChar(lBuf,SizeOf(lBuf),65);
  try
    for I:=1 to 300 do
      begin
      if aData.Write(lBuf,SizeOf(lBuf))<=0 then
        begin
        gWriteFailed:=True;
        Break;
        end;
      Sleep(10);
      end;
  except
    gWriteFailed:=True;
  end;
  gServerDone:=True;
  aData.Free;
end;


procedure TWriteServer.Execute;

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


// Current SIGPIPE disposition
function SigPipeHandler: SignalHandler;

begin
  Result:=fpSignal(SIGPIPE,SignalHandler(SIG_DFL));
  fpSignal(SIGPIPE,Result);
end;


// Connects to a server on aPort, closes at once and waits until the server's writes end; True when a write failed
function RunClosingClient(aPort: Word; aTLS: Boolean): Boolean;

var
  lServer: TWriteServer;
  lSocket: TInetSocket;
  lStart: QWord;

begin
  gWriteFailed:=False;
  gServerDone:=False;
  lServer:=TWriteServer.Create(aPort,aTLS);
  try
    Sleep(200);
    if aTLS then
      begin
      lSocket:=TInetSocket.Create('127.0.0.1',aPort,TOpenSSLSocketHandler.Create);
      lSocket.Connect;
      end
    else
      lSocket:=TInetSocket.Create('127.0.0.1',aPort);
    lSocket.Free;
    lStart:=GetTickCount64;
    while not gServerDone and (GetTickCount64-lStart<10000) do
      Sleep(20);
  finally
    lServer.Free;
  end;
  Result:=gWriteFailed;
end;


// Runs a TLS server with hspNone in a child process and checks that SIGPIPE ends it
procedure CheckNoneInChild;

var
  lPid: TPid;
  lStatus: cint;

begin
  lPid:=fpFork;
  if lPid=0 then
    begin
    TSocketHandler.HandleSigPipe:=hspNone;
    RunClosingClient(TLSPort,True);
    fpExit(0);
    end;
  lStatus:=0;
  fpWaitPid(lPid,lStatus,0);
  Check(wifsignaled(lStatus) and (wtermsig(lStatus)=SIGPIPE),
    'hspNone: TLS server ended by SIGPIPE (wait status '+IntToStr(lStatus)+')');
end;


begin
  CheckNoneInChild;
  Check(TSocketHandler.HandleSigPipe=hspLocal,'default is hspLocal');
  Check(RunClosingClient(TLSPort,True),'hspLocal: TLS write to a closed client fails without ending the process');
  Check(RunClosingClient(PlainPort,False),'hspLocal: plain write to a closed client fails without ending the process');
  Check(SigPipeHandler=SignalHandler(SIG_DFL),'hspLocal: SIGPIPE disposition unchanged');
  TSocketHandler.HandleSigPipe:=hspGlobal;
  Check(SigPipeHandler=SignalHandler(SIG_IGN),'hspGlobal: SIGPIPE ignored for the process');
  Check(RunClosingClient(TLSPort,True),'hspGlobal: TLS write to a closed client fails without ending the process');
  TSocketHandler.HandleSigPipe:=hspLocal;
  Check(SigPipeHandler=SignalHandler(SIG_DFL),'back to hspLocal: SIGPIPE default action restored');
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
{$else}
begin
  Writeln('SIGPIPE exists only on Unix');
end.
{$endif}
