program tsockethighfd;

{ Socket waits work for descriptor numbers above 1024 (issue #42144): CanRead, Select, the class
  function TSocketStream.Select, a connect with ConnectTimeout and accepting with AcceptIdleTimeout.
  Exit code is the number of failed checks. }

{$mode objfpc}{$H+}

uses
{$IFDEF TEST_DOTTEDUNITS}
  {$ifdef unix}UnixApi.Types, UnixApi.Base, System.CThreads,{$endif}
  System.Classes, System.SysUtils, System.Net.Sockets, System.Net.Ssockets;
{$ELSE}
  {$ifdef unix}unixtype, baseunix, cthreads,{$endif}
  Classes, SysUtils, sockets, ssockets;
{$ENDIF}

{$ifdef unix}
const
  cPort = 44410;
  cMinHandle = 1100;

type

  { TServerThread }

  TServerThread = class(TThread)
  private
    FServer: TInetServer;
    procedure DoConnect(Sender: TObject; aData: TSocketStream);
  protected
    procedure Execute; override;
  public
    // Creates a server on 127.0.0.1:cPort that accepts through the idle loop
    constructor Create;
    // Stops accepting and frees the server
    destructor Destroy; override;
  end;

var
  gFailures: Integer;
  gAccepted: TSocketStream;
  gFiller: array of cint;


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


{ TServerThread }

constructor TServerThread.Create;

begin
  FServer:=TInetServer.Create('127.0.0.1',cPort);
  FServer.ReuseAddress:=True;
  FServer.AcceptIdleTimeOut:=100;
  FServer.OnConnect:=@DoConnect;
  inherited Create(False);
end;


destructor TServerThread.Destroy;

begin
  if not Finished then
    begin
    FServer.StopAccepting(True);
    WaitFor;
    end;
  FServer.Free;
  inherited Destroy;
end;


procedure TServerThread.DoConnect(Sender: TObject; aData: TSocketStream);

begin
  gAccepted:=aData;
end;


procedure TServerThread.Execute;

begin
  try
    FServer.StartAccepting;
  except
    on E: Exception do
      Writeln('server exception ',E.ClassName,': ',E.Message);
  end;
end;


// Raises the open file limit and opens /dev/null until the next descriptor is above cMinHandle
function FillDescriptors: Boolean;

var
  lLimit: TRLimit;
  lHandle: cint;
begin
  Result:=False;
  if FpGetRLimit(RLIMIT_NOFILE,@lLimit)<>0 then
    Exit;
  if lLimit.rlim_cur<cMinHandle+100 then
    begin
    if lLimit.rlim_max<cMinHandle+100 then
      Exit;
    lLimit.rlim_cur:=cMinHandle+100;
    if FpSetRLimit(RLIMIT_NOFILE,@lLimit)<>0 then
      Exit;
    end;
  gFiller:=nil;
  repeat
    lHandle:=FpOpen('/dev/null',O_RDONLY);
    if lHandle<0 then
      Exit;
    SetLength(gFiller,Length(gFiller)+1);
    gFiller[High(gFiller)]:=lHandle;
  until lHandle>=cMinHandle;
  Result:=True;
end;


// Waits up to 5 seconds until the server has accepted a connection
function WaitAccepted: Boolean;

var
  lStart: QWord;
begin
  lStart:=GetTickCount64;
  while (gAccepted=nil) and (GetTickCount64-lStart<5000) do
    Sleep(20);
  Result:=gAccepted<>nil;
end;


// Writes one byte to aStream
procedure SendByte(aStream: TSocketStream);

var
  lByte: Byte;
begin
  lByte:=65;
  aStream.WriteBuffer(lByte,1);
end;


var
  lServer: TServerThread;
  lClient: TInetSocket;
  lRead, lWrite, lExceptions: TSocketStreamArray;
  lByte: Byte;
  lStates: TSocketStates;
begin
  if not FillDescriptors then
    begin
    Writeln('skipped: cannot open descriptors above ',cMinHandle);
    Halt(0);
    end;
  lServer:=TServerThread.Create;
  try
    Sleep(200);
    try
      lClient:=TInetSocket.Create('127.0.0.1',cPort,2000);
      Check(True,'connect with ConnectTimeout succeeds');
    except
      on E: Exception do
        begin
        Check(False,'connect with ConnectTimeout succeeds ('+E.Message+')');
        lClient:=TInetSocket.Create('127.0.0.1',cPort);
        end;
    end;
    try
      Check(lClient.Handle>=cMinHandle,'client descriptor is above 1024 ('+IntToStr(lClient.Handle)+')');
      Check(WaitAccepted,'server accepts with AcceptIdleTimeout');
      if gAccepted<>nil then
        begin
        Check(gAccepted.Handle>=cMinHandle,'accepted descriptor is above 1024 ('+IntToStr(gAccepted.Handle)+')');
        Check(not lClient.CanRead(0),'CanRead(0) is False without data');
        lStates:=lClient.Select([sosCanWrite],0);
        Check(lStates=[sosCanWrite],'Select([sosCanWrite],0) reports writable');

        lRead:=[lClient];
        lWrite:=[lClient];
        lExceptions:=[];
        Check(TSocketStream.Select(lRead,lWrite,lExceptions,0),'class Select without data returns True for the writable stream');
        Check((Length(lRead)=0) and (Length(lWrite)=1),'class Select without data: read list empty, write list has the stream');

        SendByte(gAccepted);
        Check(lClient.CanRead(2000),'CanRead is True after the peer writes');
        lRead:=[lClient];
        lWrite:=[];
        lExceptions:=[];
        Check(TSocketStream.Select(lRead,lWrite,lExceptions,2000) and (Length(lRead)=1),'class Select reports the stream readable');
        Check(lClient.Read(lByte,1)=1,'the byte is read');

        FreeAndNil(gAccepted);
        Check(lClient.CanRead(2000),'CanRead is True after the peer closes');
        Check(lClient.Read(lByte,1)=0,'read after the peer closed returns 0');
        end;
    finally
      lClient.Free;
    end;
  finally
    gAccepted.Free;
    lServer.Free;
  end;
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
{$else unix}
begin
  Writeln('skipped: descriptor numbers above 1024 are a Unix select limit');
end.
{$endif unix}
