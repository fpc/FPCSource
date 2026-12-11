{
  Free Component Library: single-threaded HTTPS responder on the TLS engine, replying with the negotiated parameters;
  GET /keyupdate first requests a KeyUpdate, --echo returns application data. Environment: SSLKEYLOGFILE (key log),
  TLSKEYPASSWORD (password of an encrypted key). Usage: tlsserver [--echo] [--strict-retry-order] <cert> <key> [port]
}
program tlsserver;

{$mode objfpc}{$H+}

uses
  SysUtils, Classes, Sockets, fphashutils, FpTls.Consts, FpTls.Types, FpTls.Server, FpTls.Credentials;

const
  MaxRequest = 1024*1024;

type
  // Appends traffic secrets to the SSLKEYLOGFILE file.
  TKeyLogger = class
  private
    FFileName: String;
  public
    // Logger writing to aFileName.
    constructor Create(const aFileName: String);
    // OnKeyLog handler of the connections.
    procedure DoKeyLog(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes);
  end;


constructor TKeyLogger.Create(const aFileName: String);

begin
  FFileName:=aFileName;
end;


procedure TKeyLogger.DoKeyLog(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes);

var
  lFile: Text;

begin
  AssignFile(lFile,FFileName);
  if FileExists(FFileName) then
    Append(lFile)
  else
    Rewrite(lFile);
  WriteLn(lFile,aLabel,' ',LowerCase(BytesToHexStr(aClientRandom)),' ',LowerCase(BytesToHexStr(aSecret)));
  CloseFile(lFile);
end;


// Send all pending output of aConn on aSocket; False when the socket fails.
function SendPending(aSocket: TSocket; aConn: TTLSServerConnection): Boolean;

var
  lData: TBytes;
  lPos, lCount: SizeInt;

begin
  lData:=aConn.TakeOutput;
  lPos:=0;
  while lPos<Length(lData) do
    begin
    lCount:=fpSend(aSocket,@lData[lPos],Length(lData)-lPos,0);
    if lCount<=0 then
      Exit(False);
    Inc(lPos,lCount);
    end;
  Result:=True;
end;


// The HTTP response for a connection with the parameters of aConn.
function BuildResponse(aConn: TTLSServerConnection): AnsiString;

var
  lSuite, lGroup, lBody: AnsiString;

begin
  WriteStr(lSuite,aConn.CipherSuite);
  WriteStr(lGroup,aConn.Group);
  lBody:=Format('cipher suite: %s'#10'group: %s'#10'signature scheme: %.4x'#10'server name: %s'#10'ALPN: %s'#10,
    [lSuite,lGroup,aConn.SignatureScheme,aConn.ServerName,aConn.ALPNProtocol]);
  Result:='HTTP/1.0 200 OK'#13#10'Content-Type: text/plain'#13#10'Connection: close'#13#10+
    'Content-Length: '+IntToStr(Length(lBody))+#13#10#13#10+lBody;
end;


// Run one connection on aSocket until the response is sent or the connection fails; aEcho echoes the data.
procedure Serve(aSocket: TSocket; aConfig: TTLSServerConfig; aLogger: TKeyLogger; aEcho: Boolean);

var
  lConn: TTLSServerConnection;
  lBuffer: array[0..16383] of Byte;
  lCount: SizeInt;
  lRequest, lChunk, lResponse: AnsiString;

begin
  lConn:=TTLSServerConnection.Create(aConfig);
  try
    if Assigned(aLogger) then
      lConn.OnKeyLog:=@aLogger.DoKeyLog;
    lRequest:='';
    repeat
      lCount:=fpRecv(aSocket,@lBuffer[0],SizeOf(lBuffer),0);
      if lCount<=0 then
        Break;
      lConn.Feed(@lBuffer[0],lCount);
      lCount:=lConn.ApplicationDataAvailable;
      if lCount>0 then
        begin
        SetLength(lChunk,lCount);
        lConn.ReadApplicationData(@lChunk[1],lCount);
        if aEcho then
          lConn.WriteApplicationData(@lChunk[1],lCount)
        else
          lRequest:=lRequest+lChunk;
        end;
      if aEcho then
        begin
        if lConn.PeerClosed then
          lConn.Close;
        end
      else if (lConn.State=tcsConnected) and (Pos(#13#10#13#10,lRequest)>0) then
        begin
        lResponse:=BuildResponse(lConn);
        if Copy(lRequest,1,15)='GET /keyupdate ' then
          lConn.UpdateKeys(True);
        lConn.WriteApplicationData(@lResponse[1],Length(lResponse));
        lConn.Close;
        end
      else if (Length(lRequest)>MaxRequest) or lConn.PeerClosed then
        lConn.Close;
      if not SendPending(aSocket,lConn) then
        Break;
    until lConn.State in [tcsFailed,tcsClosed];
    if lConn.State=tcsFailed then
      WriteLn(StdErr,'Connection failed: ',lConn.ErrorMessage);
  finally
    lConn.Free;
  end;
end;


var
  lCredentials: TTLSKeyCredentials;
  lConfig: TTLSServerConfig;
  lLogger: TKeyLogger;
  lListen, lClient: TSocket;
  lAddr: TInetSockAddr;
  lLen: TSockLen;
  lOption, lFirst: Integer;
  lEcho, lStrictOrder: Boolean;

begin
  lEcho:=False;
  lStrictOrder:=False;
  lFirst:=1;
  while (lFirst<=ParamCount) and (Copy(ParamStr(lFirst),1,2)='--') do
    begin
    if ParamStr(lFirst)='--echo' then
      lEcho:=True
    else if ParamStr(lFirst)='--strict-retry-order' then
      lStrictOrder:=True
    else
      lFirst:=ParamCount;
    Inc(lFirst);
    end;
  if ParamCount<lFirst+1 then
    begin
    WriteLn('Usage: tlsserver [--echo] [--strict-retry-order] <certificate.pem> <key.pem> [port]');
    Halt(1);
    end;
  lCredentials:=TTLSKeyCredentials.Create;
  lCredentials.LoadCertificatesFromFile(ParamStr(lFirst));
  lCredentials.LoadPrivateKeyFromFile(ParamStr(lFirst+1),GetEnvironmentVariable('TLSKEYPASSWORD'));
  lCredentials.Validate;
  lConfig:=TTLSServerConfig.Create;
  lConfig.Credentials:=lCredentials;
  lConfig.StrictRetryOrder:=lStrictOrder;
  lConfig.ALPNProtocols:=['http/1.1'];
  lLogger:=nil;
  if GetEnvironmentVariable('SSLKEYLOGFILE')<>'' then
    lLogger:=TKeyLogger.Create(GetEnvironmentVariable('SSLKEYLOGFILE'));
  lListen:=fpSocket(AF_INET,SOCK_STREAM,0);
  lOption:=1;
  fpSetSockOpt(lListen,SOL_SOCKET,SO_REUSEADDR,@lOption,SizeOf(lOption));
  lAddr:=Default(TInetSockAddr);
  lAddr.sin_family:=AF_INET;
  lAddr.sin_port:=htons(StrToIntDef(ParamStr(lFirst+2),4433));
  if (fpBind(lListen,@lAddr,SizeOf(lAddr))<>0) or (fpListen(lListen,16)<>0) then
    begin
    WriteLn('Cannot listen on port ',ntohs(lAddr.sin_port));
    Halt(1);
    end;
  WriteLn('Listening on port ',ntohs(lAddr.sin_port));
  repeat
    lLen:=SizeOf(lAddr);
    lClient:=fpAccept(lListen,@lAddr,@lLen);
    if lClient<0 then
      Break;
    try
      Serve(lClient,lConfig,lLogger,lEcho);
    except
      on E: Exception do
        WriteLn(StdErr,'Error: ',E.Message);
    end;
    CloseSocket(lClient);
  until False;
  CloseSocket(lListen);
  lLogger.Free;
  lConfig.Free;
  lCredentials.Free;
end.
