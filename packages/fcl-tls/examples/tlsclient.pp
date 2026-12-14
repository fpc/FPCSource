{
  Free Component Library: HTTPS GET on the TLS client engine; prints the negotiated parameters to standard error
  and the response to standard output. With --cafile the certificate is verified against the PEM bundle, otherwise
  not. Environment: SSLKEYLOGFILE (key log). Usage: tlsclient [--cafile <file>] <host> [port] [path] [alpn,...]
}
program tlsclient;

{$mode objfpc}{$H+}

uses
  SysUtils, Classes, ssockets, fphashutils, FpTls.Consts, FpTls.Types, FpTls.Client, FpTls.X509Verify;

type
  // Appends traffic secrets to the SSLKEYLOGFILE file.
  TKeyLogger = class
  private
    FFileName: String;
  public
    // Logger writing to aFileName.
    constructor Create(const aFileName: String);
    // OnKeyLog handler of the connection.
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


// Send all pending output of aConn on aSocket.
procedure SendPending(aSocket: TSocketStream; aConn: TTLSClientConnection);

var
  lData: TBytes;

begin
  lData:=aConn.TakeOutput;
  if Length(lData)>0 then
    aSocket.WriteBuffer(lData[0],Length(lData));
end;


// Read from aSocket into aConn; False at the end of the stream.
function Receive(aSocket: TSocketStream; aConn: TTLSClientConnection): Boolean;

var
  lBuffer: array[0..16383] of Byte;
  lCount: Integer;

begin
  lCount:=aSocket.Read(lBuffer,SizeOf(lBuffer));
  Result:=lCount>0;
  if Result then
    aConn.Feed(@lBuffer[0],lCount);
end;


var
  lHost, lPath, lRequest: String;
  lPort: Integer;
  lSocket: TInetSocket;
  lConfig: TTLSClientConfig;
  lConn: TTLSClientConnection;
  lLogger: TKeyLogger;
  lBuffer: array[0..16383] of Byte;
  lCount: SizeInt;
  lOut: THandleStream;
  lVerifier: TTLSX509Verifier;
  lCAFile: String;
  lFirst: Integer;

begin
  lFirst:=1;
  lCAFile:='';
  if ParamStr(1)='--cafile' then
    begin
    lCAFile:=ParamStr(2);
    lFirst:=3;
    end;
  if ParamCount<lFirst then
    begin
    WriteLn(StdErr,'Usage: tlsclient [--cafile <file>] <host> [port] [path] [alpn,...]');
    Halt(2);
    end;
  lHost:=ParamStr(lFirst);
  lPort:=StrToIntDef(ParamStr(lFirst+1),443);
  lPath:=ParamStr(lFirst+2);
  if lPath='' then
    lPath:='/';
  lLogger:=nil;
  lVerifier:=nil;
  lConfig:=TTLSClientConfig.Create;
  lSocket:=TInetSocket.Create(lHost,lPort);
  lConn:=TTLSClientConnection.Create(lConfig,lHost);
  lOut:=THandleStream.Create(StdOutputHandle);
  try
    if lCAFile<>'' then
      begin
      lVerifier:=TTLSX509Verifier.Create;
      WriteLn(StdErr,'Trusted certificates: ',lVerifier.TrustStore.AddCertificatesFromFile(lCAFile));
      lConfig.Verifier:=lVerifier;
      end
    else
      lConfig.VerifyPeer:=False;
    if ParamStr(lFirst+3)<>'' then
      lConfig.ALPNProtocols:=ParamStr(lFirst+3).Split([',']);
    if GetEnvironmentVariable('SSLKEYLOGFILE')<>'' then
      begin
      lLogger:=TKeyLogger.Create(GetEnvironmentVariable('SSLKEYLOGFILE'));
      lConn.OnKeyLog:=@lLogger.DoKeyLog;
      end;
    lConn.Start;
    SendPending(lSocket,lConn);
    while lConn.State=tcsHandshake do
      begin
      if not Receive(lSocket,lConn) then
        Break;
      SendPending(lSocket,lConn);
      end;
    if lConn.State<>tcsConnected then
      begin
      WriteLn(StdErr,'Handshake failed: ',lConn.ErrorMessage);
      ExitCode:=1;
      Exit;
      end;
    WriteLn(StdErr,'Cipher suite: ',HexStr(TLSCipherSuiteCode(lConn.CipherSuite),4),'  group: ',
      HexStr(TLSGroupCode(lConn.Group),4),'  signature: ',HexStr(lConn.SignatureScheme,4),'  ALPN: ',
      lConn.ALPNProtocol,'  HelloRetryRequest: ',lConn.HelloRetry,'  certificates: ',
      Length(lConn.PeerCertificates));
    lRequest:='GET '+lPath+' HTTP/1.0'#13#10'Host: '+lHost+#13#10'Connection: close'#13#10#13#10;
    lConn.WriteApplicationData(PByte(PAnsiChar(lRequest)),Length(lRequest));
    SendPending(lSocket,lConn);
    repeat
      repeat
        lCount:=lConn.ReadApplicationData(@lBuffer[0],SizeOf(lBuffer));
        if lCount>0 then
          lOut.WriteBuffer(lBuffer[0],lCount);
      until lCount=0;
      SendPending(lSocket,lConn);
    until (lConn.State<>tcsConnected) or not Receive(lSocket,lConn);
    repeat
      lCount:=lConn.ReadApplicationData(@lBuffer[0],SizeOf(lBuffer));
      if lCount>0 then
        lOut.WriteBuffer(lBuffer[0],lCount);
    until lCount=0;
    if lConn.State=tcsFailed then
      begin
      WriteLn(StdErr,'Connection failed: ',lConn.ErrorMessage);
      ExitCode:=1;
      end;
  finally
    lOut.Free;
    lConn.Free;
    lSocket.Free;
    lConfig.Free;
    lVerifier.Free;
    lLogger.Free;
  end;
end.
