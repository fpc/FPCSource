{ Free Component Library: HTTPS GET on the TLS client engine; parameters to standard error, response to standard
  output. Verification against a PEM bundle (--cafile), a directory (--cadir) or the system store (--system), else
  none; --proxy http://[user:pass@]host:port tunnels through an HTTP proxy; --keyshare
  mlkem|x25519|p256|p384 sends only that key share instead of X25519MLKEM768 and x25519.
  Environment: SSLKEYLOGFILE. Usage: tlsclient [options] <host> [port] [path] [alpn,...] }
program tlsclient;

{$mode objfpc}{$H+}

uses
  SysUtils, Classes, ssockets, base64, fphashutils, FpTls.Consts, FpTls.Types, FpTls.Client, FpTls.X509Verify;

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


// Socket to aHost:aPort through a CONNECT tunnel of the HTTP proxy aProxy (http://[user:pass@]host:port).
function ConnectThroughProxy(const aProxy, aHost: String; aPort: Integer): TInetSocket;

var
  lAddress, lAuth, lRequest, lReply: String;
  lAt, lColon: Integer;
  lChar: AnsiChar;

begin
  lAddress:=aProxy;
  if Pos('://',lAddress)>0 then
    Delete(lAddress,1,Pos('://',lAddress)+2);
  if (lAddress<>'') and (lAddress[Length(lAddress)]='/') then
    SetLength(lAddress,Length(lAddress)-1);
  lAuth:='';
  lAt:=LastDelimiter('@',lAddress);
  if lAt>0 then
    begin
    lAuth:=Copy(lAddress,1,lAt-1);
    Delete(lAddress,1,lAt);
    end;
  lColon:=LastDelimiter(':',lAddress);
  Result:=TInetSocket.Create(Copy(lAddress,1,lColon-1),StrToIntDef(Copy(lAddress,lColon+1,5),8080));
  try
    lRequest:=Format('CONNECT %s:%d HTTP/1.1'#13#10'Host: %s:%d'#13#10,[aHost,aPort,aHost,aPort]);
    if lAuth<>'' then
      lRequest:=lRequest+'Proxy-Authorization: Basic '+EncodeStringBase64(lAuth)+#13#10;
    lRequest:=lRequest+#13#10;
    Result.WriteBuffer(lRequest[1],Length(lRequest));
    lReply:='';
    while Copy(lReply,Length(lReply)-3,4)<>#13#10#13#10 do
      begin
      if Result.Read(lChar,1)<>1 then
        raise Exception.Create('Proxy closed the connection');
      lReply:=lReply+lChar;
      end;
    if Pos(' 200',Copy(lReply,1,Pos(#13#10,lReply)))=0 then
      raise Exception.Create('Proxy refused: '+Copy(lReply,1,Pos(#13#10,lReply)-1));
  except
    Result.Free;
    raise;
  end;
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
  lTrust, lTrustArg, lProxy, lKeyShare: String;
  lFirst: Integer;

begin
  lFirst:=1;
  lTrust:='';
  lTrustArg:='';
  lProxy:='';
  lKeyShare:='';
  while Copy(ParamStr(lFirst),1,2)='--' do
    begin
    if (ParamStr(lFirst)='--cafile') or (ParamStr(lFirst)='--cadir') then
      begin
      lTrust:=ParamStr(lFirst);
      lTrustArg:=ParamStr(lFirst+1);
      Inc(lFirst);
      end
    else if ParamStr(lFirst)='--system' then
      lTrust:='--system'
    else if ParamStr(lFirst)='--proxy' then
      begin
      lProxy:=ParamStr(lFirst+1);
      Inc(lFirst);
      end
    else if ParamStr(lFirst)='--keyshare' then
      begin
      lKeyShare:=ParamStr(lFirst+1);
      Inc(lFirst);
      end;
    Inc(lFirst);
    end;
  if ParamCount<lFirst then
    begin
    WriteLn(StdErr,'Usage: tlsclient [--cafile <file> | --cadir <dir> | --system] [--proxy <url>] [--keyshare mlkem|x25519|p256|p384]',
      ' <host> [port] [path] [alpn,...]');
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
  if lKeyShare='mlkem' then
    lConfig.KeyShareGroups:=[tgX25519MLKEM768]
  else if lKeyShare='x25519' then
    lConfig.KeyShareGroups:=[tgX25519]
  else if lKeyShare='p256' then
    lConfig.KeyShareGroups:=[tgSecp256r1]
  else if lKeyShare='p384' then
    lConfig.KeyShareGroups:=[tgSecp384r1];
  if lProxy<>'' then
    lSocket:=ConnectThroughProxy(lProxy,lHost,lPort)
  else
    lSocket:=TInetSocket.Create(lHost,lPort);
  lConn:=TTLSClientConnection.Create(lConfig,lHost);
  lOut:=THandleStream.Create(StdOutputHandle);
  try
    if lTrust<>'' then
      begin
      lVerifier:=TTLSX509Verifier.Create;
      if lTrust='--cafile' then
        lVerifier.TrustStore.AddCertificatesFromFile(lTrustArg)
      else if lTrust='--cadir' then
        lVerifier.TrustStore.AddCertificatesFromDirectory(lTrustArg)
      else
        lVerifier.TrustStore:=TLSSystemTrustStore;
      WriteLn(StdErr,'Trusted certificates: ',lVerifier.TrustStore.Count);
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
