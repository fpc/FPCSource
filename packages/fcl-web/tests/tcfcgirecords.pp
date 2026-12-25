{ Tests TFCgiHandler with malformed FastCGI records: request IDs, name-value lengths, missing
  FCGI_BEGIN_REQUEST, parameters after the content, and serving on after a malformed record. }
unit tcfcgirecords;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, sockets, httpdefs, httproute, custfcgi;

type

  { TCountingRequest }

  TCountingRequest = class(TFCGIRequest)
  public
    destructor Destroy; override;
  end;

  { TRecordHandler }

  TRecordHandler = class(TFCgiHandler)
  protected
    function CreateRequest: TFCGIRequest; override;
  public
    // Passes aRecord to ProcessRecord, with bytes of value $FF behind its content
    function Process(const aRecord: RawByteString; out aRequest: TRequest; out aResponse: TResponse): Boolean;
  end;

  { TTestFCgiRecords }

  TTestFCgiRecords = class(TTestCase)
  private
    FHandler: TRecordHandler;
    FRoute: THTTPRoute;
    procedure HandleSmall(aRequest: TRequest; aResponse: TResponse);
    // Processes aRecord and returns the class name of the exception it raises, or ''
    function ProcessError(const aRecord: RawByteString): String;
    // Sends FCGI_BEGIN_REQUEST, a params record with aParams, the end of the params and an empty
    // FCGI_STDIN for aID, and returns the request
    function RunRequest(aID: Word; const aParams: RawByteString): TRequest;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestValidRequest;
    procedure TestParamsWithoutBeginRequest;
    procedure TestRequestIDBeyondGrowth;
    procedure TestHighestRequestID;
    procedure TestLengthOverflow;
    procedure TestNameLengthAtEndOfRecord;
    procedure TestTruncatedFourByteLength;
    procedure TestCGIVarWithoutParams;
    procedure TestParamsAfterContent;
    procedure TestSkipFirstScriptComponent;
    procedure TestRepeatedBeginRequest;
    procedure TestServesAfterMalformedRecord;
  end;

implementation

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF} fastcgi;

const
  cBeginRequest = 1;
  cParams = 4;
  cStdIn = 5;
  cGuardSize = 64;

var
  gDestroyed: Integer;

type

  { TRunThread }

  TRunThread = class(TThread)
  private
    FHandler: TFCgiHandler;
    FError: String;
  protected
    procedure Execute; override;
  public
    constructor Create(aHandler: TFCgiHandler);
    property Error: String read FError;
  end;

{ Unit helpers }

// A FastCGI record of type aType for aID with aContent
function FCGIRecord(aType: Byte; aID: Word; const aContent: RawByteString): RawByteString;

begin
  Result:=AnsiChar(1)+AnsiChar(aType)+AnsiChar(aID shr 8)+AnsiChar(aID and $FF)
    +AnsiChar(Length(aContent) shr 8)+AnsiChar(Length(aContent) and $FF)+AnsiChar(0)+AnsiChar(0)+aContent;
end;


// The FCGI_BEGIN_REQUEST record of a responder for aID
function BeginRecord(aID: Word; aKeepConnection: Boolean = False): RawByteString;

begin
  Result:=FCGIRecord(cBeginRequest,aID,AnsiChar(0)+AnsiChar(1)+AnsiChar(Ord(aKeepConnection))+StringOfChar(AnsiChar(0),5));
end;


// A FastCGI name-value pair with names and values shorter than 128 bytes
function FCGIParam(const aName, aValue: RawByteString): RawByteString;

begin
  Result:=AnsiChar(Length(aName))+AnsiChar(Length(aValue))+aName+aValue;
end;


// A port on 127.0.0.1 that is free at the moment of the call
function FreePort: Word;

var
  lSocket: TSocket;
  lAddr: TInetSockAddr;
  lLen: TSockLen;

begin
  lSocket:=fpSocket(AF_INET,SOCK_STREAM,0);
  FillChar(lAddr,SizeOf(lAddr),0);
  lAddr.sin_family:=AF_INET;
  lAddr.sin_addr:=StrToNetAddr('127.0.0.1');
  fpBind(lSocket,@lAddr,SizeOf(lAddr));
  lLen:=SizeOf(lAddr);
  fpGetSockName(lSocket,@lAddr,@lLen);
  Result:=NToHs(lAddr.sin_port);
  CloseSocket(lSocket);
end;


// Connects to aPort on 127.0.0.1, with a receive timeout of 10 seconds
function Connect(aPort: Word): TSocket;

var
  lAddr: TInetSockAddr;
{$IFDEF WINDOWS}
  lTimeout: DWORD;
{$ELSE}
  lTimeout: TTimeVal;
{$ENDIF}
  I: Integer;

begin
  FillChar(lAddr,SizeOf(lAddr),0);
  lAddr.sin_family:=AF_INET;
  lAddr.sin_addr:=StrToNetAddr('127.0.0.1');
  lAddr.sin_port:=HToNs(aPort);
  for I:=1 to 50 do
    begin
    Result:=fpSocket(AF_INET,SOCK_STREAM,0);
    if fpConnect(Result,@lAddr,SizeOf(lAddr))=0 then
      begin
{$IFDEF WINDOWS}
      lTimeout:=10000;
{$ELSE}
      lTimeout.tv_sec:=10;
      lTimeout.tv_usec:=0;
{$ENDIF}
      fpSetSockOpt(Result,SOL_SOCKET,SO_RCVTIMEO,@lTimeout,SizeOf(lTimeout));
      Exit;
      end;
    CloseSocket(Result);
    Sleep(100);
    end;
  Result:=-1;
end;


// Reads the FCGI_STDOUT data of one response from aSocket
function ReadResponse(aSocket: TSocket): String;

var
  lHeader: array[0..7] of Byte;
  lContent: RawByteString;
  lLen: Integer;

begin
  Result:='';
  while fpRecv(aSocket,@lHeader,SizeOf(lHeader),MSG_WAITALL)=SizeOf(lHeader) do
    begin
    lLen:=lHeader[4] shl 8+lHeader[5]+lHeader[6];
    SetLength(lContent,lLen);
    if (lLen>0) and (fpRecv(aSocket,@lContent[1],lLen,MSG_WAITALL)<>lLen) then
      Break;
    if lHeader[1]=6 then
      Result:=Result+Copy(lContent,1,lHeader[4] shl 8+lHeader[5]);
    if lHeader[1]=3 then
      Break;
    end;
end;


{ TCountingRequest }

destructor TCountingRequest.Destroy;

begin
  Inc(gDestroyed);
  inherited Destroy;
end;


{ TRecordHandler }

function TRecordHandler.CreateRequest: TFCGIRequest;

begin
  Result:=TCountingRequest.Create;
  Result.PathInfoHandling:=PathInfoHandling;
end;


function TRecordHandler.Process(const aRecord: RawByteString; out aRequest: TRequest; out aResponse: TResponse): Boolean;

var
  lBuf: PByte;

begin
  lBuf:=GetMem(Length(aRecord)+cGuardSize);
  try
    Move(aRecord[1],lBuf^,Length(aRecord));
    FillChar(lBuf[Length(aRecord)],cGuardSize,$FF);
    Result:=ProcessRecord(PFCGI_Header(lBuf),aRequest,aResponse);
  finally
    FreeMem(lBuf);
  end;
end;


{ TRunThread }

constructor TRunThread.Create(aHandler: TFCgiHandler);

begin
  FHandler:=aHandler;
  inherited Create(False);
end;


procedure TRunThread.Execute;

begin
  try
    FHandler.Run;
  except
    on E: Exception do
      FError:=E.ClassName+': '+E.Message;
  end;
end;


{ TTestFCgiRecords }

procedure TTestFCgiRecords.HandleSmall(aRequest: TRequest; aResponse: TResponse);

begin
  aResponse.ContentType:='text/plain';
  aResponse.Content:='small ok';
end;


function TTestFCgiRecords.ProcessError(const aRecord: RawByteString): String;

var
  lRequest: TRequest;
  lResponse: TResponse;

begin
  Result:='';
  try
    FHandler.Process(aRecord,lRequest,lResponse);
  except
    on E: Exception do
      Result:=E.ClassName;
  end;
end;


function TTestFCgiRecords.RunRequest(aID: Word; const aParams: RawByteString): TRequest;

var
  lResponse: TResponse;

begin
  AssertFalse('FCGI_BEGIN_REQUEST completes no request',FHandler.Process(BeginRecord(aID),Result,lResponse));
  if aParams<>'' then
    AssertFalse('the params record completes no request',FHandler.Process(FCGIRecord(cParams,aID,aParams),Result,lResponse));
  AssertFalse('the end of the params completes no request',FHandler.Process(FCGIRecord(cParams,aID,''),Result,lResponse));
  AssertTrue('the empty FCGI_STDIN completes the request',FHandler.Process(FCGIRecord(cStdIn,aID,''),Result,lResponse));
  AssertNotNull('the request is returned',Result);
  AssertNotNull('the response is returned',lResponse);
end;


procedure TTestFCgiRecords.SetUp;

begin
  gDestroyed:=0;
  FHandler:=TRecordHandler.Create(nil);
  FRoute:=nil;
end;


procedure TTestFCgiRecords.TearDown;

begin
  if Assigned(FRoute) then
    HTTPRouter.DeleteRoute(FRoute);
  FreeAndNil(FHandler);
end;


procedure TTestFCgiRecords.TestValidRequest;

var
  lRequest: TRequest;

begin
  lRequest:=RunRequest(1,FCGIParam('REQUEST_METHOD','GET')+FCGIParam('QUERY_STRING','a=1'));
  AssertEquals('REQUEST_METHOD is the method','GET',lRequest.Method);
  AssertEquals('QUERY_STRING is the query','a=1',lRequest.QueryString);
end;


procedure TTestFCgiRecords.TestParamsWithoutBeginRequest;

begin
  AssertEquals('a params record without FCGI_BEGIN_REQUEST raises EHTTP','EHTTP',
    ProcessError(FCGIRecord(cParams,1,FCGIParam('REQUEST_METHOD','GET'))));
end;


procedure TTestFCgiRecords.TestRequestIDBeyondGrowth;

var
  lRequest: TRequest;

begin
  lRequest:=RunRequest(100,FCGIParam('REQUEST_METHOD','GET'));
  AssertEquals('a request with ID 100 is processed','GET',lRequest.Method);
end;


procedure TTestFCgiRecords.TestHighestRequestID;

var
  lRequest: TRequest;

begin
  lRequest:=RunRequest(65535,FCGIParam('REQUEST_METHOD','GET'));
  AssertEquals('a request with ID 65535 is processed','GET',lRequest.Method);
end;


procedure TTestFCgiRecords.TestLengthOverflow;

var
  lRequest: TRequest;

begin
  lRequest:=RunRequest(1,FCGIParam('REQUEST_METHOD','GET')+FCGIParam('QUERY_STRING','a=1')+#$FF#$FF#$FF#$FF#$FF#$FF#$FF#$FF);
  AssertEquals('the pair before name and value lengths of $7FFFFFFF is kept','a=1',lRequest.QueryString);
end;


procedure TTestFCgiRecords.TestNameLengthAtEndOfRecord;

var
  lRequest: TRequest;

begin
  lRequest:=RunRequest(1,FCGIParam('REQUEST_METHOD','GET')+FCGIParam('QUERY_STRING','b=2')+#5);
  AssertEquals('the pair before a name length at the end of the record is kept','b=2',lRequest.QueryString);
end;


procedure TTestFCgiRecords.TestTruncatedFourByteLength;

var
  lRequest: TRequest;

begin
  lRequest:=RunRequest(1,FCGIParam('REQUEST_METHOD','GET')+FCGIParam('QUERY_STRING','c=3')+#$80#0);
  AssertEquals('the pair before a truncated four byte length is kept','c=3',lRequest.QueryString);
end;


procedure TTestFCgiRecords.TestCGIVarWithoutParams;

var
  lRequest: TFCGIRequest;

begin
  lRequest:=TFCGIRequest.Create;
  try
    AssertEquals('a CGI variable of a request without params is empty','',lRequest.ServerSoftware);
  finally
    lRequest.Free;
  end;
end;


procedure TTestFCgiRecords.TestParamsAfterContent;

var
  lRequest: TRequest;
  lResponse: TResponse;

begin
  FHandler.Process(BeginRecord(1),lRequest,lResponse);
  FHandler.Process(FCGIRecord(cParams,1,FCGIParam('REQUEST_METHOD','GET')),lRequest,lResponse);
  FHandler.Process(FCGIRecord(cParams,1,''),lRequest,lResponse);
  FHandler.Process(FCGIRecord(cStdIn,1,'x'),lRequest,lResponse);
  FHandler.Process(FCGIRecord(cParams,1,FCGIParam('REQUEST_METHOD','POST')),lRequest,lResponse);
  AssertTrue('the empty FCGI_STDIN completes the request',FHandler.Process(FCGIRecord(cStdIn,1,''),lRequest,lResponse));
  AssertEquals('a params record after the content does not change the method','GET',lRequest.Method);
end;


procedure TTestFCgiRecords.TestSkipFirstScriptComponent;

var
  lRequest: TRequest;

begin
  FHandler.PathInfoHandling:=pihSkipFirstScriptComponent;
  lRequest:=RunRequest(1,FCGIParam('REQUEST_METHOD','GET')+FCGIParam('SCRIPT_NAME','/app/x.lua'));
  AssertEquals('pihSkipFirstScriptComponent removes /app/ from the script name','x.lua',lRequest.PathInfo);
end;


procedure TTestFCgiRecords.TestRepeatedBeginRequest;

var
  lRequest: TRequest;
  lResponse: TResponse;

begin
  FHandler.Process(BeginRecord(1),lRequest,lResponse);
  FHandler.Process(FCGIRecord(cParams,1,FCGIParam('REQUEST_METHOD','GET')),lRequest,lResponse);
  AssertEquals('a second FCGI_BEGIN_REQUEST for the same ID raises no exception','',ProcessError(BeginRecord(1)));
  AssertEquals('a second FCGI_BEGIN_REQUEST for the same ID frees the first request',1,gDestroyed);
end;


procedure TTestFCgiRecords.TestServesAfterMalformedRecord;

var
  lThread: TRunThread;
  lClient: TSocket;
  lData: RawByteString;
  lByte: Byte;
  lPort: Word;
  lEnd: QWord;

begin
  FRoute:=HTTPRouter.RegisterRoute('/small',@HandleSmall);
  lPort:=FreePort;
  FHandler.Address:='127.0.0.1';
  FHandler.Port:=lPort;
  lThread:=TRunThread.Create(FHandler);
  try
    lClient:=Connect(lPort);
    AssertTrue('connected to the handler',lClient>=0);
    try
      lData:=FCGIRecord(cParams,1,FCGIParam('REQUEST_METHOD','GET'));
      AssertEquals('malformed record sent',Length(lData),fpSend(lClient,@lData[1],Length(lData),0));
      AssertTrue('the handler closes the connection of a malformed record',fpRecv(lClient,@lByte,1,0)<=0);
    finally
      CloseSocket(lClient);
    end;
    Sleep(200);
    AssertFalse('Run goes on after a malformed record ('+lThread.Error+')',lThread.Finished);
    lClient:=Connect(lPort);
    AssertTrue('connected to the handler again',lClient>=0);
    try
      lData:=BeginRecord(1)+FCGIRecord(cParams,1,FCGIParam('REQUEST_METHOD','GET')+FCGIParam('PATH_INFO','/small')
        +FCGIParam('REQUEST_URI','/small')+FCGIParam('QUERY_STRING','')+FCGIParam('SERVER_PROTOCOL','HTTP/1.1'))
        +FCGIRecord(cParams,1,'')+FCGIRecord(cStdIn,1,'');
      AssertEquals('request sent',Length(lData),fpSend(lClient,@lData[1],Length(lData),0));
      AssertTrue('the request on a new connection is answered',Pos('small ok',ReadResponse(lClient))>0);
    finally
      CloseSocket(lClient);
    end;
  finally
    FHandler.Terminate;
    lEnd:=GetTickCount64+3000;
    while not lThread.Finished and (GetTickCount64<lEnd) do
      Sleep(20);
    if lThread.Finished then
      lThread.Free
    else
      FHandler:=nil;
  end;
end;


initialization
  RegisterTest(TTestFCgiRecords);
end.
