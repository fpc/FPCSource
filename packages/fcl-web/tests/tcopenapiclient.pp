{ Tests the asynchronous requests and CancelRequest of TFPOpenAPIServiceClient. }
unit tcopenapiclient;

{$mode objfpc}{$H+}
{$modeswitch functionreferences}
{$modeswitch anonymousfunctions}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpwebclient, fpopenapiclient;

type

  { TFakeWebResponse }

  // Response with status 200.
  TFakeWebResponse = class(TWebClientResponse)
  protected
    function GetStatusCode: Integer; override;
  end;

  { TFakeWebClient }

  // Web client whose requests wait until Release is called.
  TFakeWebClient = class(TAbstractWebClient)
  private
    FGate: PRTLEvent;
  protected
    function DoHTTPMethod(const aMethod, aURL: String; aRequest: TWebClientRequest): TWebClientResponse; override;
    function DoCreateRequest(aIsAsync: Boolean; const aRequestID: String): TWebClientRequest; override;
  public
    constructor Create(aOwner: TComponent); override;
    destructor Destroy; override;
    // Lets all waiting and future requests complete.
    procedure Release;
  end;

  // Service interface in the form openapi2pas emits for asynchronous clients.
  IPetService = interface ['{6C1E9A40-5B5E-4F0C-9C51-2C1F6D7A4B10}']
    function GetPet(const aID: String; aCallback: TServiceResponseCallback): TServiceRequestID;
    procedure CancelRequest(aRequestID: TServiceRequestID);
  end;

  { TPetServiceProxy }

  // Service proxy relying on the parent for CancelRequest.
  TPetServiceProxy = class(TFPOpenAPIServiceClient, IPetService)
  public
    // Requests pet aID.
    function GetPet(const aID: String; aCallback: TServiceResponseCallback): TServiceRequestID;
  end;

  { TTestOpenAPIClient }

  TTestOpenAPIClient = class(TTestCase)
  private
    FWebClient: TFakeWebClient;
    FProxy: TPetServiceProxy;
    FService: IPetService;
    FCalls: Integer;
    FLastResult: TServiceResponse;
    function Callback: TServiceResponseCallback;
    function WaitForSynchronize: Boolean;
    function WaitForCalls(aCount: Integer): Boolean;
    procedure ProcessSynchronize(aMilliseconds: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestReturnsBeforeCallback;
    procedure TestCancelRequest;
    procedure TestDistinctRequestIDs;
    procedure TestDestroyWithPendingRequest;
  end;

implementation

{ TFakeWebResponse }

function TFakeWebResponse.GetStatusCode: Integer;

begin
  Result:=200;
end;


{ TFakeWebClient }

constructor TFakeWebClient.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FGate:=RTLEventCreate;
end;


destructor TFakeWebClient.Destroy;

begin
  RTLEventDestroy(FGate);
  inherited Destroy;
end;


procedure TFakeWebClient.Release;

begin
  RTLEventSetEvent(FGate);
end;


function TFakeWebClient.DoHTTPMethod(const aMethod, aURL: String; aRequest: TWebClientRequest): TWebClientResponse;

begin
  RTLEventWaitFor(FGate);
  RTLEventSetEvent(FGate);
  Result:=TFakeWebResponse.Create(aRequest);
  Result.SetContentFromString(aMethod+' '+aURL);
end;


function TFakeWebClient.DoCreateRequest(aIsAsync: Boolean; const aRequestID: String): TWebClientRequest;

begin
  Result:=TWebClientRequest.Create(aIsAsync,aRequestID);
end;


{ TPetServiceProxy }

function TPetServiceProxy.GetPet(const aID: String; aCallback: TServiceResponseCallback): TServiceRequestID;

begin
  Result:=ExecuteRequest('GET',BuildEndPointURL('pets/'+aID),'',aCallback);
end;


{ TTestOpenAPIClient }

function TTestOpenAPIClient.Callback: TServiceResponseCallback;

begin
  Result:=procedure(aResult: TServiceResponse)
    begin
      Inc(FCalls);
      FLastResult:=aResult;
    end;
end;


function TTestOpenAPIClient.WaitForSynchronize: Boolean;

var
  lStart: QWord;

begin
  lStart:=GetTickCount64;
  repeat
    Result:=CheckSynchronize(50);
  until Result or (GetTickCount64-lStart>5000);
end;


function TTestOpenAPIClient.WaitForCalls(aCount: Integer): Boolean;

var
  lStart: QWord;

begin
  lStart:=GetTickCount64;
  repeat
    CheckSynchronize(50);
    Result:=FCalls>=aCount;
  until Result or (GetTickCount64-lStart>5000);
end;


procedure TTestOpenAPIClient.ProcessSynchronize(aMilliseconds: Integer);

var
  lStart: QWord;

begin
  lStart:=GetTickCount64;
  repeat
    CheckSynchronize(10);
  until GetTickCount64-lStart>QWord(aMilliseconds);
end;


procedure TTestOpenAPIClient.SetUp;

begin
  FWebClient:=TFakeWebClient.Create(nil);
  FProxy:=TPetServiceProxy.Create(nil);
  FProxy.WebClient:=FWebClient;
  FProxy.BaseURL:='http://localhost/api';
  FService:=FProxy;
  FCalls:=0;
  FLastResult:=Default(TServiceResponse);
end;


procedure TTestOpenAPIClient.TearDown;

begin
  FService:=nil;
  FreeAndNil(FProxy);
  FreeAndNil(FWebClient);
end;


procedure TTestOpenAPIClient.TestReturnsBeforeCallback;

var
  lID: TServiceRequestID;

begin
  lID:=FService.GetPet('7',Callback);
  AssertTrue('Request ID returned',lID<>'');
  AssertEquals('Callback not invoked before the request completes',0,FCalls);
  FWebClient.Release;
  AssertTrue('Result synchronized to the main thread',WaitForSynchronize);
  AssertEquals('Callback invoked once',1,FCalls);
  AssertEquals('Request ID of result',lID,FLastResult.RequestID);
  AssertEquals('Status code',200,FLastResult.StatusCode);
  AssertEquals('Content','GET http://localhost/api/pets/7',FLastResult.Content);
end;


procedure TTestOpenAPIClient.TestCancelRequest;

var
  lID: TServiceRequestID;

begin
  lID:=FService.GetPet('7',Callback);
  FService.CancelRequest(lID);
  FWebClient.Release;
  AssertTrue('Worker synchronized with the main thread',WaitForSynchronize);
  AssertEquals('Callback of cancelled request not invoked',0,FCalls);
end;


procedure TTestOpenAPIClient.TestDistinctRequestIDs;

var
  lID1, lID2: TServiceRequestID;

begin
  lID1:=FService.GetPet('1',Callback);
  lID2:=FService.GetPet('2',Callback);
  AssertTrue('Request IDs differ',lID1<>lID2);
  FService.CancelRequest(lID1);
  FWebClient.Release;
  AssertTrue('Request that was not cancelled called back',WaitForCalls(1));
  ProcessSynchronize(250);
  AssertEquals('Only the request that was not cancelled calls back',1,FCalls);
  AssertEquals('Request ID of result',lID2,FLastResult.RequestID);
end;


procedure TTestOpenAPIClient.TestDestroyWithPendingRequest;

begin
  FService.GetPet('7',Callback);
  FService:=nil;
  FreeAndNil(FProxy);
  FWebClient.Release;
  AssertTrue('Worker synchronized with the main thread',WaitForSynchronize);
  AssertEquals('Callback of destroyed client not invoked',0,FCalls);
end;


initialization
  RegisterTest(TTestOpenAPIClient);
end.
