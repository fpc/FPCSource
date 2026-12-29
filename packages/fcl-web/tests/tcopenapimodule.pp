{ Tests TFPOpenAPIModule: routes per HTTP method, boolean arguments and error status. }
unit tcopenapimodule;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, httpdefs, httproute, fpopenapimodule;

type

  { TOpenAPITestResponse }

  // Response that sends nothing.
  TOpenAPITestResponse = class(TResponse)
  protected
    procedure DoSendHeaders(aHeaders: TStrings); override;
    procedure DoSendContent; override;
  end;

  { TOpenAPITestModule }

  // Module with a GET and a DELETE handler on one path.
  TOpenAPITestModule = class(TFPOpenAPIModule)
  public
    class var Handled: String;
    class procedure RegisterAPIRoutes(aBaseURL: String; aUseStreaming: Boolean = False); override;
    // Handler for GET.
    procedure HandleGet(aRequest: TRequest; aResponse: TResponse);
    // Handler for DELETE.
    procedure HandleDelete(aRequest: TRequest; aResponse: TResponse);
    // ExtractRequestArgument for a boolean query argument.
    function QueryBoolean(aRequest: TRequest; const aName: String; aDefault: Boolean): Boolean;
    // handleRequestError of the module.
    procedure SendError(aError: Exception; aRequest: TRequest; aResponse: TResponse);
  end;

  { TTestOpenAPIModule }

  TTestOpenAPIModule = class(TTestCase)
  private
    FRequest: TRequest;
    FResponse: TOpenAPITestResponse;
    FModule: TOpenAPITestModule;
    procedure Route(const aMethod: String);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRouteByMethod;
    procedure TestBooleanArgument;
    procedure TestHTTPErrorStatus;
    procedure TestOtherErrorStatus;
  end;

implementation

const
  TestBaseURL = '/openapimoduletest';

{ TOpenAPITestResponse }

procedure TOpenAPITestResponse.DoSendHeaders(aHeaders: TStrings);

begin
end;


procedure TOpenAPITestResponse.DoSendContent;

begin
end;


{ TOpenAPITestModule }

class procedure TOpenAPITestModule.RegisterAPIRoutes(aBaseURL: String; aUseStreaming: Boolean);

begin
  RegisterOpenAPIRoute(aBaseURL,'/items/:id',rmGet,@HandleGet,aUseStreaming);
  RegisterOpenAPIRoute(aBaseURL,'/items/:id',rmDelete,@HandleDelete,aUseStreaming);
end;


procedure TOpenAPITestModule.HandleGet(aRequest: TRequest; aResponse: TResponse);

begin
  Handled:='GET '+aRequest.RouteParams['id'];
end;


procedure TOpenAPITestModule.HandleDelete(aRequest: TRequest; aResponse: TResponse);

begin
  Handled:='DELETE '+aRequest.RouteParams['id'];
end;


function TOpenAPITestModule.QueryBoolean(aRequest: TRequest; const aName: String; aDefault: Boolean): Boolean;

begin
  Result:=ExtractRequestArgument(aRequest,alQuery,aName,aDefault);
end;


procedure TOpenAPITestModule.SendError(aError: Exception; aRequest: TRequest; aResponse: TResponse);

begin
  handleRequestError(aError,aRequest,aResponse);
end;


{ TTestOpenAPIModule }

procedure TTestOpenAPIModule.SetUp;

begin
  THTTPRouter.SetServiceClass(THTTPRouter);
  TOpenAPITestModule.RegisterAPIRoutes(TestBaseURL);
  FRequest:=TRequest.Create;
  FResponse:=TOpenAPITestResponse.Create(FRequest);
  FModule:=TOpenAPITestModule.CreateNew(Nil,0);
  TOpenAPITestModule.Handled:='';
end;


procedure TTestOpenAPIModule.TearDown;

begin
  FreeAndNil(FModule);
  FreeAndNil(FResponse);
  FreeAndNil(FRequest);
end;


procedure TTestOpenAPIModule.Route(const aMethod: String);

begin
  FRequest.Method:=aMethod;
  FRequest.PathInfo:=TestBaseURL+'/items/42';
  HTTPRouter.RouteRequest(FRequest,FResponse);
end;


procedure TTestOpenAPIModule.TestRouteByMethod;

begin
  Route('GET');
  AssertEquals('GET reaches the GET handler','GET 42',TOpenAPITestModule.Handled);
  Route('DELETE');
  AssertEquals('DELETE reaches the DELETE handler','DELETE 42',TOpenAPITestModule.Handled);
end;


procedure TTestOpenAPIModule.TestBooleanArgument;

begin
  AssertTrue('Absent argument gives the default',FModule.QueryBoolean(FRequest,'all',True));
  FRequest.QueryFields.Values['all']:='true';
  AssertTrue('true',FModule.QueryBoolean(FRequest,'all',False));
  FRequest.QueryFields.Values['all']:='false';
  AssertFalse('false',FModule.QueryBoolean(FRequest,'all',True));
  FRequest.QueryFields.Values['all']:='1';
  AssertTrue('1',FModule.QueryBoolean(FRequest,'all',False));
  FRequest.QueryFields.Values['all']:='maybe';
  AssertTrue('Invalid value gives the default',FModule.QueryBoolean(FRequest,'all',True));
end;


procedure TTestOpenAPIModule.TestHTTPErrorStatus;

var
  lError: EHTTP;

begin
  lError:=EHTTP.Create('Room is closed');
  try
    lError.StatusCode:=409;
    FModule.SendError(lError,FRequest,FResponse);
  finally
    lError.Free;
  end;
  AssertEquals('Status of the EHTTP',409,FResponse.Code);
  AssertEquals('Status text','Conflict',FResponse.CodeText);
  AssertTrue('Message in the body',Pos('Room is closed',FResponse.Content)>0);
end;


procedure TTestOpenAPIModule.TestOtherErrorStatus;

var
  lError: Exception;

begin
  lError:=Exception.Create('Boom');
  try
    FModule.SendError(lError,FRequest,FResponse);
  finally
    lError.Free;
  end;
  AssertEquals('Other exceptions give 500',500,FResponse.Code);
end;


initialization
  RegisterTest(TTestOpenAPIModule);
end.
