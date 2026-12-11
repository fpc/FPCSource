unit utOpenApiClientCodegen;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  fpopenapi.objects, fpopenapi.pascaltypes, fpopenapi.generators;

Type

  { TTestClientCodegen }

  TTestClientCodegen = Class(TTestCase)
  private
    FAPI: TOpenAPI;
    FAPIData: TAPIData;
    procedure Prepare;
    function Interfaces(aAsync: Boolean): string;
    function Implementation_(aAsync, aParentHasCancelRequest: Boolean): string;
    procedure AssertContains(const Msg, aExpected, aSource: string);
    procedure AssertNotContains(const Msg, aUnexpected, aSource: string);
  Public
    procedure Setup; override;
    procedure TearDown; override;
  Published
    procedure TestAsyncDirectives;
    procedure TestAsyncRequestIDType;
    procedure TestAsyncCallbackTypes;
    procedure TestAsyncMethodBody;
    procedure TestAsyncVoidMethodBody;
    procedure TestAsyncCancelRequestFromParent;
    procedure TestAsyncCancelRequestGenerated;
    procedure TestSyncMethodBody;
    procedure TestAsyncHeaderParameters;
    procedure TestSyncHeaderParameters;
    procedure TestNoHeadersWithoutHeaderParameters;
    procedure TestBinaryResponseResultType;
    procedure TestAsyncBinaryResponse;
    procedure TestSyncBinaryResponse;
    procedure TestResponseReferenceResult;
    procedure TestResponseReferenceBody;
    procedure TestAsyncArgumentOrder;
    procedure TestSyncArgumentOrder;
    procedure TestNamedStringArrayBody;
    procedure TestExtractObjectFields;
  end;

implementation

uses fpopenapi.reader;

const
  RoomsAPI =
    '{"openapi":"3.1.0","info":{"title":"t","version":"1"},'
   +'"components":{"schemas":{'
   +'"Room":{"type":"object","properties":{"id":{"type":"string"}}},'
   +'"Error":{"type":"object","properties":{"code":{"type":"string"}}},'
   +'"IdList":{"type":"array","items":{"type":"string"}}},'
   +'"responses":{"Conflict":{"description":"c","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Error"}}}}}},'
   +'"paths":{'
   +'"/rooms":{"get":{"tags":["Rooms"],"operationId":"ListRooms","responses":{"200":{"description":"ok",'
   +  '"content":{"application/json":{"schema":{"type":"array","items":{"$ref":"#/components/schemas/Room"}}}}}}}},'
   +'"/rooms/{roomId}":{'
   +  '"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}}],'
   +  '"get":{"tags":["Rooms"],"operationId":"GetRoom","responses":{'
   +    '"200":{"description":"ok","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Room"}}}},'
   +    '"404":{"description":"no","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Error"}}}}}},'
   +  '"delete":{"tags":["Rooms"],"operationId":"DeleteRoom","responses":{'
   +    '"204":{"description":"gone"},'
   +    '"404":{"description":"no","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Error"}}}}}}},'
   +'"/rooms/{roomId}/close":{"post":{"tags":["Rooms"],"operationId":"CloseRoom",'
   +  '"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}}],'
   +  '"responses":{"204":{"description":"closed"}}}},'
   +'"/rooms/{roomId}/open":{"post":{"tags":["Rooms"],"operationId":"OpenRoom",'
   +  '"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}}],'
   +  '"responses":{"204":{"description":"opened"},"409":{"$ref":"#/components/responses/Conflict"}}}},'
   +'"/rooms/{roomId}/groups/{groupId}":{'
   +  '"parameters":[{"name":"groupId","in":"path","required":true,"schema":{"type":"string"}},'
   +    '{"name":"zeta","in":"query","required":true,"schema":{"type":"string"}}],'
   +  '"delete":{"tags":["Rooms"],"operationId":"DeleteGroup",'
   +  '"parameters":[{"name":"alpha","in":"query","required":true,"schema":{"type":"string"}},'
   +    '{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}}],'
   +  '"responses":{"204":{"description":"gone"}}}},'
   +'"/rooms/{roomId}/owners":{"put":{"tags":["Rooms"],"operationId":"SetOwners",'
   +  '"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}}],'
   +  '"requestBody":{"content":{"application/json":{"schema":{"$ref":"#/components/schemas/IdList"}}}},'
   +  '"responses":{"200":{"description":"ok","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Room"}}}}}}},'
   +'"/rooms/{roomId}/files":{"post":{"tags":["Rooms"],"operationId":"UploadFile",'
   +  '"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}},'
   +    '{"name":"X-File-Name","in":"header","required":true,"schema":{"type":"string"}}],'
   +  '"requestBody":{"content":{"application/octet-stream":{"schema":{"type":"string","format":"binary"}}}},'
   +  '"responses":{"201":{"description":"stored","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Room"}}}}}}},'
   +'"/rooms/{roomId}/download":{"get":{"tags":["Rooms"],"operationId":"DownloadFile",'
   +  '"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}}],'
   +  '"responses":{"200":{"description":"bytes","content":{"application/octet-stream":{"schema":{"type":"string","format":"binary"}}}},'
   +    '"404":{"description":"no","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Error"}}}}}}}}}';

{ TTestClientCodegen }

procedure TTestClientCodegen.Setup;

var
  lReader : TOpenAPIReader;

begin
  inherited Setup;
  FAPI:=TOpenAPI.Create;
  lReader:=TOpenAPIReader.Create(Nil);
  try
    lReader.ReadFromString(FAPI,RoomsAPI);
  finally
    lReader.Free;
  end;
  FAPIData:=TAPIData.Create(FAPI);
end;

procedure TTestClientCodegen.TearDown;
begin
  FreeAndNil(FAPIData);
  FreeAndNil(FAPI);
  inherited TearDown;
end;

procedure TTestClientCodegen.Prepare;
begin
  FAPIData.CreateDefaultTypeMaps;
  FAPIData.CreateDefaultAPITypeMaps(False);
  FAPIData.CreateServiceDefs;
end;

function TTestClientCodegen.Interfaces(aAsync: Boolean): string;

var
  lGen : TServiceInterfaceCodeGen;

begin
  Prepare;
  lGen:=TServiceInterfaceCodeGen.Create(Nil);
  try
    lGen.AsyncService:=aAsync;
    lGen.OutputUnitName:='rooms.service.intf';
    lGen.DtoUnit:='rooms.dto';
    lGen.Execute(FAPIData);
    Result:=lGen.Source.Text;
  finally
    lGen.Free;
  end;
end;

function TTestClientCodegen.Implementation_(aAsync, aParentHasCancelRequest: Boolean): string;

var
  lGen : TServiceImplementationCodeGen;

begin
  Prepare;
  lGen:=TServiceImplementationCodeGen.Create(Nil);
  try
    lGen.AsyncService:=aAsync;
    lGen.ParentHasCancelRequest:=aParentHasCancelRequest;
    lGen.OutputUnitName:='rooms.service.impl';
    lGen.DtoUnit:='rooms.dto';
    lGen.SerializerUnit:='rooms.serializer';
    lGen.ServiceInterfaceUnit:='rooms.service.intf';
    lGen.Execute(FAPIData);
    Result:=lGen.Source.Text;
  finally
    lGen.Free;
  end;
end;

procedure TTestClientCodegen.AssertContains(const Msg, aExpected, aSource: string);
begin
  if Pos(aExpected,aSource)=0 then
    Fail(Msg+': "'+aExpected+'" not found in:'+sLineBreak+aSource);
end;

procedure TTestClientCodegen.AssertNotContains(const Msg, aUnexpected, aSource: string);
begin
  if Pos(aUnexpected,aSource)<>0 then
    Fail(Msg+': "'+aUnexpected+'" found in:'+sLineBreak+aSource);
end;

procedure TTestClientCodegen.TestAsyncDirectives;

var
  S : string;

begin
  S:=Implementation_(True,True);
  AssertContains('function references','{$modeswitch functionreferences}',S);
  AssertContains('anonymous functions','{$modeswitch anonymousfunctions}',S);
  AssertNotContains('one directive per mode switch','functionreferences, anonymousfunctions',S);
end;

procedure TTestClientCodegen.TestAsyncRequestIDType;

var
  S : string;

begin
  S:=Interfaces(True);
  AssertContains('request ID type of fpopenapiclient','Function GetRoom(aRoomId : string; aCallback : TRoomsServiceGetRoomResultCallback) : TServiceRequestID;',S);
  AssertNotContains('no undeclared request ID type','TRESTServiceRequestID',S);
end;

procedure TTestClientCodegen.TestAsyncCallbackTypes;

var
  S : string;

begin
  S:=Interfaces(True);
  AssertContains('callback of a method with several responses',
    'TRoomsServiceGetRoomResultCallback = reference to procedure(aResult : TRoomsServiceGetRoomResult);',S);
  AssertContains('callback of a void method with several responses',
    'TRoomsServiceDeleteRoomResultCallback = reference to procedure(aResult : TRoomsServiceDeleteRoomResult);',S);
  AssertContains('callback of a simple method',
    'TRoomArrayServiceResultCallback = reference to procedure(aResult : TRoomArrayServiceResult);',S);
  AssertNotContains('void callback comes from fpopenapiclient','TVoidServiceResultCallback = ',S);
end;

procedure TTestClientCodegen.TestAsyncMethodBody;

var
  S : string;

begin
  S:=Implementation_(True,True);
  AssertContains('path parameter','lUrl:=ReplacePathParam(lURL,''roomId'',aRoomId);',S);
  AssertContains('asynchronous call',' Result:=ExecuteRequest(''GET'',lURL,'''',',S);
  AssertContains('response handler','procedure(aResponse : TServiceResponse)',S);
  AssertContains('result variable','lResult : TRoomsServiceGetRoomResult;',S);
  AssertContains('result from the response','lResult.FStatusCode:=aResponse.StatusCode;',S);
  AssertContains('callback','aCallback(lResult);',S);
  AssertNotContains('no synchronous call','lResponse:=ExecuteRequest',S);
  AssertNotContains('no default of the result record',' Result:=Default(TRoomsServiceGetRoomResult);',S);
end;

procedure TTestClientCodegen.TestAsyncVoidMethodBody;

var
  S : string;

begin
  S:=Implementation_(True,True);
  AssertContains('void method','Function TRoomsServiceProxy.CloseRoom(aRoomId : string; aCallback : TRoomsServiceCloseRoomResultCallback) : TServiceRequestID;',S);
  AssertContains('void call','Result:=ExecuteRequest(''POST'',lURL,'''',',S);
  AssertContains('void result','lResult.FResponseKind:=TRoomsServiceCloseRoomResponseKind.RoomsServiceCloseRoomrkSuccess;',S);
  AssertContains('callback','aCallback(lResult);',S);
end;

procedure TTestClientCodegen.TestAsyncCancelRequestFromParent;

var
  S : string;

begin
  S:=Implementation_(True,True);
  AssertNotContains('parent implements CancelRequest','TRoomsServiceProxy.CancelRequest',S);
end;

procedure TTestClientCodegen.TestAsyncCancelRequestGenerated;

var
  S : string;

begin
  S:=Implementation_(True,False);
  AssertContains('declared','Procedure CancelRequest(aRequestID : TServiceRequestID);',S);
  AssertContains('implemented','Procedure TRoomsServiceProxy.CancelRequest(aRequestID : TServiceRequestID);',S);
end;

procedure TTestClientCodegen.TestSyncMethodBody;

var
  S : string;

begin
  S:=Implementation_(False,True);
  AssertContains('synchronous call','lResponse:=ExecuteRequest(''GET'',lURL,'''');',S);
  AssertContains('result','Result.FStatusCode:=lResponse.StatusCode;',S);
  AssertContains('path parameter','lUrl:=ReplacePathParam(lURL,''roomId'',aRoomId);',S);
end;

procedure TTestClientCodegen.TestAsyncHeaderParameters;

var
  S, lBody : string;

begin
  S:=Implementation_(True,True);
  AssertContains('content type argument',
    'Function TRoomsServiceProxy.UploadFile(aRoomId : string; aX_File_Name : string; aRequest : TStream; aCallback : TRoomServiceResultCallback; aContentType : string = ''application/octet-stream'') : TServiceRequestID;',S);
  lBody:=Copy(S,Pos('Function TRoomsServiceProxy.UploadFile',S),MaxInt);
  AssertContains('headers saved','lSavedHeaders.Assign(RequestHeaders);',lBody);
  AssertContains('header parameter set','RequestHeaders.Values[''X-File-Name'']:=aX_File_Name;',lBody);
  AssertContains('content type set','RequestHeaders.Values[''Content-Type'']:=aContentType;',lBody);
  AssertContains('binary body','Result:=ExecuteRequest(''POST'',lURL,StreamToString(aRequest),',lBody);
  AssertContains('headers restored','RequestHeaders.Assign(lSavedHeaders);',lBody);
  AssertTrue('headers set before the call',
    Pos('RequestHeaders.Values[''X-File-Name'']',lBody)<Pos('ExecuteRequest(',lBody));
  AssertTrue('headers restored after the call',
    Pos('RequestHeaders.Assign(lSavedHeaders)',lBody)>Pos('aCallback(lResult);',lBody));
end;

procedure TTestClientCodegen.TestSyncHeaderParameters;

var
  S, lBody : string;

begin
  S:=Implementation_(False,True);
  lBody:=Copy(S,Pos('Function TRoomsServiceProxy.UploadFile',S),MaxInt);
  AssertContains('header parameter set','RequestHeaders.Values[''X-File-Name'']:=aX_File_Name;',lBody);
  AssertContains('synchronous call','lResponse:=ExecuteRequest(''POST'',lURL,aRequest);',lBody);
  AssertTrue('headers restored before the result is handled',
    Pos('RequestHeaders.Assign(lSavedHeaders)',lBody)<Pos('Result:=TRoomServiceResult.Create(lResponse);',lBody));
end;

procedure TTestClientCodegen.TestNoHeadersWithoutHeaderParameters;

var
  S, lBody : string;

begin
  S:=Implementation_(True,True);
  lBody:=Copy(S,Pos('Function TRoomsServiceProxy.GetRoom',S),MaxInt);
  lBody:=Copy(lBody,1,Pos('Function TRoomsServiceProxy.',Copy(lBody,2,MaxInt)));
  AssertNotContains('no header handling','lSavedHeaders',lBody);
end;

procedure TTestClientCodegen.TestBinaryResponseResultType;

var
  S : string;

begin
  S:=Interfaces(True);
  AssertContains('stream field','FValue: TStream;',S);
  AssertContains('stream property','property Value: TStream read FValue;',S);
  AssertContains('response stream argument',
    'Function DownloadFile(aRoomId : string; aResponseStream : TStream; aCallback : TRoomsServiceDownloadFileResultCallback) : TServiceRequestID;',S);
end;

procedure TTestClientCodegen.TestAsyncBinaryResponse;

var
  S, lBody : string;

begin
  S:=Implementation_(True,True);
  lBody:=Copy(S,Pos('Function TRoomsServiceProxy.DownloadFile',S),MaxInt);
  AssertContains('bytes written to the response stream',
    'aResponseStream.WriteBuffer(aResponse.Content[1],Length(aResponse.Content));',lBody);
  AssertContains('response stream is the result value','lResult.FValue:=aResponseStream;',lBody);
  AssertTrue('result value set for the binary response',
    Pos('lResult.FValue:=aResponseStream;',lBody)<Pos('404: begin',lBody));
end;

procedure TTestClientCodegen.TestSyncBinaryResponse;

var
  S, lBody : string;

begin
  S:=Implementation_(False,True);
  lBody:=Copy(S,Pos('Function TRoomsServiceProxy.DownloadFile',S),MaxInt);
  AssertContains('response read into the response stream',
    'lResponse:=ExecuteRequest(''GET'',lURL,'''',aResponseStream);',lBody);
  AssertContains('response stream is the result value','Result.FValue:=aResponseStream;',lBody);
end;

procedure TTestClientCodegen.TestResponseReferenceResult;

var
  S : string;

begin
  S:=Interfaces(True);
  AssertContains('typed result of a referenced response','FError409: TError;',S);
  AssertContains('property of a referenced response','property Error409: TError read FError409;',S);
end;

procedure TTestClientCodegen.TestResponseReferenceBody;

var
  S, lBody : string;

begin
  S:=Implementation_(True,True);
  lBody:=Copy(S,Pos('Function TRoomsServiceProxy.OpenRoom',S),MaxInt);
  AssertContains('referenced response deserialized','lResult.FError409:=TError.Deserialize(aResponse.Content);',lBody);
end;

procedure TTestClientCodegen.TestAsyncArgumentOrder;

var
  S : string;

begin
  S:=Interfaces(True);
  AssertContains('path arguments in path order, then the others in declaration order',
    'Function DeleteGroup(aRoomId : string; aGroupId : string; aZeta : string; aAlpha : string; aCallback : ',S);
end;

procedure TTestClientCodegen.TestSyncArgumentOrder;

var
  S : string;

begin
  S:=Implementation_(False,True);
  AssertContains('path arguments in path order, then the others in declaration order',
    'Function TRoomsServiceProxy.DeleteGroup(aRoomId : string; aGroupId : string; aZeta : string; aAlpha : string) : ',S);
end;

procedure TTestClientCodegen.TestNamedStringArrayBody;

var
  S : string;

begin
  S:=Implementation_(True,True);
  AssertContains('method with the named array',
    'Function TRoomsServiceProxy.SetOwners(aRoomId : string; aRequest : TIdList; aCallback : TRoomServiceResultCallback) : TServiceRequestID;',S);
  AssertContains('named array body serialized','Result:=ExecuteRequest(''PUT'',lURL,aRequest.Serialize,',S);
end;

procedure TTestClientCodegen.TestExtractObjectFields;

var
  S : string;

begin
  S:=Interfaces(True);
  AssertContains('extract of the success object declared','function ExtractValue: TRoom;',S);
  AssertContains('extract of a referenced error declared','function ExtractError409: TError;',S);
  AssertContains('extract of a referenced error implemented','.ExtractError409: TError;',S);
  AssertContains('extracted error no longer owned','FError409:=nil;',S);
end;

initialization
  RegisterTest(TTestClientCodegen);
end.
