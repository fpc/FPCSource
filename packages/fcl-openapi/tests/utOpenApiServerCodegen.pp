unit utOpenApiServerCodegen;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  fpopenapi.objects, fpopenapi.pascaltypes, fpopenapi.generators;

Type

  { TTestServerCodegen }

  TTestServerCodegen = Class(TTestCase)
  private
    FAPI: TOpenAPI;
    FAPIData: TAPIData;
    FSource: string;
    function Generate(const aParentUnit: string): string;
    function Handler(const aName: string): string;
    procedure AssertContains(const Msg, aExpected, aSource: string);
    procedure AssertNotContains(const Msg, aUnexpected, aSource: string);
  Public
    procedure Setup; override;
    procedure TearDown; override;
  Published
    procedure TestClassesInInterface;
    procedure TestCustomParentUnit;
    procedure TestParentUnitNotDuplicated;
    procedure TestRoutesWithMethod;
    procedure TestBodyDeserializedFromContent;
    procedure TestArgumentSeparator;
    procedure TestCreatedStatus;
    procedure TestVoidResult;
    procedure TestArrayResultElementsFreed;
    procedure TestBooleanQueryArgument;
    procedure TestBinaryRequestBody;
    procedure TestBinaryResponse;
    procedure TestStringArrayBody;
    procedure TestArgumentOrder;
    procedure TestNamedStringArrayBody;
  end;

implementation

uses fpopenapi.reader;

const
  RoomsAPI =
    '{"openapi":"3.1.0","info":{"title":"t","version":"1"},'
   +'"components":{"schemas":{'
   +'"Room":{"type":"object","properties":{"id":{"type":"string"}}},'
   +'"RoomInput":{"type":"object","properties":{"title":{"type":"string"}}},'
   +'"Error":{"type":"object","properties":{"code":{"type":"string"}}},'
   +'"IdList":{"type":"array","items":{"type":"string"}}}},'
   +'"paths":{'
   +'"/rooms":{'
   +  '"get":{"tags":["Rooms"],"operationId":"ListRooms",'
   +    '"parameters":[{"name":"all","in":"query","schema":{"type":"boolean"}}],'
   +    '"responses":{"200":{"description":"ok",'
   +    '"content":{"application/json":{"schema":{"type":"array","items":{"$ref":"#/components/schemas/Room"}}}}}}},'
   +  '"post":{"tags":["Rooms"],"operationId":"CreateRoom",'
   +    '"requestBody":{"content":{"application/json":{"schema":{"$ref":"#/components/schemas/RoomInput"}}}},'
   +    '"responses":{"201":{"description":"made","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Room"}}}},'
   +    '"422":{"description":"no","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Error"}}}}}}},'
   +'"/rooms/{roomId}":{'
   +  '"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}}],'
   +  '"get":{"tags":["Rooms"],"operationId":"GetRoom","responses":{'
   +    '"200":{"description":"ok","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Room"}}}}}},'
   +  '"put":{"tags":["Rooms"],"operationId":"UpdateRoom",'
   +    '"requestBody":{"content":{"application/json":{"schema":{"$ref":"#/components/schemas/RoomInput"}}}},'
   +    '"responses":{"200":{"description":"ok","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Room"}}}}}},'
   +  '"delete":{"tags":["Rooms"],"operationId":"DeleteRoom","responses":{'
   +    '"204":{"description":"gone"},'
   +    '"404":{"description":"no","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Error"}}}}}}},'
   +'"/rooms/{roomId}/members":{"put":{"tags":["Rooms"],"operationId":"SetMembers",'
   +  '"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}}],'
   +  '"requestBody":{"content":{"application/json":{"schema":{"type":"array","items":{"type":"string"}}}}},'
   +  '"responses":{"200":{"description":"ok","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Room"}}}}}}},'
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
   +'"/rooms/{roomId}/files":{"post":{"tags":["Files"],"operationId":"UploadFile",'
   +  '"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}},'
   +    '{"name":"X-File-Name","in":"header","required":true,"schema":{"type":"string"}}],'
   +  '"requestBody":{"content":{"application/octet-stream":{"schema":{"type":"string","format":"binary"}}}},'
   +  '"responses":{"201":{"description":"stored","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Room"}}}}}}},'
   +'"/files/{fileId}":{"get":{"tags":["Files"],"operationId":"DownloadFile",'
   +  '"parameters":[{"name":"fileId","in":"path","required":true,"schema":{"type":"string"}}],'
   +  '"responses":{"200":{"description":"bytes","content":{"application/octet-stream":{"schema":{"type":"string","format":"binary"}}}}}}}}}';

{ TTestServerCodegen }

procedure TTestServerCodegen.Setup;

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
  FAPIData.CreateDefaultTypeMaps;
  FAPIData.CreateDefaultAPITypeMaps(False);
  FAPIData.CreateServiceDefs;
  FSource:=Generate('');
end;

function TTestServerCodegen.Generate(const aParentUnit: string): string;

var
  lGen : TServerModuleHandlerCodeGen;

begin
  lGen:=TServerModuleHandlerCodeGen.Create(Nil);
  try
    lGen.AbstractServiceCalls:=True;
    lGen.WriteClassType:=True;
    lGen.OutputUnitName:='rooms.module';
    lGen.DtoUnit:='rooms.dto';
    lGen.SerializerUnit:='rooms.serializer';
    lGen.ModuleParentUnit:=aParentUnit;
    lGen.Execute(FAPIData);
    Result:=lGen.Source.Text;
  finally
    lGen.Free;
  end;
end;

procedure TTestServerCodegen.TearDown;
begin
  FreeAndNil(FAPIData);
  FreeAndNil(FAPI);
  inherited TearDown;
end;

function TTestServerCodegen.Handler(const aName: string): string;

var
  P : Integer;

begin
  P:=Pos('.Handle'+aName+'Request(',FSource);
  AssertTrue('Handler '+aName+' implemented',P>0);
  Result:=Copy(FSource,P,MaxInt);
  P:=Pos(sLineBreak+'end;',Result);
  Result:=Copy(Result,1,P);
end;

procedure TTestServerCodegen.AssertContains(const Msg, aExpected, aSource: string);
begin
  if Pos(aExpected,aSource)=0 then
    Fail(Msg+': "'+aExpected+'" not found in:'+sLineBreak+aSource);
end;

procedure TTestServerCodegen.AssertNotContains(const Msg, aUnexpected, aSource: string);
begin
  if Pos(aUnexpected,aSource)<>0 then
    Fail(Msg+': "'+aUnexpected+'" found in:'+sLineBreak+aSource);
end;

procedure TTestServerCodegen.TestClassesInInterface;
begin
  AssertContains('Classes in the interface uses clause','Classes, fpopenapimodule,',FSource);
end;

procedure TTestServerCodegen.TestCustomParentUnit;
begin
  AssertContains('custom parent unit after fpopenapimodule','Classes, fpopenapimodule, my.parent, httpprotocol,',Generate('my.parent'));
end;

procedure TTestServerCodegen.TestParentUnitNotDuplicated;
begin
  AssertContains('fpopenapimodule listed once','Classes, fpopenapimodule, httpprotocol,',Generate('FPOpenAPIModule'));
end;

procedure TTestServerCodegen.TestRoutesWithMethod;
begin
  AssertContains('GET route','RegisterOpenAPIRoute(aBaseURL,''/rooms/:roomId'',rmGet,@HandleGetRoomRequest,aUseStreaming);',FSource);
  AssertContains('PUT route','RegisterOpenAPIRoute(aBaseURL,''/rooms/:roomId'',rmPut,@HandleUpdateRoomRequest,aUseStreaming);',FSource);
  AssertContains('DELETE route','RegisterOpenAPIRoute(aBaseURL,''/rooms/:roomId'',rmDelete,@HandleDeleteRoomRequest,aUseStreaming);',FSource);
  AssertContains('POST route','RegisterOpenAPIRoute(aBaseURL,''/rooms'',rmPost,@HandleCreateRoomRequest,aUseStreaming);',FSource);
end;

procedure TTestServerCodegen.TestBodyDeserializedFromContent;

var
  S : string;

begin
  S:=Handler('UpdateRoom');
  AssertContains('body variable','_lBody : TRoomInput;',S);
  AssertContains('body from the request content','_lBody:=TRoomInput.Deserialize(aRequest.Content);',S);
  AssertContains('body freed','FreeAndNil(_lBody);',S);
  AssertContains('result freed','FreeAndNil(lResult);',S);
  AssertNotContains('no other body name','_Body ',S);
end;

procedure TTestServerCodegen.TestArgumentSeparator;
begin
  AssertContains('arguments separated by commas','lResult:=UpdateRoom(_aRoomId,_lBody);',Handler('UpdateRoom'));
end;

procedure TTestServerCodegen.TestCreatedStatus;

var
  S : string;

begin
  S:=Handler('CreateRoom');
  AssertContains('201 set','aResponse.SetStatus(201);',S);
  AssertNotContains('no status for 200','SetStatus',Handler('GetRoom'));
end;

procedure TTestServerCodegen.TestVoidResult;

var
  S : string;

begin
  S:=Handler('DeleteRoom');
  AssertNotContains('no result variable','lResult',S);
  AssertContains('path argument read','_aRoomId:=ExtractRequestArgument(aRequest,alPath,''roomId'','''');',S);
  AssertContains('call with its argument','DeleteRoom(_aRoomId);',S);
  AssertContains('204 set','aResponse.SetStatus(204);',S);
  AssertContains('abstract procedure','procedure DeleteRoom(aRoomId: string); virtual; abstract;',FSource);
end;

procedure TTestServerCodegen.TestArrayResultElementsFreed;

var
  S : string;

begin
  S:=Handler('ListRooms');
  AssertContains('index variable','lIndex : Integer;',S);
  AssertContains('elements freed','lResult[lIndex].Free;',S);
  AssertNotContains('array not freed as an object','FreeAndNil(lResult)',S);
end;

procedure TTestServerCodegen.TestBooleanQueryArgument;
begin
  AssertContains('boolean query argument','_aAll:=ExtractRequestArgument(aRequest,alQuery,''all'',False);',Handler('ListRooms'));
end;

procedure TTestServerCodegen.TestBinaryRequestBody;

var
  S : string;

begin
  S:=Handler('UploadFile');
  AssertContains('stream over the request content','_lBody:=TBytesStream.Create(aRequest.ContentBytes);',S);
  AssertNotContains('no deserialization','Deserialize',S);
  AssertContains('header argument','_aX_File_Name:=ExtractRequestArgument(aRequest,alHeader,''X-File-Name'','''');',S);
  AssertContains('stream freed','FreeAndNil(_lBody);',S);
end;

procedure TTestServerCodegen.TestBinaryResponse;

var
  S : string;

begin
  AssertContains('stream result','function DownloadFile(aFileId: string) : TStream; virtual; abstract;',FSource);
  S:=Handler('DownloadFile');
  AssertContains('media type','aResponse.ContentType:=''application/octet-stream'';',S);
  AssertContains('response owns the stream','aResponse.FreeContentStream:=True;',S);
  AssertContains('stream sent','aResponse.ContentStream:=lResult;',S);
  AssertNotContains('not serialized','Serialize',S);
  AssertTrue('stream handed over before it is freed',Pos('lResult:=Nil;',S)<Pos('FreeAndNil(lResult);',S));
end;

procedure TTestServerCodegen.TestStringArrayBody;

var
  S : string;

begin
  S:=Handler('SetMembers');
  AssertContains('array body deserialized','.Deserialize(aRequest.Content);',S);
  AssertNotContains('string elements not freed','_lBody[lIndex]',S);
end;

procedure TTestServerCodegen.TestArgumentOrder;
begin
  AssertContains('abstract procedure arguments in order',
    'procedure DeleteGroup(aRoomId: string; aGroupId: string; aZeta: string; aAlpha: string); virtual; abstract;',FSource);
  AssertContains('call arguments in order','DeleteGroup(_aRoomId,_aGroupId,_aZeta,_aAlpha);',Handler('DeleteGroup'));
end;

procedure TTestServerCodegen.TestNamedStringArrayBody;

var
  S : string;

begin
  AssertContains('abstract function with the named array','function SetOwners(aRoomId: string; aRequest : TIdList) : TRoom; virtual; abstract;',FSource);
  S:=Handler('SetOwners');
  AssertContains('body variable','_lBody : TIdList;',S);
  AssertContains('named array body deserialized','_lBody:=TIdList.Deserialize(aRequest.Content);',S);
  AssertNotContains('string elements not freed','_lBody[lIndex]',S);
end;

initialization
  RegisterTest(TTestServerCodegen);
end.
