unit UtOpenApiPascalTypes;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson.schema.types, fpjson.schema.pascaltypes,
  fpopenapi.types, fpopenapi.objects, fpopenapi.pascaltypes;

Type

  { TTestPascalTypes }

  TTestPascalTypes = Class(TTestCase)
  private
    FAPI: TOpenAPI;
    FAPIData: TAPIData;
    function AssertService(const Msg: String; aService: TAPIService; const aName: string; aMethods: array of string): TAPIService;
    function AssertServiceMethod(const Msg: string; aMethod: TAPIServiceMethod; aParams: array of string; const aResultName,
      aBodyName: string): TAPIServiceMethod;
    function AssertServiceMethodResult(const Msg: string; aMethod: TAPIServiceMethod; aResultTypeData: TAPITypeData;
      const aResultClassName, aResultInterfaceName: string): TAPIServiceMethod;
    procedure AssertSimpleComponent(const Msg: String; aType: TAPITypeData);
  Public
    class procedure AssertEquals(const Msg: string; aExpected, aActual: TPascalType); overload;
    function AssertPascalTypeData(const Msg: string; aType: TPascalTypeData; aPascaltype: TPascalType; const aSchemaName, aPascalName: String) : TPascalTypeData;
    procedure AssertProperty(Msg: String; aType: TPascalTypeData; aIndex: Integer; const aSchemaName, aPascalName, aPascalTypeName: String; aPascalType: TPascalType; aTypeData: TPascalTypeData);
    procedure Load(const aFileName: string);
    procedure LoadString(const aJSON: string);
    procedure CreateServices(const aJSON: string);
    procedure Setup; override;
    procedure TearDown; override;
    Property API : TOpenAPI Read FAPI;
    Property Data : TAPIData Read FAPIData;
  Published
    procedure TestHookup;
    procedure TestFindService;
    procedure TestSimpleComponent;
    procedure TestSimpleService;
    procedure TestSimpleServiceArrayArgument;
    procedure TestDoubleServiceArrayArgument;
    procedure TestServiceNoApplicationJSONResponse;
    procedure TestServiceNoApplicationJSONRequestBody;
    procedure TestPathLevelParameter;
    procedure TestOperationRedefinesPathParameter;
    procedure TestReferencedParameter;
    procedure TestHeaderParameterLocation;
    procedure TestPathParametersInTemplateOrder;
    procedure TestOtherParametersInDeclarationOrder;
    procedure TestServiceNoContentResponse;
    procedure TestBinaryRequestBodyAnyMediaType;
    procedure TestBinaryRequestBodyOctetStreamListedLast;
    procedure TestRequestBodyOnlyTextMediaType;
    procedure TestBinaryResponse;
    procedure TestNamedSimpleArrayComponent;
    procedure TestNamedSimpleArrayProperty;
    procedure TestNamedSimpleArrayRequestBody;
    procedure TestNamedSimpleArrayDto;
    procedure TestNamedSimpleArraySerializer;
  end;

implementation

uses typinfo, fpopenapi.reader, fpopenapi.generators;

{ TTestPascalTypes }

class procedure TTestPascalTypes.AssertEquals(const Msg : string; aExpected, aActual : TPascalType);

begin
  AssertEquals(Msg,GetEnumName(Typeinfo(TPascalType),Ord(aExpected)),
                   GetEnumName(Typeinfo(TPascalType),Ord(aActual)));
end;

function TTestPascalTypes.AssertPascalTypeData(const Msg: string; aType: TPascalTypeData; aPascaltype: TPascalType;
  const aSchemaName, aPascalName: String): TPascalTypeData;
begin
  AssertNotNull(Msg+': have type',aType);
  AssertEquals(Msg+' Schema name',aSchemaName,aType.SchemaName);
  AssertEquals(Msg+' Pascal name',aPascalName,aType.PascalName);
  AssertEquals(Msg+' Pascal type',aPascalType,aType.PascalType);
  Result:=aType;
end;


procedure TTestPascalTypes.AssertProperty(Msg : String; aType : TPascalTypeData; aIndex : Integer; const aSchemaName,aPascalName,aPascalTypeName : String; aPascalType : TPascalType; aTypeData: TPascalTypeData);

var
  lProp : TPascalPropertyData;

begin
  AssertNotNull(Msg+': have type',aType);
  AssertTrue(Msg+': have properties',aType.PropertyCount>0);
  AssertTrue(Msg+': have valid index',aIndex<aType.PropertyCount);
  lProp:=aType.Properties[aIndex];
  AssertNotNull(Msg+': have property',lProp);
  AssertEquals(Msg+': schema name',aSchemaName,lProp.SchemaName);
  AssertEquals(Msg+': pascal name',aPascalName,lProp.PascalName);
  AssertEquals(Msg+': Pascal type name',aPascalTypeName,lProp.PascalTypeName);
  AssertEquals(Msg+': Pascal type',aPascalType,lProp.PropertyType);
  AssertSame(Msg+': Type data',aTypeData,lProp.TypeData);
end;


procedure TTestPascalTypes.Setup;
begin
  inherited Setup;
  FAPI:=TOpenAPI.Create;
  FAPIData:=TAPIData.Create(FAPI);
end;

procedure TTestPascalTypes.TearDown;
begin
  FreeAndNil(FAPIData);
  FreeAndNil(FAPI);
  inherited TearDown;
end;

procedure TTestPascalTypes.TestHookup;
begin
  AssertNotNull('Have api',API);
  AssertNotNull('Have data',Data);
  AssertFalse('API empty',API.HasKeyWord(oakComponents) or API.HasKeyWord(oakPaths));
end;

procedure TTestPascalTypes.TestFindService;

var
  lService : TAPIService;

begin
  lService:=Data.AddService('a');
  AssertNotNull('Have service',lService);
  AssertSame('Find correct service',lService,Data.FindService('a'));
  AssertNull('unexisting service',Data.FindService('ab'));
end;

procedure TTestPascalTypes.AssertSimpleComponent(const Msg : String; aType : TAPITypeData);

begin
  AssertNotNull(Msg+': Have type',aType);
  AssertEquals(Msg+': Have type name','a',aType.SchemaName);
  AssertEquals(Msg+': Have pascal name','Ta',aType.PascalName);
  AssertEquals(Msg+': Have 2 properties',2,aType.PropertyCount);
  AssertProperty(Msg+': prop b', aType,0,'b','b','string',ptString,Data.ApiNamedTypes['string']);
  AssertProperty(Msg+': prop c', aType,1,'c','c','integer',ptInteger,Data.ApiNamedTypes['integer']);
end;

procedure TTestPascalTypes.TestSimpleComponent;

begin
  load('simplecomponent');
  AssertTrue('Have components',API.HasKeyWord(oakComponents));
  Data.CreateDefaultTypeMaps;
  Data.CreateDefaultAPITypeMaps(False);
  AssertEquals('Have 1 API type',1,Data.TypeCount);
  AssertSimpleComponent('First component',Data.APITypes[0]);
end;

function TTestPascalTypes.AssertService(const Msg: String; aService: TAPIService; const aName: string; aMethods: array of string
  ): TAPIService;

var
  I : integer;

begin
  AssertNotNull(Msg+': Have service',aService);
  AssertEquals(Msg+': service name',aName,aService.ServiceName);
  AssertEquals(Msg+': count',Length(aMethods),aService.MethodCount);
  for I:=0 to aService.MethodCount-1 do
    AssertEquals(Msg+': method '+IntToStr(I),aMethods[i],aService.Methods[i].MethodName);
  Result:=aService;
end;

function TTestPascalTypes.AssertServiceMethod(const Msg: string; aMethod: TAPIServiceMethod; aParams: array of string;
  const aResultName, aBodyName: string): TAPIServiceMethod;

var
  I : Integer;

begin
  AssertNotNull(Msg+': have method',aMethod);
  AssertEquals(Msg+': param count',Length(aParams),aMethod.ParamCount);
  for I:=0 to aMethod.ParamCount-1 do
    AssertEquals(Msg+': param '+IntToStr(I),aParams[I],aMethod.Param[I].Name);
  AssertEquals(Msg+': ResultDtoType',aResultName,aMethod.ResultDtoType);
  AssertEquals(Msg+': BodyName',aBodyName,aMethod.RequestBodyType);
  Result:=aMethod;
end;

function TTestPascalTypes.AssertServiceMethodResult(const Msg: string; aMethod: TAPIServiceMethod; aResultTypeData: TAPITypeData;
  const aResultClassName, aResultInterfaceName: string): TAPIServiceMethod;

begin
  AssertNotNull(Msg+': have method',aMethod);
  AssertEquals(Msg+': ResultClassType',aResultClassName,aMethod.ResultClassType);
  AssertEquals(Msg+': ResultInterfaceType',aResultInterfaceName,aMethod.ResultType);
  AssertSame(Msg+': BodyName',aResultTypeData,aMethod.ResultDataType);
  Result:=aMethod;
end;

procedure TTestPascalTypes.TestSimpleService;

var
  lService : TAPIService;
  lMethod : TAPIServiceMethod;
begin
  load('simpleservice');
  AssertTrue('Have components',API.HasKeyWord(oakComponents));
  Data.CreateDefaultTypeMaps;
  Data.CreateDefaultAPITypeMaps(False);
  Data.CreateServiceDefs;
  AssertEquals('Have 1 API type',1,Data.TypeCount);
  AssertSimpleComponent('First component',Data.APITypes[0]);
  AssertEquals('Have 1 service type',1,Data.ServiceCount);
  lService:=AssertService('First component',Data.Services[0],'SimpleService',['List']);
  lMethod:=AssertServiceMethod('Method List',lService.Methods[0],[],'Ta','');
  AssertServiceMethodResult('Method List',lMethod,Data.APITypes[0],'TaObj','Ia');
end;

procedure TTestPascalTypes.TestSimpleServiceArrayArgument;
var
  lService : TAPIService;
  lMethod : TAPIServiceMethod;
begin
  load('simpleservicearray');
  AssertTrue('Have components',API.HasKeyWord(oakComponents));
  Data.CreateDefaultTypeMaps;
  Data.CreateDefaultAPITypeMaps(False);
  Data.CreateServiceDefs;
  AssertEquals('Have 2 API type',2,Data.TypeCount);
  AssertSimpleComponent('First component',Data.APITypes[0]);
  AssertPascalTypeData('Element type',Data.APITypes[1],ptArray,'[a]','TaArray');
  AssertEquals('Have 1 service def',1,Data.ServiceCount);
  lService:=AssertService('First service',Data.Services[0],'SimpleService',['List']);
  lMethod:=AssertServiceMethod('Service 0 Method List',lService.Methods[0],[],'TaArray','');
  AssertServiceMethodResult('Service 0 Method List',lMethod,Data.APITypes[1],'TaArray','IaArray');
end;

procedure TTestPascalTypes.TestDoubleServiceArrayArgument;
var
  lService : TAPIService;
  lMethod : TAPIServiceMethod;
begin
  load('doubleservicearray');
  AssertTrue('Have components',API.HasKeyWord(oakComponents));
  Data.CreateDefaultTypeMaps;
  Data.CreateDefaultAPITypeMaps(False);
  Data.CreateServiceDefs;
  AssertEquals('Have 2 API type',2,Data.TypeCount);
  AssertSimpleComponent('First component',Data.APITypes[0]);
  AssertPascalTypeData('Element type',Data.APITypes[1],ptArray,'[a]','TaArray');
  AssertEquals('Have 2 services',2,Data.ServiceCount);
  lService:=AssertService('First Service',Data.Services[1],'SimpleService',['List']);
  lMethod:=AssertServiceMethod('Service 0 Method List',lService.Methods[0],[],'TaArray','');
  AssertServiceMethodResult('Service 0 Method List',lMethod,Data.APITypes[1],'TaArray','IaArray');
  lService:=AssertService('second service',Data.Services[0],'Simple2Service',['List2']);
  lMethod:=AssertServiceMethod('Service 1 Method List',lService.Methods[0],[],'TaArray','');
  AssertServiceMethodResult('service 1 List',lMethod,Data.APITypes[1],'TaArray','IaArray');
end;

procedure TTestPascalTypes.TestServiceNoApplicationJSONResponse;

begin
  load('noapplicationjsonresponse');
  AssertTrue('Have components',API.HasKeyWord(oakComponents));
  Data.CreateDefaultTypeMaps;
  Data.CreateDefaultAPITypeMaps(False);
  Data.CreateServiceDefs;
  AssertEquals('API type count',1,Data.TypeCount);
  AssertEquals('Service count',0,Data.ServiceCount);
end;

procedure TTestPascalTypes.TestServiceNoApplicationJSONRequestBody;

begin
  load('noapplicationjsonrequestbody');
  AssertTrue('Have components',API.HasKeyWord(oakComponents));
  Data.CreateDefaultTypeMaps;
  Data.CreateDefaultAPITypeMaps(False);
  Data.CreateServiceDefs;
  AssertEquals('API type count',1,Data.TypeCount);
  AssertEquals('Service count',0,Data.ServiceCount);
end;

const
  RoomPathParam = '{"name":"roomId","in":"path","required":true,"schema":{"type":"string"}}';
  RoomResponse = '"responses":{"200":{"description":"ok","content":{"application/json":{"schema":{"type":"string"}}}}}';

procedure TTestPascalTypes.TestPathLevelParameter;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},"paths":{"/rooms/{roomId}":{'
    +'"parameters":['+RoomPathParam+'],'
    +'"get":{"operationId":"GetRoom",'+RoomResponse+'}}}}');
  AssertEquals('Service count',1,Data.ServiceCount);
  lMethod:=Data.Services[0].Methods[0];
  AssertServiceMethod('GetRoom',lMethod,['aRoomId'],'string','');
  AssertEquals('Original name','roomId',lMethod.Param[0].OriginalName);
  AssertTrue('Location is path',lMethod.Param[0].Location=plPath);
end;

procedure TTestPascalTypes.TestOperationRedefinesPathParameter;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},"paths":{"/rooms/{roomId}":{'
    +'"parameters":['+RoomPathParam+'],'
    +'"get":{"operationId":"GetRoom",'
    +'"parameters":[{"name":"roomId","in":"path","required":true,"schema":{"type":"integer"}}],'
    +RoomResponse+'}}}}');
  lMethod:=Data.Services[0].Methods[0];
  AssertServiceMethod('GetRoom',lMethod,['aRoomId'],'string','');
  AssertEquals('Operation type wins',ptInteger,lMethod.Param[0].ArgType);
end;

procedure TTestPascalTypes.TestReferencedParameter;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},'
    +'"components":{"parameters":{"RoomId":'+RoomPathParam+'}},'
    +'"paths":{"/rooms/{roomId}":{'
    +'"parameters":[{"$ref":"#/components/parameters/RoomId"}],'
    +'"get":{"operationId":"GetRoom",'+RoomResponse+'}}}}');
  lMethod:=Data.Services[0].Methods[0];
  AssertServiceMethod('GetRoom',lMethod,['aRoomId'],'string','');
  AssertEquals('Original name','roomId',lMethod.Param[0].OriginalName);
  AssertEquals('Pascal type',ptString,lMethod.Param[0].ArgType);
end;

procedure TTestPascalTypes.TestHeaderParameterLocation;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},"paths":{"/files":{'
    +'"get":{"operationId":"ListFiles",'
    +'"parameters":[{"name":"X-Trace","in":"header","schema":{"type":"string"}},'
    +'{"name":"session","in":"cookie","schema":{"type":"string"}}],'
    +RoomResponse+'}}}}');
  lMethod:=Data.Services[0].Methods[0];
  AssertTrue('Header location',lMethod.ParamByName('X-Trace').Location=plHeader);
  AssertTrue('Cookie location',lMethod.ParamByName('session').Location=plCookie);
end;

procedure TTestPascalTypes.TestPathParametersInTemplateOrder;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},"paths":{"/rooms/{roomId}/groups/{groupId}":{'
    +'"parameters":[{"name":"groupId","in":"path","required":true,"schema":{"type":"string"}}],'
    +'"get":{"operationId":"GetGroup",'
    +'"parameters":['+RoomPathParam+'],'
    +RoomResponse+'}}}}');
  lMethod:=Data.Services[0].Methods[0];
  AssertServiceMethod('GetGroup',lMethod,['aRoomId','aGroupId'],'string','');
end;

procedure TTestPascalTypes.TestOtherParametersInDeclarationOrder;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},"paths":{"/rooms/{roomId}":{'
    +'"parameters":[{"name":"zeta","in":"query","schema":{"type":"string"}},'+RoomPathParam+'],'
    +'"get":{"operationId":"GetRoom",'
    +'"parameters":[{"name":"X-Trace","in":"header","schema":{"type":"string"}},'
    +'{"name":"alpha","in":"query","schema":{"type":"string"}}],'
    +RoomResponse+'}}}}');
  lMethod:=Data.Services[0].Methods[0];
  AssertServiceMethod('GetRoom',lMethod,['aRoomId','aZeta','aX_Trace','aAlpha'],'string','');
end;

procedure TTestPascalTypes.TestServiceNoContentResponse;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},'
    +'"components":{"schemas":{"a":{"type":"object","properties":{"b":{"type":"string"}}}}},'
    +'"paths":{"/me/password":{'
    +'"put":{"operationId":"ChangePassword",'
    +'"requestBody":{"content":{"application/json":{"schema":{"$ref":"#/components/schemas/a"}}}},'
    +'"responses":{"204":{"description":"changed"},'
    +'"422":{"description":"refused","content":{"application/json":{"schema":{"$ref":"#/components/schemas/a"}}}}}}},'
    +'"/me/logout":{"post":{"operationId":"Logout","responses":{"204":{"description":"done"}}}}}}');
  AssertEquals('Service count',1,Data.ServiceCount);
  AssertService('Me service',Data.Services[0],'MeService',['ChangePassword','Logout']);
  lMethod:=Data.Services[0].Methods[0];
  AssertNull('No result type',lMethod.ResultDataType);
  AssertEquals('Body type','Ta',lMethod.RequestBodyType);
  AssertNull('Logout has no result type',Data.Services[0].Methods[1].ResultDataType);
end;

procedure TTestPascalTypes.TestBinaryRequestBodyAnyMediaType;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},"paths":{"/files":{'
    +'"post":{"operationId":"Upload",'
    +'"requestBody":{"content":{"*/*":{"schema":{"type":"string","format":"binary"}}}},'
    +RoomResponse+'}}}}');
  AssertEquals('Service count',1,Data.ServiceCount);
  lMethod:=Data.Services[0].Methods[0];
  AssertNotNull('Body type',lMethod.RequestBodyDataType);
  AssertTrue('Binary body',lMethod.RequestBodyDataType.BinaryData);
  AssertEquals('Body media type','*/*',lMethod.RequestBodyDataType.ContentType);
  AssertEquals('Body Pascal type','TStream',lMethod.RequestBodyType);
end;

procedure TTestPascalTypes.TestBinaryRequestBodyOctetStreamListedLast;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},"paths":{"/files":{'
    +'"post":{"operationId":"Upload",'
    +'"requestBody":{"content":{"*/*":{"schema":{"type":"string","format":"binary"}},'
    +'"application/octet-stream":{"schema":{"type":"string","format":"binary"}}}},'
    +RoomResponse+'}}}}');
  AssertEquals('Service count',1,Data.ServiceCount);
  lMethod:=Data.Services[0].Methods[0];
  AssertNotNull('Body type',lMethod.RequestBodyDataType);
  AssertTrue('Binary body',lMethod.RequestBodyDataType.BinaryData);
  AssertEquals('Body media type','application/octet-stream',lMethod.RequestBodyDataType.ContentType);
  AssertEquals('Body Pascal type','TStream',lMethod.RequestBodyType);
end;

procedure TTestPascalTypes.TestRequestBodyOnlyTextMediaType;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},"paths":{"/notes":{'
    +'"post":{"operationId":"AddNote",'
    +'"requestBody":{"content":{"text/plain":{"schema":{"type":"string"}}}},'
    +RoomResponse+'}}}}');
  AssertEquals('Operation with only a text/plain body is skipped',0,Data.ServiceCount);
end;

procedure TTestPascalTypes.TestBinaryResponse;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices('{"openapi":"3.1.0","info":{"title":"t","version":"1"},"paths":{"/files/{fileId}":{'
    +'"get":{"operationId":"Download",'
    +'"parameters":[{"name":"fileId","in":"path","required":true,"schema":{"type":"string"}}],'
    +'"responses":{"200":{"description":"bytes","content":{"application/octet-stream":{"schema":{"type":"string","format":"binary"}}}}}}}}}');
  AssertEquals('Service count',1,Data.ServiceCount);
  lMethod:=Data.Services[0].Methods[0];
  AssertNotNull('Result type',lMethod.ResultDataType);
  AssertTrue('Binary result',lMethod.ResultDataType.BinaryData);
  AssertEquals('Result media type','application/octet-stream',lMethod.ResultDataType.ContentType);
  AssertEquals('Result Pascal type','TStream',lMethod.ResultDtoType);
end;

const
  SimpleArraysAPI =
    '{"openapi":"3.1.0","info":{"title":"t","version":"1"},'
   +'"components":{"schemas":{'
   +'"IdList":{"type":"array","items":{"type":"string","format":"uuid"}},'
   +'"IntList":{"type":"array","items":{"type":"integer"}},'
   +'"BigList":{"type":"array","items":{"type":"integer","format":"int64"}},'
   +'"NumList":{"type":"array","items":{"type":"number"}},'
   +'"FlagList":{"type":"array","items":{"type":"boolean"}},'
   +'"Holder":{"type":"object","properties":{"ids":{"$ref":"#/components/schemas/IdList"}}}}},'
   +'"paths":{"/ids":{"put":{"operationId":"SetIds",'
   +  '"requestBody":{"content":{"application/json":{"schema":{"$ref":"#/components/schemas/IdList"}}}},'
   +  '"responses":{"200":{"description":"ok","content":{"application/json":{"schema":{"$ref":"#/components/schemas/Holder"}}}}}}}}}';

procedure TTestPascalTypes.TestNamedSimpleArrayComponent;

  procedure AssertNamedArray(const aName, aElementName: string);

  var
    lType : TPascalTypeData;

  begin
    lType:=AssertPascalTypeData(aName,Data.FindApiType(aName),ptArray,aName,'T'+aName);
    AssertNotNull(aName+': have element type',lType.ElementTypeData);
    AssertEquals(aName+': element type',aElementName,lType.ElementTypeData.PascalName);
  end;

begin
  CreateServices(SimpleArraysAPI);
  AssertNamedArray('IdList','string');
  AssertNamedArray('IntList','integer');
  AssertNamedArray('BigList','int64');
  AssertNamedArray('NumList','double');
  AssertNamedArray('FlagList','boolean');
end;

procedure TTestPascalTypes.TestNamedSimpleArrayProperty;

var
  lProp : TPascalPropertyData;

begin
  CreateServices(SimpleArraysAPI);
  AssertProperty('ids',Data.FindApiType('Holder'),0,'ids','ids','TIdList',ptArray,Data.FindApiType('IdList'));
  lProp:=Data.FindApiType('Holder').Properties[0];
  AssertEquals('ids element type name','string',lProp.ElementTypeName);
  AssertEquals('ids element type',ptString,lProp.ElementType);
end;

procedure TTestPascalTypes.TestNamedSimpleArrayRequestBody;

var
  lMethod : TAPIServiceMethod;

begin
  CreateServices(SimpleArraysAPI);
  AssertEquals('Service count',1,Data.ServiceCount);
  lMethod:=Data.Services[0].Methods[0];
  AssertSame('Body type data',Data.FindApiType('IdList'),lMethod.RequestBodyDataType);
  AssertEquals('Body Pascal type','TIdList',lMethod.RequestBodyType);
end;

procedure TTestPascalTypes.TestNamedSimpleArrayDto;

var
  lGen : TDtoCodeGen;
  S : String;

begin
  CreateServices(SimpleArraysAPI);
  lGen:=TDtoCodeGen.Create(Nil);
  try
    lGen.WriteClassType:=True;
    lGen.OutputUnitName:='arrays.dto';
    lGen.Execute(Data);
    S:=lGen.Source.Text;
  finally
    lGen.Free;
  end;
  AssertTrue('string array type',Pos('TIdList = Array of string;',S)>0);
  AssertTrue('integer array type',Pos('TIntList = Array of integer;',S)>0);
  AssertTrue('int64 array type',Pos('TBigList = Array of int64;',S)>0);
  AssertTrue('number array type',Pos('TNumList = Array of double;',S)>0);
  AssertTrue('boolean array type',Pos('TFlagList = Array of boolean;',S)>0);
  AssertTrue('property of the named array type',Pos('ids : TIdList;',S)>0);
end;

procedure TTestPascalTypes.TestNamedSimpleArraySerializer;

var
  lGen : TSerializerCodeGen;
  S : String;

begin
  CreateServices(SimpleArraysAPI);
  lGen:=TSerializerCodeGen.Create(Nil);
  try
    lGen.WriteClassType:=True;
    lGen.OutputUnitName:='arrays.serializer';
    lGen.DataUnitName:='arrays.dto';
    lGen.Execute(Data);
    S:=lGen.Source.Text;
  finally
    lGen.Free;
  end;
  AssertTrue('helper for the body array',Pos('TIdListSerializer = type helper for TIdList',S)>0);
  AssertTrue('body array serialized',Pos('function TIdListSerializer.SerializeArray : TJSONArray;',S)>0);
  AssertTrue('array local of the deserializer',Pos('lArr : TJSONArray;',S)>0);
  AssertTrue('elements read as strings',Pos('Result.ids[i]:=lArr[i].Asstring;',S)>0);
end;

procedure TTestPascalTypes.LoadString(const aJSON : string);

var
  lReader : TOpenAPIReader;

begin
  lReader:=TOpenAPIReader.Create(Nil);
  try
    lReader.ReadFromString(API,aJSON);
  finally
    lReader.Free;
  end;
end;

procedure TTestPascalTypes.CreateServices(const aJSON : string);

begin
  LoadString(aJSON);
  Data.CreateDefaultTypeMaps;
  Data.CreateDefaultAPITypeMaps(False);
  Data.CreateServiceDefs;
end;

procedure TTestPascalTypes.Load(const aFileName : string);

var
  lReader : TOpenAPIReader;

begin
  lReader:=TOpenAPIReader.Create(Nil);
  try
    lReader.ReadFromFile(API,'data'+PathDelim+aFileName+'.json');
  finally
    lReader.Free;
  end;
end;

initialization
  RegisterTest(TTestPascalTypes);
end.

