unit utOpenApiSerializerCodegen;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson,
  fpopenapi.objects, fpopenapi.pascaltypes, fpopenapi.generators;

Type

  { TTestSerializerCodegen }

  TTestSerializerCodegen = Class(TTestCase)
  private
    FAPI: TOpenAPI;
    FAPIData: TAPIData;
    function Serializer: string;
    procedure AssertContains(const Msg, aExpected, aSource: string);
    procedure AssertNotContains(const Msg, aUnexpected, aSource: string);
  Public
    procedure Setup; override;
    procedure TearDown; override;
  Published
    procedure TestInt64MemberRead;
    procedure TestInt64MemberWrite;
    procedure TestInt64ArrayRead;
    procedure TestIntegerMemberRead;
    procedure TestFloatMemberRead;
    procedure TestInt64DefaultReadsLargeValue;
  end;

implementation

uses fpopenapi.reader;

const
  FilesAPI =
    '{"openapi":"3.1.0","info":{"title":"t","version":"1"},'
   +'"components":{"schemas":{'
   +'"FileInfo":{"type":"object","properties":{'
   +  '"sizeBytes":{"type":"integer","format":"int64"},'
   +  '"chunks":{"type":"array","items":{"type":"integer","format":"int64"}},'
   +  '"count":{"type":"integer","format":"int32"},'
   +  '"ratio":{"type":"number","format":"double"}}}}},'
   +'"paths":{}}';

{ TTestSerializerCodegen }

procedure TTestSerializerCodegen.Setup;

var
  lReader : TOpenAPIReader;

begin
  inherited Setup;
  FAPI:=TOpenAPI.Create;
  lReader:=TOpenAPIReader.Create(Nil);
  try
    lReader.ReadFromString(FAPI,FilesAPI);
  finally
    lReader.Free;
  end;
  FAPIData:=TAPIData.Create(FAPI);
end;

procedure TTestSerializerCodegen.TearDown;
begin
  FreeAndNil(FAPIData);
  FreeAndNil(FAPI);
  inherited TearDown;
end;

function TTestSerializerCodegen.Serializer: string;

var
  lGen : TSerializerCodeGen;

begin
  FAPIData.CreateDefaultTypeMaps;
  FAPIData.CreateDefaultAPITypeMaps(False);
  lGen:=TSerializerCodeGen.Create(Nil);
  try
    lGen.OutputUnitName:='files.serializer';
    lGen.DataUnitName:='files.dto';
    lGen.Execute(FAPIData);
    Result:=lGen.Source.Text;
  finally
    lGen.Free;
  end;
end;

procedure TTestSerializerCodegen.AssertContains(const Msg, aExpected, aSource: string);
begin
  if Pos(aExpected,aSource)=0 then
    Fail(Msg+': "'+aExpected+'" not found in:'+sLineBreak+aSource);
end;

procedure TTestSerializerCodegen.AssertNotContains(const Msg, aUnexpected, aSource: string);
begin
  if Pos(aUnexpected,aSource)<>0 then
    Fail(Msg+': "'+aUnexpected+'" found in:'+sLineBreak+aSource);
end;

procedure TTestSerializerCodegen.TestInt64MemberRead;

var
  S : string;

begin
  S:=Serializer;
  AssertContains('int64 member read with an Int64 default','aJSON.Get(''sizeBytes'',Int64(0));',S);
  AssertNotContains('int64 member not read with an Integer default','aJSON.Get(''sizeBytes'',0)',S);
end;

procedure TTestSerializerCodegen.TestInt64MemberWrite;

var
  S : string;

begin
  S:=Serializer;
  AssertContains('int64 member written as is','Result.Add(''sizeBytes'',sizeBytes);',S);
end;

procedure TTestSerializerCodegen.TestInt64ArrayRead;

var
  S : string;

begin
  S:=Serializer;
  AssertContains('int64 array elements read as Int64','lArr[i].AsInt64;',S);
end;

procedure TTestSerializerCodegen.TestIntegerMemberRead;

var
  S : string;

begin
  S:=Serializer;
  AssertContains('int32 member read with an Integer default','aJSON.Get(''count'',0);',S);
end;

procedure TTestSerializerCodegen.TestFloatMemberRead;

var
  S : string;

begin
  S:=Serializer;
  AssertContains('double member read with a float default','aJSON.Get(''ratio'',0.0);',S);
end;

procedure TTestSerializerCodegen.TestInt64DefaultReadsLargeValue;

var
  lJSON : TJSONObject;

begin
  lJSON:=GetJSON('{"sizeBytes":5000000000}') as TJSONObject;
  try
    AssertEquals('Int64 default keeps a value above 2^31',Int64(5000000000),lJSON.Get('sizeBytes',Int64(0)));
  finally
    lJSON.Free;
  end;
end;

initialization
  RegisterTest(TTestSerializerCodegen);
end.
