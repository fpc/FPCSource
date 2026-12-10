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
    function Serializer(aDelphi: Boolean): string;
    function Deserializer(const aSource, aTypeName: string): string;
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
    procedure TestAbsentObjectMemberStaysNil;
    procedure TestObjectLocalDeclared;
    procedure TestNoObjectLocalWithoutObjectMember;
    procedure TestNilObjectMemberNotSerialized;
    procedure TestDelphiAbsentObjectMemberStaysNil;
  end;

implementation

uses fpopenapi.reader;

const
  ChatAPI =
    '{"openapi":"3.1.0","info":{"title":"t","version":"1"},'
   +'"components":{"schemas":{'
   +'"FileInfo":{"type":"object","properties":{'
   +  '"name":{"type":"string"},'
   +  '"sizeBytes":{"type":"integer","format":"int64"},'
   +  '"chunks":{"type":"array","items":{"type":"integer","format":"int64"}},'
   +  '"count":{"type":"integer","format":"int32"},'
   +  '"ratio":{"type":"number","format":"double"}}},'
   +'"ChatMessage":{"type":"object","properties":{'
   +  '"body":{"type":"string"},'
   +  '"attachment":{"$ref":"#/components/schemas/FileInfo"}}}}},'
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
    lReader.ReadFromString(FAPI,ChatAPI);
  finally
    lReader.Free;
  end;
  FAPIData:=TAPIData.Create(FAPI);
  FAPIData.CreateDefaultTypeMaps;
  FAPIData.CreateDefaultAPITypeMaps(False);
end;

procedure TTestSerializerCodegen.TearDown;
begin
  FreeAndNil(FAPIData);
  FreeAndNil(FAPI);
  inherited TearDown;
end;

function TTestSerializerCodegen.Serializer(aDelphi: Boolean): string;

var
  lGen : TSerializerCodeGen;

begin
  lGen:=TSerializerCodeGen.Create(Nil);
  try
    lGen.DelphiCode:=aDelphi;
    lGen.WriteClassType:=True;
    lGen.OutputUnitName:='chat.serializer';
    lGen.DataUnitName:='chat.dto';
    lGen.Execute(FAPIData);
    Result:=lGen.Source.Text;
  finally
    lGen.Free;
  end;
end;

function TTestSerializerCodegen.Deserializer(const aSource, aTypeName: string): string;

var
  P : Integer;

begin
  P:=Pos('class function T'+aTypeName+'Serializer.Deserialize(aJSON : TJSONObject)',aSource);
  AssertTrue('Deserializer of '+aTypeName+' implemented',P>0);
  Result:=Copy(aSource,P,MaxInt);
  P:=Pos(sLineBreak+'end;',Result);
  Result:=Copy(Result,1,P);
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
  S:=Serializer(False);
  AssertContains('int64 member read with an Int64 default','aJSON.Get(''sizeBytes'',Int64(0));',S);
  AssertNotContains('int64 member not read with an Integer default','aJSON.Get(''sizeBytes'',0)',S);
end;

procedure TTestSerializerCodegen.TestInt64MemberWrite;

var
  S : string;

begin
  S:=Serializer(False);
  AssertContains('int64 member written as is','Result.Add(''sizeBytes'',sizeBytes);',S);
end;

procedure TTestSerializerCodegen.TestInt64ArrayRead;

var
  S : string;

begin
  S:=Serializer(False);
  AssertContains('int64 array elements read as Int64','lArr[i].AsInt64;',S);
end;

procedure TTestSerializerCodegen.TestIntegerMemberRead;

var
  S : string;

begin
  S:=Serializer(False);
  AssertContains('int32 member read with an Integer default','aJSON.Get(''count'',0);',S);
end;

procedure TTestSerializerCodegen.TestFloatMemberRead;

var
  S : string;

begin
  S:=Serializer(False);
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

procedure TTestSerializerCodegen.TestAbsentObjectMemberStaysNil;

var
  S : string;

begin
  S:=Deserializer(Serializer(False),'ChatMessage');
  AssertContains('member looked up','lObj:=aJSON.Get(''attachment'',TJSONObject(Nil));',S);
  AssertContains('member checked','if Assigned(lObj) then',S);
  AssertContains('member deserialized when present','Result.attachment:=TFileInfo.Deserialize(lObj);',S);
  AssertNotContains('no instance for an absent member','TFileInfo.Deserialize(aJSON.Get(',S);
end;

procedure TTestSerializerCodegen.TestObjectLocalDeclared;
begin
  AssertContains('object local','lObj : TJSONObject;',Deserializer(Serializer(False),'ChatMessage'));
end;

procedure TTestSerializerCodegen.TestNoObjectLocalWithoutObjectMember;
begin
  AssertNotContains('no object local','lObj',Deserializer(Serializer(False),'FileInfo'));
end;

procedure TTestSerializerCodegen.TestNilObjectMemberNotSerialized;
begin
  AssertContains('nil member skipped','if Assigned(attachment) then',Serializer(False));
end;

procedure TTestSerializerCodegen.TestDelphiAbsentObjectMemberStaysNil;

var
  S : string;

begin
  S:=Deserializer(Serializer(True),'ChatMessage');
  AssertContains('member looked up','lObj:=aJSON.GetValue<TJSONObject>(''attachment'',Nil);',S);
  AssertContains('member deserialized when present','Result.attachment:=TFileInfo.Deserialize(lObj);',S);
end;

initialization
  RegisterTest(TTestSerializerCodegen);
end.
