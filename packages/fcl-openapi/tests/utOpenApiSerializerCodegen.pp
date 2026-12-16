unit utOpenApiSerializerCodegen;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson,
  fpopenapi.objects, fpopenapi.pascaltypes, fpopenapi.generators;

Type

  { TTestSerializerCodegenBase }

  TTestSerializerCodegenBase = Class(TTestCase)
  private
    FAPI: TOpenAPI;
    FAPIData: TAPIData;
  protected
    function Spec: string; virtual; abstract;
    procedure PrepareData; virtual;
    function Generate(aDelphi, aTrackChanges: Boolean): string;
    function Deserializer(const aSource, aTypeName: string): string;
    function LineAfter(const aLine, aSource: string): string;
    procedure AssertContains(const Msg, aExpected, aSource: string);
    procedure AssertNotContains(const Msg, aUnexpected, aSource: string);
  Public
    procedure Setup; override;
    procedure TearDown; override;
  end;

  { TTestSerializerCodegen }

  TTestSerializerCodegen = Class(TTestSerializerCodegenBase)
  protected
    function Spec: string; override;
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

  { TTestSerializerTrackChanges }

  TTestSerializerTrackChanges = Class(TTestSerializerCodegenBase)
  protected
    function Spec: string; override;
    procedure PrepareData; override;
  Published
    procedure TestTrackChangesAssignsPresentMembers;
    procedure TestTrackChangesObjectMemberTestedOnce;
    procedure TestTrackChangesKeepsChangesAfterDeserialize;
    procedure TestTrackChangesDelphiPresence;
    procedure TestTrackChangesArrayAssignedWhenPresent;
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

  RoomAPI =
    '{"openapi":"3.1.0","info":{"title":"t","version":"1"},'
   +'"components":{"schemas":{'
   +'"Person":{"type":"object","properties":{"name":{"type":"string"}}},'
   +'"Room":{"type":"object","properties":{'
   +  '"title":{"type":"string"},'
   +  '"size":{"type":"integer"},'
   +  '"kind":{"type":"string","enum":["open","closed"]},'
   +  '"owner":{"$ref":"#/components/schemas/Person"},'
   +  '"tags":{"type":"array","items":{"type":"string"}}}}}},'
   +'"paths":{}}';

{ TTestSerializerCodegenBase }

procedure TTestSerializerCodegenBase.Setup;

var
  lReader : TOpenAPIReader;

begin
  inherited Setup;
  FAPI:=TOpenAPI.Create;
  lReader:=TOpenAPIReader.Create(Nil);
  try
    lReader.ReadFromString(FAPI,Spec);
  finally
    lReader.Free;
  end;
  FAPIData:=TAPIData.Create(FAPI);
  PrepareData;
end;


procedure TTestSerializerCodegenBase.TearDown;
begin
  FreeAndNil(FAPIData);
  FreeAndNil(FAPI);
  inherited TearDown;
end;


procedure TTestSerializerCodegenBase.PrepareData;
begin
  FAPIData.CreateDefaultTypeMaps;
  FAPIData.CreateDefaultAPITypeMaps(False);
end;


function TTestSerializerCodegenBase.Generate(aDelphi, aTrackChanges: Boolean): string;

var
  lGen : TSerializerCodeGen;

begin
  lGen:=TSerializerCodeGen.Create(Nil);
  try
    lGen.DelphiCode:=aDelphi;
    lGen.WriteClassType:=True;
    lGen.TrackChanges:=aTrackChanges;
    lGen.OutputUnitName:='test.serializer';
    lGen.DataUnitName:='test.dto';
    lGen.Execute(FAPIData);
    Result:=lGen.Source.Text;
  finally
    lGen.Free;
  end;
end;


function TTestSerializerCodegenBase.Deserializer(const aSource, aTypeName: string): string;

var
  P : Integer;

begin
  P:=Pos('class function T'+aTypeName+'Serializer.Deserialize(aJSON : TJSONObject)',aSource);
  AssertTrue('Deserializer of '+aTypeName+' implemented',P>0);
  Result:=Copy(aSource,P,MaxInt);
  P:=Pos(sLineBreak+'end;',Result);
  Result:=Copy(Result,1,P);
end;


function TTestSerializerCodegenBase.LineAfter(const aLine, aSource: string): string;

var
  P : Integer;

begin
  P:=Pos(aLine+sLineBreak,aSource);
  AssertTrue('Line "'+aLine+'" found',P>0);
  Result:=Copy(aSource,P+Length(aLine)+Length(sLineBreak),MaxInt);
  P:=Pos(sLineBreak,Result);
  if P>0 then
    Result:=Copy(Result,1,P-1);
  Result:=Trim(Result);
end;


procedure TTestSerializerCodegenBase.AssertContains(const Msg, aExpected, aSource: string);
begin
  if Pos(aExpected,aSource)=0 then
    Fail(Msg+': "'+aExpected+'" not found in:'+sLineBreak+aSource);
end;


procedure TTestSerializerCodegenBase.AssertNotContains(const Msg, aUnexpected, aSource: string);
begin
  if Pos(aUnexpected,aSource)<>0 then
    Fail(Msg+': "'+aUnexpected+'" found in:'+sLineBreak+aSource);
end;


{ TTestSerializerCodegen }

function TTestSerializerCodegen.Spec: string;
begin
  Result:=ChatAPI;
end;


procedure TTestSerializerCodegen.TestInt64MemberRead;

var
  S : string;

begin
  S:=Generate(False,False);
  AssertContains('int64 member read with an Int64 default','aJSON.Get(''sizeBytes'',Int64(0));',S);
  AssertNotContains('int64 member not read with an Integer default','aJSON.Get(''sizeBytes'',0)',S);
end;


procedure TTestSerializerCodegen.TestInt64MemberWrite;
begin
  AssertContains('int64 member written as is','Result.Add(''sizeBytes'',sizeBytes);',Generate(False,False));
end;


procedure TTestSerializerCodegen.TestInt64ArrayRead;
begin
  AssertContains('int64 array elements read as Int64','lArr[i].AsInt64;',Generate(False,False));
end;


procedure TTestSerializerCodegen.TestIntegerMemberRead;
begin
  AssertContains('int32 member read with an Integer default','aJSON.Get(''count'',0);',Generate(False,False));
end;


procedure TTestSerializerCodegen.TestFloatMemberRead;
begin
  AssertContains('double member read with a float default','aJSON.Get(''ratio'',0.0);',Generate(False,False));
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
  S:=Deserializer(Generate(False,False),'ChatMessage');
  AssertContains('member looked up','lObj:=aJSON.Get(''attachment'',TJSONObject(Nil));',S);
  AssertContains('member checked','if Assigned(lObj) then',S);
  AssertContains('member deserialized when present','Result.attachment:=TFileInfo.Deserialize(lObj);',S);
  AssertNotContains('no instance for an absent member','TFileInfo.Deserialize(aJSON.Get(',S);
end;


procedure TTestSerializerCodegen.TestObjectLocalDeclared;
begin
  AssertContains('object local','lObj : TJSONObject;',Deserializer(Generate(False,False),'ChatMessage'));
end;


procedure TTestSerializerCodegen.TestNoObjectLocalWithoutObjectMember;
begin
  AssertNotContains('no object local','lObj',Deserializer(Generate(False,False),'FileInfo'));
end;


procedure TTestSerializerCodegen.TestNilObjectMemberNotSerialized;
begin
  AssertContains('nil member skipped','if Assigned(attachment) then',Generate(False,False));
end;


procedure TTestSerializerCodegen.TestDelphiAbsentObjectMemberStaysNil;

var
  S : string;

begin
  S:=Deserializer(Generate(True,False),'ChatMessage');
  AssertContains('member looked up','lObj:=aJSON.GetValue<TJSONObject>(''attachment'',Nil);',S);
  AssertContains('member deserialized when present','Result.attachment:=TFileInfo.Deserialize(lObj);',S);
end;


{ TTestSerializerTrackChanges }

function TTestSerializerTrackChanges.Spec: string;
begin
  Result:=RoomAPI;
end;


procedure TTestSerializerTrackChanges.PrepareData;
begin
  FAPIData.UseEnums:=True;
  inherited PrepareData;
  FAPIData.CreateServiceDefs;
end;


procedure TTestSerializerTrackChanges.TestTrackChangesAssignsPresentMembers;

var
  S : string;

begin
  S:=Deserializer(Generate(False,True),'Room');
  AssertEquals('string assigned when present','Result.title:=aJSON.Get(''title'','''');',
    LineAfter('if Assigned(aJSON.Find(''title'')) then',S));
  AssertEquals('integer assigned when present','Result.size:=aJSON.Get(''size'',0);',
    LineAfter('if Assigned(aJSON.Find(''size'')) then',S));
  AssertEquals('enum block when present','begin',
    LineAfter('if Assigned(aJSON.Find(''kind'')) then',S));
end;


procedure TTestSerializerTrackChanges.TestTrackChangesObjectMemberTestedOnce;

var
  S : string;

begin
  S:=Deserializer(Generate(False,True),'Room');
  AssertEquals('object assigned when present','Result.owner:=TPerson.Deserialize(lObj);',
    LineAfter('if Assigned(lObj) then',S));
  AssertNotContains('object not tested twice','aJSON.Find(''owner'')',S);
end;


procedure TTestSerializerTrackChanges.TestTrackChangesKeepsChangesAfterDeserialize;
begin
  AssertNotContains('changes of the present members kept','ClearChanges',Generate(False,True));
end;


procedure TTestSerializerTrackChanges.TestTrackChangesDelphiPresence;
begin
  AssertContains('Delphi presence test',
    'if Assigned(aJSON.GetValue(''title'')) then',Deserializer(Generate(True,True),'Room'));
end;


procedure TTestSerializerTrackChanges.TestTrackChangesArrayAssignedWhenPresent;

var
  S : string;

begin
  S:=Deserializer(Generate(False,True),'Room');
  AssertContains('array read','lArr:=aJSON.Get(''tags'',TJSONArray(Nil));',S);
  AssertContains('array assigned when present','if Assigned(lArr) then',S);
  AssertNotContains('array not tested twice','aJSON.Find(''tags'')',S);
end;


initialization
  RegisterTests([TTestSerializerCodegen,TTestSerializerTrackChanges]);
end.
