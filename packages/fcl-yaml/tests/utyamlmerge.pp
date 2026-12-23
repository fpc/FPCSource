{
    This file is part of the Free Component Library
    Copyright (c) 2026 by the Free Pascal development team

    YAML tests: merge keys (<<), a YAML 1.1 extension.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit utyamlmerge;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson,
  fpyaml.types, fpyaml.data, fpyaml.parser, fpyaml.writer, fpyaml.json;

type

  { TTestYAMLMerge }

  TTestYAMLMerge = class(TTestCase)
  private
    FStream : TYAMLStream;
    procedure ParseMerge(const aYAML : String);
    function Root : TYAMLMapping;
    function Str(aMap : TYAMLData; const aKey : String) : String;
    procedure AssertMergeError(const aMsg,aYAML : String);
    function ToJSON(const aYAML : String; aOptions : TYAMLParserOptions) : String;
    procedure AssertSame(const aMsg,aYAML : String);
  protected
    procedure TearDown; override;
  published
    procedure TestSpecExample;
    procedure TestExplicitKeyWins;
    procedure TestExplicitKeyWinsBefore;
    procedure TestSequenceOrder;
    procedure TestInlineAndFlow;
    procedure TestNested;
    procedure TestInvalidValue;
    procedure TestInvalidSequenceItem;
    procedure TestDuplicateMergeKey;
    procedure TestQuotedAndTaggedKeys;
    procedure TestMergeTag;
    procedure TestOffByDefault;
    procedure TestJSON;
    procedure TestRoundTrip;
    procedure TestRoundTripFlow;
    procedure TestRoundTripEdited;
    procedure TestRoundTripAnchorEdited;
    procedure TestCloneKeepsMerge;
  end;

implementation

const
  // The example of https://yaml.org/type/merge.html
  SpecBase =
    '- &CENTER { x: 1, y: 2 }'#10 +
    '- &LEFT { x: 0, y: 2 }'#10 +
    '- &BIG { r: 10 }'#10 +
    '- &SMALL { r: 1 }'#10;

procedure TTestYAMLMerge.TearDown;
begin
  FreeAndNil(FStream);
end;

procedure TTestYAMLMerge.ParseMerge(const aYAML: String);
begin
  FreeAndNil(FStream);
  FStream:=YAMLFromString(aYAML,[ypoMergeKeys]);
end;

function TTestYAMLMerge.Root: TYAMLMapping;
begin
  Result:=FStream.Document[0][0] as TYAMLMapping;
end;

function TTestYAMLMerge.Str(aMap: TYAMLData; const aKey: String): String;

var
  lData : TYAMLData;

begin
  lData:=(aMap as TYAMLMapping).Find(aKey);
  if lData=Nil then
    Result:='<missing>'
  else
    Result:=lData.AsString;
end;

procedure TTestYAMLMerge.AssertMergeError(const aMsg, aYAML: String);

var
  lOK : Boolean;

begin
  lOK:=False;
  try
    ParseMerge(aYAML);
  except
    on E : EYAMLParser do
      lOK:=True;
  end;
  AssertTrue(aMsg,lOK);
end;

function TTestYAMLMerge.ToJSON(const aYAML: String; aOptions: TYAMLParserOptions): String;

var
  lStream : TYAMLStream;
  lJSON : TJSONData;

begin
  lStream:=YAMLFromString(aYAML,aOptions);
  try
    lJSON:=YamlToJSON(lStream);
    try
      Result:=lJSON.FormatJSON([foSingleLineArray,foSingleLineObject,foSkipWhiteSpace]);
    finally
      lJSON.Free;
    end;
  finally
    lStream.Free;
  end;
end;

procedure TTestYAMLMerge.AssertSame(const aMsg, aYAML: String);
begin
  ParseMerge(aYAML);
  AssertEquals(aMsg,aYAML,YAMLToString(FStream));
end;

procedure TTestYAMLMerge.TestSpecExample;

var
  lItems,lMap : TYAMLData;
  I : Integer;

begin
  // The four mappings of the example are all equal
  ParseMerge(
    SpecBase +
    '- # Explicit keys'#10 +
    '  x: 1'#10 +
    '  y: 2'#10 +
    '  r: 10'#10 +
    '  label: center/big'#10 +
    '- # Merge one map'#10 +
    '  << : *CENTER'#10 +
    '  r: 10'#10 +
    '  label: center/big'#10 +
    '- # Merge multiple maps'#10 +
    '  << : [ *CENTER, *BIG ]'#10 +
    '  label: center/big'#10 +
    '- # Override'#10 +
    '  << : [ *BIG, *LEFT, *SMALL ]'#10 +
    '  x: 1'#10 +
    '  label: center/big'#10);
  lItems:=FStream.Document[0][0];
  AssertEquals('count',8,lItems.Count);
  For I:=4 to 7 do
    begin
    lMap:=lItems[I];
    AssertEquals('x '+IntToStr(I),'1',Str(lMap,'x'));
    AssertEquals('y '+IntToStr(I),'2',Str(lMap,'y'));
    AssertEquals('r '+IntToStr(I),'10',Str(lMap,'r'));
    AssertEquals('label '+IntToStr(I),'center/big',Str(lMap,'label'));
    end;
  AssertEquals('merged pairs','center/big',Str(lItems[7],'label'));
  AssertEquals('pairs of the last one',5,lItems[7].Count);
end;

procedure TTestYAMLMerge.TestExplicitKeyWins;
begin
  ParseMerge('base: &b {a: 1, b: 2}'#10'm:'#10'  <<: *b'#10'  a: 10'#10);
  AssertEquals('a','10',Str(Root.Find('m'),'a'));
  AssertEquals('b','2',Str(Root.Find('m'),'b'));
  AssertEquals('count',3,Root.Find('m').Count);
end;

procedure TTestYAMLMerge.TestExplicitKeyWinsBefore;
begin
  // The explicit key wins also when it comes before the merge key
  ParseMerge('base: &b {a: 1, b: 2}'#10'm:'#10'  a: 10'#10'  <<: *b'#10);
  AssertEquals('a','10',Str(Root.Find('m'),'a'));
  AssertEquals('b','2',Str(Root.Find('m'),'b'));
  AssertEquals('count',3,Root.Find('m').Count);
end;

procedure TTestYAMLMerge.TestSequenceOrder;
begin
  ParseMerge('a: &a {k: first, x: 1}'#10'b: &b {k: second, y: 2}'#10'm: {<<: [*a, *b]}'#10);
  AssertEquals('earlier wins','first',Str(Root.Find('m'),'k'));
  AssertEquals('x','1',Str(Root.Find('m'),'x'));
  AssertEquals('y','2',Str(Root.Find('m'),'y'));
end;

procedure TTestYAMLMerge.TestInlineAndFlow;
begin
  ParseMerge('m:'#10'  <<: {a: 1}'#10'  b: 2'#10'f: {<<: {c: 3}, d: 4}'#10);
  AssertEquals('block a','1',Str(Root.Find('m'),'a'));
  AssertEquals('block b','2',Str(Root.Find('m'),'b'));
  AssertEquals('flow c','3',Str(Root.Find('f'),'c'));
  AssertEquals('flow d','4',Str(Root.Find('f'),'d'));
end;

procedure TTestYAMLMerge.TestNested;
begin
  // The merged mapping has a merge key itself
  ParseMerge('a: &a {x: 1}'#10'b: &b'#10'  <<: *a'#10'  y: 2'#10'c:'#10'  <<: *b'#10'  z: 3'#10);
  AssertEquals('x','1',Str(Root.Find('c'),'x'));
  AssertEquals('y','2',Str(Root.Find('c'),'y'));
  AssertEquals('z','3',Str(Root.Find('c'),'z'));
  // << pair, x, y and z. The << pair of b is not merged as a key.
  AssertEquals('count',4,Root.Find('c').Count);
end;

procedure TTestYAMLMerge.TestInvalidValue;
begin
  AssertMergeError('scalar','a: 1'#10'<<: foo'#10);
  AssertMergeError('null','<<:'#10'a: 1'#10);
  AssertMergeError('number','<<: 1'#10);
end;

procedure TTestYAMLMerge.TestInvalidSequenceItem;
begin
  AssertMergeError('scalar in sequence','a: &a {x: 1}'#10'<<: [*a, foo]'#10);
  AssertMergeError('sequence in sequence','a: &a {x: 1}'#10'<<: [[*a]]'#10);
end;

procedure TTestYAMLMerge.TestDuplicateMergeKey;
begin
  AssertMergeError('two','a: &a {x: 1}'#10'<<: *a'#10'<<: *a'#10);
end;

procedure TTestYAMLMerge.TestQuotedAndTaggedKeys;
begin
  // Only a plain << is a merge key
  ParseMerge('a: &a {x: 1}'#10'"<<": *a'#10);
  AssertEquals('double quoted',2,Root.Count);
  ParseMerge('a: &a {x: 1}'#10'''<<'': *a'#10);
  AssertEquals('single quoted',2,Root.Count);
  ParseMerge('a: &a {x: 1}'#10'!!str <<: *a'#10);
  AssertEquals('tagged',2,Root.Count);
  // not even looked at: the value does not have to be a mapping
  ParseMerge('"<<": 1'#10);
  AssertEquals('quoted, scalar value','1',Str(Root,'<<'));
end;

procedure TTestYAMLMerge.TestMergeTag;
begin
  ParseMerge('a: &a {x: 1}'#10'!!merge <<: *a'#10);
  AssertEquals('x','1',Str(Root,'x'));
end;

procedure TTestYAMLMerge.TestOffByDefault;
begin
  FreeAndNil(FStream);
  FStream:=YAMLFromString('a: &a {x: 1}'#10'<<: *a'#10);
  AssertEquals('count',2,Root.Count);
  AssertTrue('a mapping',Root.Find('<<') is TYAMLMapping);
  AssertTrue('no merge key',not Root.IsMergeKey[1]);
  // and an invalid value is not an error
  FreeAndNil(FStream);
  FStream:=YAMLFromString('<<: foo'#10);
  AssertEquals('scalar','foo',Str(Root,'<<'));
end;

procedure TTestYAMLMerge.TestJSON;

const
  Src = 'a: &a {x: 1, y: 2}'#10'm:'#10'  <<: *a'#10'  y: 3'#10;

begin
  AssertEquals('merged','{"a":{"x":1,"y":2},"m":{"x":1,"y":3}}',ToJSON(Src,[ypoMergeKeys]));
  AssertEquals('not merged','{"a":{"x":1,"y":2},"m":{"<<":{"x":1,"y":2},"y":3}}',ToJSON(Src,[]));
end;

procedure TTestYAMLMerge.TestRoundTrip;
begin
  AssertSame('one',
    'base: &b'#10'  a: 1'#10'  b: 2'#10'm:'#10'  <<: *b'#10'  c: 3'#10);
  AssertSame('sequence',
    'a: &a {x: 1}'#10'b: &b {y: 2}'#10'm:'#10'  <<: [*a, *b]'#10'  z: 3'#10);
  AssertSame('comments',
    'base: &b'#10'  a: 1'#10'm:'#10'  # merge'#10'  <<: *b # base'#10'  c: 3'#10);
  // Parse the output again: the same data
  ParseMerge('base: &b'#10'  a: 1'#10'm:'#10'  <<: *b'#10'  c: 3'#10);
  AssertEquals('count',3,Root.Find('m').Count);
  ParseMerge(YAMLToString(FStream));
  AssertEquals('count after',3,Root.Find('m').Count);
  AssertEquals('a after','1',Str(Root.Find('m'),'a'));
end;

procedure TTestYAMLMerge.TestRoundTripFlow;
begin
  AssertSame('flow','a: &a {x: 1}'#10'm: {<<: *a, y: 2}'#10);
end;

procedure TTestYAMLMerge.TestRoundTripEdited;

var
  lM : TYAMLMapping;
  lOut : String;

begin
  // A merged value that was changed is written as a key of its own
  ParseMerge('base: &b'#10'  a: 1'#10'  b: 2'#10'm:'#10'  <<: *b'#10'  c: 3'#10);
  lM:=Root.Find('m') as TYAMLMapping;
  (lM.Find('a') as TYAMLScalar).Value:='9';
  lOut:=YAMLToString(FStream);
  AssertEquals('written','base: &b'#10'  a: 1'#10'  b: 2'#10'm:'#10'  <<: *b'#10'  a: 9'#10'  c: 3'#10,lOut);
  // and reads back the same
  ParseMerge(lOut);
  AssertEquals('a','9',Str(Root.Find('m'),'a'));
  AssertEquals('b','2',Str(Root.Find('m'),'b'));
end;

procedure TTestYAMLMerge.TestRoundTripAnchorEdited;

var
  lOut : String;

begin
  // The merge source changed: the merged pair is no longer what the source says, so it is written out
  ParseMerge('base: &b'#10'  a: 1'#10'm:'#10'  <<: *b'#10);
  (Root.Find('m') as TYAMLMapping).Delete('a');
  lOut:=YAMLToString(FStream);
  ParseMerge(lOut);
  // a is merged in again, as the file says
  AssertEquals('a','1',Str(Root.Find('m'),'a'));
end;

procedure TTestYAMLMerge.TestCloneKeepsMerge;

var
  lClone : TYAMLData;

begin
  // An alias of a mapping with a merge key: its merge key must still not be merged as an ordinary key
  ParseMerge('a: &a {x: 1}'#10'b: &b'#10'  <<: *a'#10'  y: 2'#10'c:'#10'  <<: *b'#10);
  AssertEquals('count',3,Root.Find('c').Count);
  lClone:=Root.Find('b').Clone;
  try
    AssertTrue('cloned flag',(lClone as TYAMLMapping).IsMergeKey[0]);
    AssertTrue('cloned merged',(lClone as TYAMLMapping).Merged[1]);
  finally
    lClone.Free;
  end;
end;

initialization
  RegisterTest(TTestYAMLMerge);
end.
