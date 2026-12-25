{
    This file is part of the Free Component Library
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    YAML events, core schema, writer and round-trip unit tests

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit utyamlwriter;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, fpcunit, testregistry, fpjson, jsonparser,
  fpyaml.types, fpyaml.scanner, fpyaml.events, fpyaml.data, fpyaml.parser, fpyaml.writer, fpyaml.json;

type

  { TTestYAMLEvents }

  TTestYAMLEvents = class(TTestCase)
  protected
    FFlowDocuments : Boolean;
    function Events(const aYAML : String) : String;
    procedure AssertError(const aYAML : String);
  published
    procedure TestEmptyStream;
    procedure TestScalar;
    procedure TestMapping;
    procedure TestFlow;
    procedure TestAnchorAliasTag;
    procedure TestTagDirective;
    procedure TestExplicitDocument;
    procedure TestBareDocumentAfterEnd;
    procedure TestFlowDocumentsByNewline;
    procedure TestSurrogatePair;
    procedure TestEmptyKeyAndValue;
    procedure TestMultiLineFlowKey;
    procedure TestAdjacentValue;
    procedure TestPlainWithColon;
    procedure TestErrors;
  end;

  { TTestYAMLSchema }

  TTestYAMLSchema = class(TTestCase)
  private
    procedure AssertType(const aValue : String; aType : TYAMLTagType);
  published
    procedure TestNull;
    procedure TestBool;
    procedure TestInt;
    procedure TestFloat;
    procedure TestString;
    procedure TestConversions;
    procedure TestParserResolves;
    procedure TestEmptyDocumentOption;
    procedure TestTimestampOption;
    procedure TestJSON;
  end;

  { TTestYAMLWriter }

  TTestYAMLWriter = class(TTestCase)
  private
    FData : TYAMLData;
  protected
    procedure TearDown; override;
    procedure AssertYAML(const aMsg : String; const aExpected : array of string; aOptions : TYAMLWriterOptions = []);
    procedure AssertScalarText(const aExpected,aValue : String);
  published
    procedure TestScalars;
    procedure TestStringQuoting;
    procedure TestMapping;
    procedure TestSequence;
    procedure TestNested;
    procedure TestFlowStyle;
    procedure TestEmptyCollections;
    procedure TestLiteral;
    procedure TestMultiLineString;
    procedure TestAnchorAlias;
    procedure TestTags;
    procedure TestComplexKey;
    procedure TestComments;
    procedure TestDocuments;
    procedure TestIndent;
    procedure TestFromJSON;
  end;

  { TTestYAMLRoundTrip }

  TTestYAMLRoundTrip = class(TTestCase)
  protected
    procedure AssertRoundTrip(const aLines : array of string);
    procedure AssertRoundTrip(const aLines,aExpected : array of string);
  published
    procedure TestSimple;
    procedure TestComments;
    procedure TestBlankLines;
    procedure TestInlineCommentColumns;
    procedure TestIndentation;
    procedure TestIndentlessSequence;
    procedure TestBlockScalars;
    procedure TestFoldedScalar;
    procedure TestQuotedScalars;
    procedure TestAnchorsAndAliases;
    procedure TestTags;
    procedure TestFlowCollections;
    procedure TestFlowWithComments;
    procedure TestDocuments;
    procedure TestDirectives;
    procedure TestVersion13;
    procedure TestCommentOnly;
    procedure TestExplicitKey;
    procedure TestNestedSequences;
    procedure TestModify;
    procedure TestAddComments;
    procedure TestSkipComments;
    procedure TestNormalize;
  end;

  { TTestYAMLReviewFixes }

  TTestYAMLReviewFixes = class(TTestCase)
  protected
    procedure AssertRewriteKeepsEvents(const aYAML : String);
  published
    procedure TestScalarValueTag;
    procedure TestPropsBeforeIndentlessSequence;
    procedure TestInvalidAnchor;
    procedure TestVerbatimTagEscaped;
    procedure TestTagDirectivePrefixEncoded;
    procedure TestExplicitKeyEmptyValueThenEmptyKey;
    procedure TestJSONSpecialFloats;
    procedure TestJSONDuplicateKey;
    procedure TestJSONNullKey;
    procedure TestIntegerOutOfRange;
    procedure TestDocumentIndex;
    procedure TestFloatSpecialValues;
  end;

implementation

function Lines(const aLines : array of string) : String;

var
  S : String;

begin
  Result:='';
  For S in aLines do
    Result:=Result+S+#10;
end;

{ TTestYAMLEvents }

function TTestYAMLEvents.Events(const aYAML: String): String;

var
  S : TStringStream;
  P : TYAMLEventParser;
  E : TYAMLEvent;

begin
  Result:='';
  S:=TStringStream.Create(aYAML);
  try
    P:=TYAMLEventParser.Create(S);
    try
      P.FlowDocumentsByNewline:=FFlowDocuments;
      Repeat
        E:=P.Next;
        if Result<>'' then
          Result:=Result+'|';
        Result:=Result+E.ToString;
      until E.EventType=yeStreamEnd;
    finally
      P.Free;
    end;
  finally
    S.Free;
  end;
end;

procedure TTestYAMLEvents.AssertError(const aYAML: String);

var
  lRaised : Boolean;

begin
  lRaised:=False;
  try
    Events(aYAML);
  except
    on E : EYAML do
      lRaised:=True;
  end;
  AssertTrue('Invalid YAML must raise an EYAML exception: '+aYAML,lRaised);
end;

procedure TTestYAMLEvents.TestEmptyStream;
begin
  AssertEquals('+STR|-STR',Events(''));
  AssertEquals('+STR|-STR',Events('# only a comment'#10));
end;

procedure TTestYAMLEvents.TestScalar;
begin
  AssertEquals('+STR|+DOC|=VAL :a b|-DOC|-STR',Events('a'#10' b'#10));
  AssertEquals('+STR|+DOC|=VAL "a\tb|-DOC|-STR',Events('"a\tb"'));
  AssertEquals('+STR|+DOC|=VAL ''it''s|-DOC|-STR',Events('''it''''s'''));
  AssertEquals('+STR|+DOC|=VAL |a\nb\n|-DOC|-STR',Events('|'#10' a'#10' b'#10));
  AssertEquals('+STR|+DOC|=VAL >a b\n|-DOC|-STR',Events('>'#10' a'#10' b'#10));
end;

procedure TTestYAMLEvents.TestMapping;
begin
  AssertEquals('+STR|+DOC|+MAP|=VAL :a|=VAL :1|=VAL :b|+SEQ|=VAL :x|=VAL :y|-SEQ|-MAP|-DOC|-STR',
               Events('a: 1'#10'b:'#10'- x'#10'- y'#10));
end;

procedure TTestYAMLEvents.TestFlow;
begin
  AssertEquals('+STR|+DOC|+SEQ []|=VAL :a|+MAP {}|=VAL :b|=VAL :c|-MAP|+MAP {}|=VAL :d|=VAL :e|-MAP|-SEQ|-DOC|-STR',
               Events('[a, {b: c}, d: e]'));
end;

procedure TTestYAMLEvents.TestAnchorAliasTag;
begin
  AssertEquals('+STR|+DOC|+SEQ|=VAL &x <tag:yaml.org,2002:str> :a|=ALI *x|=VAL <!local> :b|=VAL <tag:example.com,2000:x> :c|=VAL <!> :d|-SEQ|-DOC|-STR',
               Events('- &x !!str a'#10'- *x'#10'- !local b'#10'- !<tag:example.com,2000:x> c'#10'- ! d'#10));
end;

procedure TTestYAMLEvents.TestTagDirective;
begin
  AssertEquals('+STR|+DOC ---|=VAL <tag:example.com,2000:app/foo> :bar|-DOC|-STR',
               Events('%TAG !e! tag:example.com,2000:app/'#10'--- !e!foo bar'#10));
  // Tag handle must be declared
  AssertError('--- !e!foo bar'#10);
end;

procedure TTestYAMLEvents.TestExplicitDocument;
begin
  AssertEquals('+STR|+DOC ---|=VAL :a|-DOC ...|+DOC ---|=VAL :|-DOC|-STR',Events('--- a'#10'...'#10'---'#10));
end;

procedure TTestYAMLEvents.TestBareDocumentAfterEnd;
begin
  AssertEquals('+STR|+DOC|=VAL :a|-DOC ...|+DOC|=VAL :b|-DOC|-STR',Events('a'#10'...'#10'b'#10));
end;

procedure TTestYAMLEvents.TestFlowDocumentsByNewline;

const
  Three = '+STR|+DOC|+MAP {}|=VAL "first|=VAL "doc|-MAP|-DOC|+DOC|+SEQ []|=VAL :second|=VAL :doc|-SEQ|-DOC'+
          '|+DOC|+MAP {}|=VAL :third|=VAL :|-MAP|-DOC|-STR';

var
  lStream : TYAMLStream;

begin
  // Not YAML 1.2: an error unless asked for.
  AssertError('{ "first": "doc" }'#10'[ second, doc ]');
  FFlowDocuments:=True;
  AssertEquals('JSON lines',Three,Events('{ "first": "doc" }'#10'[ second, doc ]'#10'{ third }'#10));
  AssertEquals('Multi-line, comments',Three,
               Events('{'#10'  "first": "doc"'#10'}'#10#10'# this is fine'#10'[ second,'#10'  doc ]'#10'{ third }'));
  AssertEquals('After marker','+STR|+DOC ---|+SEQ []|=VAL :a|-SEQ|-DOC|+DOC|+SEQ []|=VAL :b|-SEQ|-DOC|-STR',
               Events('--- [a]'#10'[b]'));
  // Same line, or not a flow collection: still an error.
  AssertError('[ not ] { fine }');
  AssertError('[a]'#10'b');
  AssertError('"a"'#10'[b]');
  AssertError('a: [b]'#10'[c]');
  // Parser option
  lStream:=YAMLFromString('{"a": 1}'#10'{"a": 2}'#10,[ypoFlowDocumentsByNewline]);
  try
    AssertEquals('Documents',2,lStream.DocumentCount);
    AssertEquals('Value',2,(lStream.Documents[1][0] as TYAMLMapping).Find('a').AsInteger);
    AssertEquals('Written with markers','{"a": 1}'#10'--- {"a": 2}'#10,YAMLToString(lStream));
  finally
    lStream.Free;
  end;
end;

procedure TTestYAMLEvents.TestSurrogatePair;
// As written by JSON encoders for characters outside the BMP.
begin
  AssertEquals('+STR|+DOC|=VAL "'#$F0#$9F#$98#$80'!|-DOC|-STR',Events('"\'+'ud83d\'+'ude00!"'));
  AssertEquals('+STR|+DOC|=VAL "'#$F0#$9F#$98#$80'|-DOC|-STR',Events('"\U0001F600"'));
end;

procedure TTestYAMLEvents.TestEmptyKeyAndValue;
begin
  AssertEquals('+STR|+DOC|+MAP|=VAL :|=VAL :a|=VAL :b|=VAL :|-MAP|-DOC|-STR',Events(': a'#10'b:'#10));
  AssertEquals('+STR|+DOC|+MAP {}|=VAL :|=VAL :a|=VAL :b|=VAL :|-MAP|-DOC|-STR',Events('{: a, b}'));
end;

procedure TTestYAMLEvents.TestMultiLineFlowKey;
begin
  // In a flow mapping, key and value indicator can be on different lines
  AssertEquals('+STR|+DOC|+MAP {}|=VAL "a|=VAL :b|-MAP|-DOC|-STR',Events('{"a"'#10': b}'));
  // In a block mapping, they cannot.
  AssertError('"a'#10'  b": c');
end;

procedure TTestYAMLEvents.TestAdjacentValue;
begin
  // JSON compatibility
  AssertEquals('+STR|+DOC|+MAP {}|=VAL "a|=VAL :1|=VAL "b|+SEQ []|=VAL :2|-SEQ|-MAP|-DOC|-STR',Events('{"a":1,"b":[2]}'));
end;

procedure TTestYAMLEvents.TestPlainWithColon;
begin
  AssertEquals('+STR|+DOC|+MAP|=VAL :a:b|=VAL :http://x.y/z|-MAP|-DOC|-STR',Events('a:b: http://x.y/z'));
  AssertEquals('+STR|+DOC|+SEQ []|=VAL :a:b|=VAL :-c|=VAL :?d|-SEQ|-DOC|-STR',Events('[a:b, -c, ?d]'));
end;

procedure TTestYAMLEvents.TestErrors;
begin
  AssertError('a: b: c');
  AssertError('[a, b');
  AssertError('{a: b');
  AssertError('a: [b,'#10'c]');
  AssertError('a:'#10#9'b: c');
  AssertError('key: - a');
  AssertError('"abc');
  AssertError('a: 1'#10'b');
  AssertError('%YAML 1.2'#10'a: b');
  AssertError('%YAML 1.2'#10'%YAML 1.2'#10'--- a');
  AssertError('%YAML 2.0'#10'--- a');
  AssertError('a: *unknown ]');
  AssertError('[a,,b]');
  AssertError('a: "b" c');
  AssertError('- a'#10'b: c');
  AssertError('a: |0'#10' b');
  AssertError('&a &b c');
  AssertError('--- a: b');
  AssertError('a'#10'---'#10'b'#10'... x');
  // Lone UTF-16 surrogates
  AssertError('"\ud83d"');
  AssertError('"\ude00\ud83d"');
  AssertError('"\ud83dA"');
  // Verbatim tags: must be a local tag or a URI
  AssertError('!<!> a');
  AssertError('!<$:?> a');
  AssertError('!<nouri> a');
end;

{ TTestYAMLSchema }

procedure TTestYAMLSchema.AssertType(const aValue: String; aType: TYAMLTagType);
begin
  AssertEquals('Type of "'+aValue+'"',YAMLTagNames[aType],YAMLTagNames[YAMLCoreScalarType(aValue)]);
end;

procedure TTestYAMLSchema.TestNull;
begin
  AssertType('',yttNull);
  AssertType('~',yttNull);
  AssertType('null',yttNull);
  AssertType('Null',yttNull);
  AssertType('NULL',yttNull);
  AssertType('nULL',yttString);
end;

procedure TTestYAMLSchema.TestBool;
begin
  AssertType('true',yttBoolean);
  AssertType('True',yttBoolean);
  AssertType('TRUE',yttBoolean);
  AssertType('false',yttBoolean);
  AssertType('False',yttBoolean);
  AssertType('FALSE',yttBoolean);
  // YAML 1.1 booleans are strings in YAML 1.2
  AssertType('yes',yttString);
  AssertType('no',yttString);
  AssertType('on',yttString);
  AssertType('y',yttString);
end;

procedure TTestYAMLSchema.TestInt;
begin
  AssertType('0',yttInteger);
  AssertType('123',yttInteger);
  AssertType('-123',yttInteger);
  AssertType('+123',yttInteger);
  AssertType('0o17',yttInteger);
  AssertType('0x1F',yttInteger);
  AssertType('0x1G',yttString);
  AssertType('0o8',yttString);
  AssertType('1_000',yttString);
  AssertType('-',yttString);
  AssertType('+',yttString);
end;

procedure TTestYAMLSchema.TestFloat;
begin
  AssertType('1.5',yttFloat);
  AssertType('-1.5',yttFloat);
  AssertType('.5',yttFloat);
  AssertType('5.',yttFloat);
  AssertType('1e3',yttFloat);
  AssertType('1.5E-3',yttFloat);
  AssertType('.inf',yttFloat);
  AssertType('-.Inf',yttFloat);
  AssertType('+.INF',yttFloat);
  AssertType('.nan',yttFloat);
  AssertType('.NaN',yttFloat);
  AssertType('.',yttString);
  AssertType('1e',yttString);
  AssertType('1.2.3',yttString);
  AssertType('--1',yttString);
  AssertType('.iNF',yttString);
end;

procedure TTestYAMLSchema.TestString;
begin
  AssertType('abc',yttString);
  AssertType('2001-01-01',yttString);
  AssertType('12:30',yttString);
  AssertType('truex',yttString);
end;

procedure TTestYAMLSchema.TestConversions;

var
  S : TYAMLScalar;

begin
  S:=TYAMLScalar.Create('0x1F',yttInteger);
  try
    AssertEquals('Hex',31,S.AsInteger);
    S.Value:='0o17';
    AssertEquals('Octal',15,S.AsInt64);
    S.Value:='+12';
    AssertEquals('Plus',12,S.AsInteger);
    S.Value:='.5';
    AssertEquals('Float',0.5,S.AsDouble,1E-9);
    S.Value:='-.inf';
    AssertTrue('Negative infinity',S.AsDouble<-1E300);
    S.Value:='TRUE';
    AssertTrue('Boolean',S.AsBoolean);
  finally
    S.Free;
  end;
end;

procedure TTestYAMLSchema.TestParserResolves;

var
  Y : TYAMLStream;
  M : TYAMLMapping;

  procedure AssertTag(const aKey : String; aType : TYAMLTagType);
  begin
    AssertNotNull('Have '+aKey,M.Find(aKey));
    AssertEquals('Tag of '+aKey,YAMLTagNames[aType],M.Find(aKey).Tag);
  end;

begin
  Y:=YAMLFromString(Lines(['a: 1','b: 1.5','c: true','d: ~','e: text','f: "1"','g: ''true''','h: |','  1','i: !!str 1','j: 0x10','k:']));
  try
    M:=Y.Documents[0][0] as TYAMLMapping;
    AssertTag('a',yttInteger);
    AssertTag('b',yttFloat);
    AssertTag('c',yttBoolean);
    AssertTag('d',yttNull);
    AssertTag('e',yttString);
    // Only plain scalars are resolved
    AssertTag('f',yttString);
    AssertTag('g',yttString);
    AssertTag('h',yttString);
    AssertTag('i',yttString);
    AssertTrue('Explicit tag',M.Find('i').TagExplicit);
    AssertFalse('Implicit tag',M.Find('a').TagExplicit);
    AssertTag('j',yttInteger);
    AssertEquals('Hex value',16,M.Find('j').AsInteger);
    AssertTag('k',yttNull);
    AssertTrue('Null',M.Find('k').IsNull);
    AssertTrue('Null',M.Find('d').IsNull);
    AssertNull('Not found',M.Find('z'));
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLSchema.TestEmptyDocumentOption;

var
  Y : TYAMLStream;

begin
  Y:=YAMLFromString('---'#10);
  try
    AssertEquals('No value',0,Y.Documents[0].Count);
  finally
    Y.Free;
  end;
  Y:=YAMLFromString('---'#10,[ypoEmptyDocumentIsNull]);
  try
    AssertEquals('Null value',1,Y.Documents[0].Count);
    AssertEquals('Null',YAMLTagNames[yttNull],Y.Documents[0][0].Tag);
  finally
    Y.Free;
  end;
  // An explicit null is a value
  Y:=YAMLFromString('--- ~'#10);
  try
    AssertEquals('Explicit null',1,Y.Documents[0].Count);
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLSchema.TestTimestampOption;

var
  Y : TYAMLStream;

begin
  Y:=YAMLFromString('2001-12-14',[ypoNoTimestamps]);
  try
    AssertEquals('Core schema: string',YAMLTagNames[yttString],Y.Documents[0][0].Tag);
  finally
    Y.Free;
  end;
  Y:=YAMLFromString('2001-12-14');
  try
    AssertEquals('Timestamp',YAMLTagNames[yttTimeStamp],Y.Documents[0][0].Tag);
    // Is written back as it was read
    AssertEquals('Text','2001-12-14'#10,YAMLToString(Y));
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLSchema.TestJSON;

var
  Y : TYAMLStream;
  J : TJSONData;

begin
  J:=Nil;
  Y:=YAMLFromString(Lines(['a: 0x10','b: [1.5, true, ~, "2"]','c: {d: -5}']));
  try
    J:=YamlToJSON(Y);
    AssertEquals('JSON','{"a":16,"b":[1.5,true,null,"2"],"c":{"d":-5}}',
                 StringReplace(StringReplace(J.FormatJSON([foSingleLineArray,foSingleLineObject,foSkipWhiteSpace]),'1.5000000000000000E+000','1.5',[]),' ','',[rfReplaceAll]));
  finally
    J.Free;
    Y.Free;
  end;
end;

{ TTestYAMLWriter }

procedure TTestYAMLWriter.TearDown;
begin
  FreeAndNil(FData);
  inherited TearDown;
end;

procedure TTestYAMLWriter.AssertYAML(const aMsg: String; const aExpected: array of string; aOptions: TYAMLWriterOptions);

var
  lText : String;
  Y : TYAMLStream;

begin
  lText:=YAMLToString(FData,aOptions);
  AssertEquals(aMsg,Lines(aExpected),lText);
  // The result must be valid YAML
  Y:=YAMLFromString(lText);
  Y.Free;
end;

procedure TTestYAMLWriter.AssertScalarText(const aExpected, aValue: String);

var
  S : TYAMLScalar;
  Y : TYAMLStream;
  lText : String;

begin
  S:=TYAMLScalar.Create(aValue);
  try
    lText:=YAMLToString(S);
    AssertEquals('Text for <'+aValue+'>',aExpected+#10,lText);
  finally
    S.Free;
  end;
  // Must read back as the same string
  Y:=YAMLFromString(lText);
  try
    AssertEquals('Value read back',aValue,Y.Documents[0][0].AsString);
    AssertEquals('Is a string',YAMLTagNames[yttString],Y.Documents[0][0].Tag);
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLWriter.TestScalars;

var
  M : TYAMLMapping;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  M.Add('str','text');
  M.Add('int',12);
  M.Add('int64',Int64(1234567890123));
  M.Add('float',1.5);
  M.Add('bool',True);
  M.Add('nothing',TYAMLScalar.Create(yskPlain));
  AssertYAML('Scalars',['str: text','int: 12','int64: 1234567890123','float: 1.5','bool: true','nothing:']);
end;

procedure TTestYAMLWriter.TestStringQuoting;
begin
  AssertScalarText('plain text','plain text');
  AssertScalarText('with:colon','with:colon');
  AssertScalarText('with#hash','with#hash');
  AssertScalarText('http://example.com/a?b=c','http://example.com/a?b=c');
  // Strings that would be read as another type
  AssertScalarText('''123''','123');
  AssertScalarText('''1.5''','1.5');
  AssertScalarText('''true''','true');
  AssertScalarText('''null''','null');
  AssertScalarText('''~''','~');
  AssertScalarText('''''','');
  AssertScalarText('''0x1F''','0x1F');
  // Not special in YAML 1.2
  AssertScalarText('yes','yes');
  // Indicators
  AssertScalarText('''key: value''','key: value');
  AssertScalarText('''text #comment''','text #comment');
  AssertScalarText('''- item''','- item');
  AssertScalarText('-item','-item');
  AssertScalarText('''[a]''','[a]');
  AssertScalarText('''{a}''','{a}');
  AssertScalarText('''&a''','&a');
  AssertScalarText('''*a''','*a');
  AssertScalarText('''!a''','!a');
  AssertScalarText('''%a''','%a');
  AssertScalarText('''@a''','@a');
  AssertScalarText('''|''','|');
  AssertScalarText('''>''','>');
  AssertScalarText('''---''','---');
  AssertScalarText('''...''','...');
  AssertScalarText('''a:''','a:');
  AssertScalarText(''' leading''',' leading');
  AssertScalarText('''trailing ''','trailing ');
  AssertScalarText('"it''s: here"','it''s: here');
  AssertScalarText('it''s','it''s');
  AssertScalarText('''"quoted"''','"quoted"');
  // Escapes
  AssertScalarText('"bell\a"','bell'#7);
  AssertScalarText('"cr\r"','cr'#13);
  AssertScalarText('"nul\0"','nul'#0);
  AssertScalarText('"\e[0m"',#27'[0m');
  AssertScalarText('"\x01"',#1);
  AssertScalarText('"back\\slash\a"','back\slash'#7);
  // Unicode is written as-is
  AssertScalarText('caf'#$C3#$A9,'caf'#$C3#$A9);
  AssertScalarText('"\N"',#$C2#$85);
  AssertScalarText('"\L\P"',#$E2#$80#$A8#$E2#$80#$A9);
  AssertScalarText('"\'+'uFEFF"',#$EF#$BB#$BF);
end;

procedure TTestYAMLWriter.TestMapping;

var
  M : TYAMLMapping;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  M.Add('one','1');
  M.Add('two words','b');
  M.Add('true','c');
  M.Add('','d');
  AssertYAML('Mapping',['one: ''1''','two words: b','''true'': c',''''': d']);
end;

procedure TTestYAMLWriter.TestSequence;

var
  S : TYAMLSequence;

begin
  S:=TYAMLSequence.Create;
  FData:=S;
  S.Add('a');
  S.Add(1);
  S.Add(True);
  S.Add(TYAMLScalar.Create(yskPlain));
  S.Add('last');
  AssertYAML('Sequence',['- a','- 1','- true','-','- last']);
end;

procedure TTestYAMLWriter.TestNested;

var
  M,M2 : TYAMLMapping;
  S,S2 : TYAMLSequence;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  M2:=TYAMLMapping.Create;
  M.Add('map',M2);
  M2.Add('a',1);
  S:=TYAMLSequence.Create;
  M2.Add('list',S);
  S.Add('x');
  M2:=TYAMLMapping.Create;
  S.Add(M2);
  M2.Add('k1','v1');
  M2.Add('k2','v2');
  S2:=TYAMLSequence.Create;
  S.Add(S2);
  S2.Add('n1');
  S2.Add('n2');
  M.Add('end','z');
  AssertYAML('Nested',['map:',
                       '  a: 1',
                       '  list:',
                       '    - x',
                       '    - k1: v1',
                       '      k2: v2',
                       '    - - n1',
                       '      - n2',
                       'end: z']);
  AssertYAML('Nested, indentless sequences',
                      ['map:',
                       '  a: 1',
                       '  list:',
                       '  - x',
                       '  - k1: v1',
                       '    k2: v2',
                       '  - - n1',
                       '    - n2',
                       'end: z'],[ywoIndentlessSequences]);
end;

procedure TTestYAMLWriter.TestFlowStyle;

var
  M,M2 : TYAMLMapping;
  S : TYAMLSequence;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  S:=TYAMLSequence.Create;
  S.Kind:=yckFlow;
  M.Add('list',S);
  S.Add('a');
  S.Add('b, c');
  S.Add(1);
  S.Add(TYAMLScalar.Create(yskPlain));
  M2:=TYAMLMapping.Create;
  M2.Kind:=yckFlow;
  M.Add('map',M2);
  M2.Add('x','1');
  M2.Add('y',TYAMLScalar.Create(yskPlain));
  // Nested collections in a flow collection are always written in flow style
  S:=TYAMLSequence.Create;
  M2.Add('z',S);
  S.Add('[n]');
  AssertYAML('Flow',['list: [a, ''b, c'', 1, null]','map: {x: ''1'', y, z: [''[n]'']}']);
end;

procedure TTestYAMLWriter.TestEmptyCollections;

var
  M : TYAMLMapping;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  M.Add('list',TYAMLSequence.Create);
  M.Add('map',TYAMLMapping.Create);
  AssertYAML('Empty',['list: []','map: {}']);
end;

procedure TTestYAMLWriter.TestLiteral;

var
  M : TYAMLMapping;
  S : TYAMLSequence;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  M.Add('clip',TYAMLScalar.Create('line 1'#10'line 2'#10,yttString,yskLiteral));
  M.Add('strip',TYAMLScalar.Create('line 1'#10'line 2',yttString,yskLiteral));
  M.Add('keep',TYAMLScalar.Create('line 1'#10#10,yttString,yskLiteral));
  M.Add('indented',TYAMLScalar.Create('  two spaces'#10'none'#10,yttString,yskLiteral));
  S:=TYAMLSequence.Create;
  M.Add('list',S);
  S.Add(TYAMLScalar.Create('in list'#10,yttString,yskLiteral));
  // Cannot be written as literal: control character
  M.Add('special',TYAMLScalar.Create('a'#7#10,yttString,yskLiteral));
  AssertYAML('Literal',['clip: |',
                        '  line 1',
                        '  line 2',
                        'strip: |-',
                        '  line 1',
                        '  line 2',
                        'keep: |+',
                        '  line 1',
                        '',
                        'indented: |2',
                        '    two spaces',
                        '  none',
                        'list:',
                        '  - |',
                        '    in list',
                        'special: "a\a\n"']);
end;

procedure TTestYAMLWriter.TestMultiLineString;

var
  M : TYAMLMapping;
  Y : TYAMLStream;

begin
  // A string with line breaks is written as a literal scalar.
  M:=TYAMLMapping.Create;
  FData:=M;
  M.Add('text','first'#10'second'#10);
  M.Add('trailing space','first '#10'second');
  AssertYAML('Multiline',['text: |','  first','  second','trailing space: |-','  first ','  second']);
  Y:=YAMLFromString(YAMLToString(FData));
  try
    AssertEquals('Read back','first '#10'second',(Y.Documents[0][0] as TYAMLMapping).Find('trailing space').AsString);
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLWriter.TestAnchorAlias;

var
  M,M2 : TYAMLMapping;
  A : TYAMLData;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  M2:=TYAMLMapping.Create;
  M2.Anchor:='base';
  M2.Add('a',1);
  M.Add('first',M2);
  A:=M2.Clone;
  A.AliasOf:='base';
  M.Add('second',A);
  A:=TYAMLScalar.Create('text');
  A.Anchor:='s';
  M.Add('third',A);
  A:=A.Clone;
  A.AliasOf:='s';
  M.Add('fourth',A);
  // A changed copy is no longer an alias.
  A:=M2.Clone;
  A.AliasOf:='base';
  TYAMLMapping(A).Add('b',2);
  M.Add('fifth',A);
  AssertYAML('Alias',['first: &base',
                      '  a: 1',
                      'second: *base',
                      'third: &s text',
                      'fourth: *s',
                      'fifth:',
                      '  a: 1',
                      '  b: 2']);
end;

procedure TTestYAMLWriter.TestTags;

var
  M : TYAMLMapping;
  S : TYAMLScalar;
  L : TYAMLSequence;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  S:=TYAMLScalar.Create('12');
  S.TagExplicit:=True;
  M.Add('explicit',S);
  S:=TYAMLScalar.Create('x');
  S.Tag:='!local';
  M.Add('local',S);
  S:=TYAMLScalar.Create('x');
  S.Tag:='tag:example.com,2000:type';
  M.Add('global',S);
  // Type that does not match the value: tag is needed.
  M.Add('float',TYAMLScalar.Create('1',yttFloat));
  M.Add('quoted int',TYAMLScalar.Create(1,yskDouble));
  L:=TYAMLSequence.Create;
  L.Tag:='!set';
  L.Add('a');
  M.Add('list',L);
  L:=TYAMLSequence.Create;
  L.Tag:='tag:yaml.org,2002:omap';
  L.Kind:=yckFlow;
  M.Add('omap',L);
  AssertYAML('Tags',['explicit: !!str 12',
                     'local: !local x',
                     'global: !<tag:example.com,2000:type> x',
                     'float: !!float 1',
                     'quoted int: !!int "1"',
                     'list: !set',
                     '  - a',
                     'omap: !!omap []']);
end;

procedure TTestYAMLWriter.TestComplexKey;

var
  M : TYAMLMapping;
  S : TYAMLSequence;
  K : TYAMLMapping;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  S:=TYAMLSequence.Create;
  S.Kind:=yckFlow;
  S.Add('a');
  S.Add('b');
  M.Add(S,TYAMLScalar.Create('flow key'));
  K:=TYAMLMapping.Create;
  K.Add('x',1);
  M.Add(K,TYAMLScalar.Create('block key'));
  M.Add(TYAMLScalar.Create('multi'#10'line'#10,yttString,yskLiteral),TYAMLScalar.Create('literal key'));
  M.Add(TYAMLScalar.Create(yskPlain),TYAMLScalar.Create('null key'));
  AssertYAML('Complex keys',['[a, b]: flow key',
                             '? x: 1',
                             ': block key',
                             '? |',
                             '  multi',
                             '  line',
                             ': literal key',
                             ': null key']);
end;

procedure TTestYAMLWriter.TestComments;

var
  M,M2 : TYAMLMapping;
  S : TYAMLSequence;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  M.Comments.Before.Add('File header');
  M.Comments.Before.Add('');
  M.Add('a',1).Comments.Inline:='first';
  M.Key[0].Comments.Before.Add('# About a');
  S:=TYAMLSequence.Create;
  M.Add('list',S);
  M.Key[1].Comments.Before.Add('');
  M.Key[1].Comments.Before.Add('The list');
  M.Key[1].Comments.Inline:='on key';
  S.Add('x').Comments.Before.Add('item comment');
  S.Add('y').Comments.Inline:='# y';
  S.Comments.After.Add('end of list');
  M2:=TYAMLMapping.Create;
  M.Add('map',M2);
  M2.Comments.Inline:='on map';
  M2.Add('k','v');
  M.Comments.After.Add('The end');
  AssertYAML('Comments',['# File header',
                         '',
                         '# About a',
                         'a: 1 # first',
                         '',
                         '# The list',
                         'list: # on key',
                         '  # item comment',
                         '  - x',
                         '  - y # y',
                         '  # end of list',
                         'map: # on map',
                         '  k: v',
                         '# The end']);
  AssertYAML('No comments',['a: 1',
                         'list:',
                         '  - x',
                         '  - y',
                         'map:',
                         '  k: v'],[ywoSkipComments]);
end;

procedure TTestYAMLWriter.TestDocuments;

var
  Y : TYAMLStream;
  D : TYAMLDocument;

begin
  Y:=TYAMLStream.Create;
  FData:=Y;
  D:=TYAMLDocument.Create;
  D.Add(TYAMLScalar.Create('one'));
  Y.Add(D);
  D:=TYAMLDocument.Create;
  D.Version:=TYAMLVersion.Create(1,2);
  D.Add(TYAMLMapping.Create);
  TYAMLMapping(D[0]).Add('a','b');
  Y.Add(D);
  D:=TYAMLDocument.Create;
  Y.Add(D);
  AssertYAML('Documents',['one','...','%YAML 1.2','---','a: b','---']);
  AssertYAML('Documents, explicit',['--- one','...','%YAML 1.2','---','a: b','...','---','...'],
             [ywoExplicitDocumentStart,ywoExplicitDocumentEnd]);
end;

procedure TTestYAMLWriter.TestIndent;

var
  M,M2 : TYAMLMapping;
  S : TYAMLSequence;

begin
  M:=TYAMLMapping.Create;
  FData:=M;
  M2:=TYAMLMapping.Create;
  M.Add('map',M2);
  S:=TYAMLSequence.Create;
  M2.Add('list',S);
  S.Add('x');
  M2:=TYAMLMapping.Create;
  S.Add(M2);
  M2.Add('a','1');
  M2.Add('b',TYAMLScalar.Create('text'#10,yttString,yskLiteral));
  AssertEquals('Indent 4',Lines(['map:',
                                 '    list:',
                                 '        - x',
                                 '        -   a: ''1''',
                                 '            b: |',
                                 '                text']),YAMLToString(FData,[],4));
end;

procedure TTestYAMLWriter.TestFromJSON;

var
  J : TJSONData;

begin
  J:=GetJSON('{"a":[1,2.5,"3",true,null],"b":{"c":"d e","f":[]},"g":"line1\nline2\n"}');
  try
    FData:=JSONToYAML(J);
  finally
    J.Free;
  end;
  AssertYAML('From JSON',['a:',
                          '  - 1',
                          '  - 2.5',
                          '  - ''3''',
                          '  - true',
                          '  - null',
                          'b:',
                          '  c: d e',
                          '  f: []',
                          'g: |',
                          '  line1',
                          '  line2']);
end;

{ TTestYAMLRoundTrip }

procedure TTestYAMLRoundTrip.AssertRoundTrip(const aLines: array of string);
begin
  AssertRoundTrip(aLines,aLines);
end;

procedure TTestYAMLRoundTrip.AssertRoundTrip(const aLines, aExpected: array of string);

var
  Y : TYAMLStream;
  lText : String;

begin
  Y:=YAMLFromString(Lines(aLines));
  try
    lText:=YAMLToString(Y);
  finally
    Y.Free;
  end;
  AssertEquals('Round trip',Lines(aExpected),lText);
  // Writing the result again must not change anything
  Y:=YAMLFromString(lText);
  try
    AssertEquals('Stable',lText,YAMLToString(Y));
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLRoundTrip.TestSimple;
begin
  AssertRoundTrip(['name: fp-yaml',
                   'version: 1.0',
                   'tags: [a, b]',
                   'nested:',
                   '  list:',
                   '    - one',
                   '    - two',
                   '  empty:',
                   '  null: ~']);
end;

procedure TTestYAMLRoundTrip.TestComments;
begin
  AssertRoundTrip(['# Header comment',
                   '# second line',
                   'name: test # inline comment',
                   '# before version',
                   'version: 1',
                   'list: # on the key',
                   '  # before first item',
                   '  - a # after a',
                   '  # between',
                   '  - b',
                   '  # after last item',
                   'map:',
                   '  # in map',
                   '  key: value',
                   '  other: # comment on nested key',
                   '    deep: 1 # deep comment',
                   '    # deep trailer',
                   '  # map trailer',
                   '# before last',
                   'last: x',
                   '# The end']);
end;

procedure TTestYAMLRoundTrip.TestBlankLines;
begin
  AssertRoundTrip(['',
                   '# Section 1',
                   '',
                   'a: 1',
                   '',
                   '',
                   '# Section 2',
                   'b:',
                   '  - x',
                   '',
                   '  - y',
                   '',
                   'c:',
                   '',
                   '  d: 1',
                   '',
                   '  e: 2',
                   '',
                   '# End',
                   '']);
end;

procedure TTestYAMLRoundTrip.TestInlineCommentColumns;
begin
  AssertRoundTrip(['short: 1           # one',
                   'much_longer_key: 2 # two',
                   'list:',
                   '  - a              # item a',
                   '  - bbb            # item b',
                   'text: "quoted"     # three',
                   'flow: [1, 2]       # four']);
end;

procedure TTestYAMLRoundTrip.TestIndentation;
begin
  AssertRoundTrip(['four:',
                   '    a: 1',
                   '    b:',
                   '        c: 2',
                   '        d:',
                   '            - x',
                   '            -   y: 1',
                   '                z: 2',
                   'two:',
                   '  e: 3',
                   'three:',
                   '   - f',
                   '   - g']);
end;

procedure TTestYAMLRoundTrip.TestIndentlessSequence;
begin
  AssertRoundTrip(['steps:',
                   '- name: one',
                   '  run: a',
                   '- name: two',
                   '  with:',
                   '  - x',
                   '  - y',
                   'indented:',
                   '  - z']);
end;

procedure TTestYAMLRoundTrip.TestBlockScalars;
begin
  AssertRoundTrip(['script: |',
                   '  echo "one"',
                   '  echo "two"',
                   '',
                   'strip: |-',
                   '  no newline at end',
                   'keep: |+',
                   '  keep trailing',
                   '',
                   '',
                   'indented: |2',
                   '    starts with spaces',
                   '  normal',
                   'comment: | # literal with comment',
                   '  text # not a comment',
                   'list:',
                   '  - |',
                   '    in a list',
                   '    with: colon',
                   'empty: |',
                   'four: |',
                   '    indented with four spaces',
                   'folded: >-',
                   '      six',
                   '      spaces',
                   'last: x']);
end;

procedure TTestYAMLRoundTrip.TestFoldedScalar;
begin
  AssertRoundTrip(['description: >',
                   '  This is a long text',
                   '  that is folded',
                   '  into one line.',
                   '',
                   '  Second paragraph',
                   '    with indented line',
                   '  and normal text.',
                   'strip: >-',
                   '  folded and',
                   '  stripped',
                   'next: 1']);
end;

procedure TTestYAMLRoundTrip.TestQuotedScalars;
begin
  AssertRoundTrip(['double: "text"',
                   'escapes: "tab\t nl\n uni\'+'u263A hex\x41 slash\/"',
                   'single: ''text''',
                   'quote: ''it''''s''',
                   'number: "123"',
                   'bool: ''true''',
                   'empty1: ""',
                   'empty2: ''''',
                   '"quoted key": 1',
                   '''single key'': 2',
                   'url: http://example.com:8080/path?x=1#frag',
                   'time: 12:30:45',
                   'date: 2001-12-14',
                   'hex: 0x1F',
                   'octal: 0o17',
                   'float: 1.50',
                   'tilde: ~',
                   'null: null']);
end;

procedure TTestYAMLRoundTrip.TestAnchorsAndAliases;
begin
  AssertRoundTrip(['defaults: &defaults',
                   '  adapter: postgres',
                   '  host: localhost',
                   'development:',
                   '  database: dev',
                   '  settings: *defaults',
                   'scalar: &s value',
                   'again: *s',
                   'list: &l',
                   '  - 1',
                   '  - 2',
                   'copy: *l',
                   'flow: &f [a, b]',
                   'flowcopy: *f',
                   '*s : alias as key']);
end;

procedure TTestYAMLRoundTrip.TestTags;
begin
  AssertRoundTrip(['string: !!str 123',
                   'float: !!float 1',
                   'local: !mytype value',
                   'verbatim: !<tag:example.com,2000:x> value',
                   'map: !!map',
                   '  a: 1',
                   'seq: !custom',
                   '  - 1',
                   'flow: !!set {a, b}',
                   'both: &anchor !tagged value',
                   'binary: !!binary |',
                   '  R0lGODlhDAAMAIQAAP',
                   'empty: !!null']);
end;

procedure TTestYAMLRoundTrip.TestFlowCollections;
begin
  AssertRoundTrip(['list: [a, b, c]',
                   'map: {a: 1, b: 2}',
                   'nested: [[1, 2], {x: y}, []]',
                   'empty list: []',
                   'empty map: {}',
                   'pairs: [a: 1, b: 2]',
                   'quoted: ["a, b", ''c'']']
                  ,
                  ['list: [a, b, c]',
                   'map: {a: 1, b: 2}',
                   'nested: [[1, 2], {x: y}, []]',
                   'empty list: []',
                   'empty map: {}',
                   'pairs: [{a: 1}, {b: 2}]',
                   'quoted: ["a, b", ''c'']']);
end;

procedure TTestYAMLRoundTrip.TestFlowWithComments;
begin
  AssertRoundTrip(['list: [',
                   '    a, # first',
                   '    # before b',
                   '    b',
                   '  ]',
                   'map: {',
                   '    x: 1, # x',
                   '    y: 2',
                   '    # end',
                   '  }',
                   'after: 1']);
end;

procedure TTestYAMLRoundTrip.TestDocuments;
begin
  AssertRoundTrip(['# First document',
                   '---',
                   'a: 1',
                   '---',
                   '# Second document',
                   'b: 2',
                   '...',
                   '--- text',
                   '--- |',
                   '  literal',
                   '---',
                   '- x']);
end;

procedure TTestYAMLRoundTrip.TestDirectives;
begin
  AssertRoundTrip(['%YAML 1.2',
                   '%TAG !e! tag:example.com,2000:app/',
                   '---',
                   'a: !e!foo bar',
                   'b: !!str 1',
                   '...',
                   '%TAG ! tag:example.org,2000:',
                   '---',
                   'c: !local x']);
end;

procedure TTestYAMLRoundTrip.TestVersion13;
// A higher minor version (the YAML 1.3 working draft) is accepted and kept.
begin
  AssertRoundTrip(['%YAML 1.3',
                   '---',
                   'a: !!str b',
                   'c: !local d']);
end;

procedure TTestYAMLRoundTrip.TestCommentOnly;
begin
  AssertRoundTrip(['# Just a comment','','# And another']);
end;

procedure TTestYAMLRoundTrip.TestExplicitKey;
begin
  AssertRoundTrip(['? [complex, key]',
                   ': value',
                   '? - block',
                   '  - key',
                   ': - block',
                   '  - value',
                   'simple: x'],
                  ['[complex, key]: value',
                   '? - block',
                   '  - key',
                   ': - block',
                   '  - value',
                   'simple: x']);
end;

procedure TTestYAMLRoundTrip.TestNestedSequences;
begin
  AssertRoundTrip(['- - a',
                   '  - b',
                   '- - - c',
                   '    - d',
                   '- key: value',
                   '  list:',
                   '    - x',
                   '-',
                   '- last']);
end;

procedure TTestYAMLRoundTrip.TestModify;

var
  Y : TYAMLStream;
  M,M2 : TYAMLMapping;
  S : TYAMLSequence;

begin
  Y:=YAMLFromString(Lines(['# Configuration',
                           'name: old   # the name',
                           '',
                           '# The servers',
                           'servers:',
                           '  - host: a.example.com # primary',
                           '    port: 80',
                           '  - host: b.example.com',
                           '    port: 8080',
                           '',
                           'options:',
                           '    debug: false',
                           '    text: "quoted"']));
  try
    M:=Y.Documents[0][0] as TYAMLMapping;
    // Change values
    (M.Find('name') as TYAMLScalar).Value:='new name';
    S:=M.Find('servers') as TYAMLSequence;
    ((S[0] as TYAMLMapping).Find('port') as TYAMLScalar).Value:='443';
    // Add item
    M2:=TYAMLMapping.Create;
    M2.Add('host','c.example.com');
    M2.Add('port',22);
    S.Add(M2);
    // Remove item
    S.Delete(1);
    // Add key
    M2:=M.Find('options') as TYAMLMapping;
    M2.Add('verbose',True);
    (M2.Find('text') as TYAMLScalar).Value:='changed: value';
    M.Add('added','yes');
    AssertEquals('Modified',Lines(['# Configuration',
                                   'name: new name # the name',
                                   '',
                                   '# The servers',
                                   'servers:',
                                   '  - host: a.example.com # primary',
                                   '    port: 443',
                                   '  - host: c.example.com',
                                   '    port: 22',
                                   '',
                                   'options:',
                                   '    debug: false',
                                   '    text: "changed: value"',
                                   '    verbose: true',
                                   'added: yes']),YAMLToString(Y));
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLRoundTrip.TestAddComments;

var
  Y : TYAMLStream;
  M : TYAMLMapping;

begin
  Y:=YAMLFromString(Lines(['a: 1','b: 2']));
  try
    M:=Y.Documents[0][0] as TYAMLMapping;
    M.Key[1].Comments.Before.Add('Comment for b');
    M[1].Comments.Inline:='inline';
    M[0].Comments.Inline:='# with hash';
    AssertEquals('Comments added',Lines(['a: 1 # with hash','# Comment for b','b: 2 # inline']),YAMLToString(Y));
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLRoundTrip.TestSkipComments;

var
  Y : TYAMLStream;

begin
  Y:=YAMLFromString(Lines(['# c','a: 1 # d','','b: 2']),[ypoSkipComments]);
  try
    AssertFalse('No comments',Y.Documents[0][0].HasComments);
    AssertEquals('No comments',Lines(['a: 1','b: 2']),YAMLToString(Y));
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLRoundTrip.TestNormalize;

var
  Y : TYAMLStream;

begin
  Y:=YAMLFromString(Lines(['a:',
                           '      b: "\x41"   # c',
                           '      l:',
                           '      - 1']));
  try
    AssertEquals('Normalized',Lines(['a:','  b: "A" # c','  l:','    - 1']),YAMLToString(Y,[ywoIgnoreSourceFormat]));
  finally
    Y.Free;
  end;
end;

{ TTestYAMLReviewFixes }

function EventDump(const aYAML : String) : String;

var
  S : TStringStream;
  P : TYAMLEventParser;
  E : TYAMLEvent;

begin
  Result:='';
  S:=TStringStream.Create(aYAML);
  try
    P:=TYAMLEventParser.Create(S);
    try
      Repeat
        E:=P.Next;
        if Result<>'' then
          Result:=Result+'|';
        Result:=Result+E.ToString;
      until E.EventType=yeStreamEnd;
    finally
      P.Free;
    end;
  finally
    S.Free;
  end;
end;

function RewriteYAML(const aYAML : String) : String;

var
  Y : TYAMLStream;

begin
  Y:=YAMLFromString(aYAML);
  try
    Result:=YAMLToString(Y);
  finally
    Y.Free;
  end;
end;

function JSONError(const aYAML : String) : String;
// Returns the EConvertError message or '' if conversion succeeded.

var
  Y : TYAMLStream;
  J : TJSONData;

begin
  Result:='';
  Y:=YAMLFromString(aYAML);
  try
    try
      J:=YamlToJSON(Y);
      J.Free;
    except
      on E : EConvertError do
        Result:=E.Message;
    end;
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLReviewFixes.AssertRewriteKeepsEvents(const aYAML : String);

var
  lOut : String;

begin
  lOut:=RewriteYAML(aYAML);
  AssertEquals('Events preserved for '+lOut,EventDump(aYAML),EventDump(lOut));
  AssertEquals('Stable',lOut,RewriteYAML(lOut));
end;

procedure TTestYAMLReviewFixes.TestScalarValueTag;

var
  Y : TYAMLStream;
  M : TYAMLMapping;

begin
  Y:=YAMLFromString(Lines(['port: 8080','flag: true','n: 5','s: ''abc''']));
  try
    M:=Y.Documents[0][0] as TYAMLMapping;
    (M.Find('port') as TYAMLScalar).Value:='auto';
    (M.Find('flag') as TYAMLScalar).Value:='maybe';
    (M.Find('n') as TYAMLScalar).Value:='9';
    (M.Find('s') as TYAMLScalar).Value:='123';
    AssertEquals('Tags follow value',Lines(['port: auto','flag: maybe','n: 9','s: ''123''']),YAMLToString(Y));
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLReviewFixes.TestPropsBeforeIndentlessSequence;
begin
  AssertRewriteKeepsEvents('seq:'#10#10' &anchor'#10'- a'#10'- b');
  AssertRewriteKeepsEvents('seq:'#10'# c'#10' !!seq'#10'- a');
end;

procedure TTestYAMLReviewFixes.TestInvalidAnchor;

var
  S : TYAMLScalar;
  lRaised : Boolean;

begin
  S:=TYAMLScalar.Create('value');
  try
    S.Anchor:='a b';
    lRaised:=False;
    try
      YAMLToString(S);
    except
      on EYAMLWriter do
        lRaised:=True;
    end;
    AssertTrue('Anchor with space rejected',lRaised);
    S.Anchor:='a,b';
    lRaised:=False;
    try
      YAMLToString(S);
    except
      on EYAMLWriter do
        lRaised:=True;
    end;
    AssertTrue('Anchor with comma rejected',lRaised);
    S.Anchor:='ok';
    AssertEquals('Valid anchor','&ok value'#10,YAMLToString(S));
  finally
    S.Free;
  end;
end;

procedure TTestYAMLReviewFixes.TestVerbatimTagEscaped;

var
  S : TYAMLScalar;
  Y : TYAMLStream;
  lText : String;

begin
  S:=TYAMLScalar.Create('value');
  try
    S.Tag:='tag:my tag>';
    S.TagExplicit:=True;
    lText:=YAMLToString(S);
    AssertEquals('Encoded','!<tag:my%20tag%3E> value'#10,lText);
    Y:=YAMLFromString(lText);
    try
      AssertEquals('Tag restored','tag:my tag>',Y.Documents[0][0].Tag);
    finally
      Y.Free;
    end;
  finally
    S.Free;
  end;
end;

procedure TTestYAMLReviewFixes.TestTagDirectivePrefixEncoded;

var
  lOut : String;
  Y : TYAMLStream;

begin
  lOut:=RewriteYAML('%TAG !e! tag:a%20b,2000:'#10'--- !e!x y');
  AssertTrue('Prefix encoded: '+lOut,Pos('%TAG !e! tag:a%20b,2000:',lOut)>0);
  AssertEquals('Stable',lOut,RewriteYAML(lOut));
  Y:=YAMLFromString(lOut);
  try
    AssertEquals('Tag','tag:a b,2000:x',Y.Documents[0][0].Tag);
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLReviewFixes.TestExplicitKeyEmptyValueThenEmptyKey;

var
  Y : TYAMLStream;
  lOut : String;

begin
  AssertRewriteKeepsEvents('? []: x'#10':'#10':'#10);
  lOut:=RewriteYAML('? []: x'#10':'#10':'#10);
  Y:=YAMLFromString(lOut);
  try
    AssertEquals('Pairs',2,(Y.Documents[0][0] as TYAMLMapping).Count);
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLReviewFixes.TestJSONSpecialFloats;
begin
  AssertTrue('.inf',JSONError('[.inf]')<>'');
  AssertTrue('-.inf',JSONError('[-.inf]')<>'');
  AssertTrue('.nan',JSONError('[.nan]')<>'');
  AssertEquals('Normal float','',JSONError('[1.5]'));
end;

procedure TTestYAMLReviewFixes.TestJSONDuplicateKey;
begin
  AssertTrue('Duplicate',Pos('a',JSONError('{a: 1, a: 2}'))>0);
  AssertEquals('Distinct','',JSONError('{a: 1, b: 2}'));
end;

procedure TTestYAMLReviewFixes.TestJSONNullKey;

var
  Y : TYAMLStream;
  J : TJSONData;

begin
  Y:=YAMLFromString('~: c'#10'x: d');
  try
    J:=YamlToJSON(Y,[yjoNullKeys]);
    try
      AssertEquals('Null key','c',(J as TJSONObject).Strings['null']);
    finally
      J.Free;
    end;
  finally
    Y.Free;
  end;
  // Without the option a null key is an error, as it always was
  AssertTrue('Null key is an error by default',JSONError('~: c'#10)<>'');
  AssertTrue('Sequence key still fails',JSONError('? [a]'#10': b')<>'');
end;

procedure TTestYAMLReviewFixes.TestIntegerOutOfRange;

var
  Y : TYAMLStream;
  lRaised : Boolean;
  J : TJSONData;

begin
  AssertTrue('hex',JSONError('[0xFFFFFFFFFFFFFFFF]')<>'');
  AssertTrue('octal',JSONError('[0o7777777777777777777777]')<>'');
  Y:=YAMLFromString('[12345678901234567890]');
  try
    J:=YamlToJSON(Y);
    try
      AssertTrue('Decimal becomes float',(J as TJSONArray)[0].JSONType=jtNumber);
    finally
      J.Free;
    end;
    lRaised:=False;
    try
      (Y.Documents[0][0] as TYAMLSequence)[0].AsInt64;
    except
      on EConvertError do
        lRaised:=True;
    end;
    AssertTrue('AsInt64 raises',lRaised);
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLReviewFixes.TestDocumentIndex;

var
  Y : TYAMLStream;
  lRaised : Boolean;

begin
  Y:=YAMLFromString('');
  try
    lRaised:=False;
    try
      Y.Document[0];
    except
      on EListError do
        lRaised:=True;
    end;
    AssertTrue('Empty stream',lRaised);
  finally
    Y.Free;
  end;
  Y:=YAMLFromString('a');
  try
    AssertNotNull(Y.Document[0]);
    lRaised:=False;
    try
      Y.Document[-1];
    except
      on EListError do
        lRaised:=True;
    end;
    AssertTrue('Negative',lRaised);
  finally
    Y.Free;
  end;
end;

procedure TTestYAMLReviewFixes.TestFloatSpecialValues;

var
  D : Double;
  S : TYAMLScalar;

begin
  D:=NaN;
  S:=TYAMLScalar.Create(D);
  try
    AssertEquals('.nan',S.Value);
  finally
    S.Free;
  end;
  D:=Infinity;
  S:=TYAMLScalar.Create(D);
  try
    AssertEquals('.inf',S.Value);
  finally
    S.Free;
  end;
  D:=-Infinity;
  S:=TYAMLScalar.Create(D);
  try
    AssertEquals('-.inf',S.Value);
  finally
    S.Free;
  end;
end;

initialization
  RegisterTests([TTestYAMLEvents,TTestYAMLSchema,TTestYAMLWriter,TTestYAMLRoundTrip,TTestYAMLReviewFixes]);
end.
