{
    This file is part of the Free Component Library
    Copyright (c) 2026 by the Free Pascal development team

    YAML tests: JSONPath (RFC 9535) on YAML data. The RFC compliance suite is run by yamlpathsuite.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit utyamlpath;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  fpyaml.types, fpyaml.data, fpyaml.parser, fpyaml.writer, fpyaml.path, fpyaml.iregexp;

type

  { TTestYAMLPath }

  TTestYAMLPath = class(TTestCase)
  private
    FStream : TYAMLStream;
    procedure Load(const aYAML : String; aOptions : TYAMLParserOptions = []);
    function Sel(const aQuery : String) : String;
    function Paths(const aQuery : String) : String;
    procedure AssertInvalid(const aQuery : String);
  protected
    procedure TearDown; override;
  published
    procedure TestBasic;
    procedure TestSlicesAndIndexes;
    procedure TestDescendant;
    procedure TestFilter;
    procedure TestFlowAndBlockStyles;
    procedure TestNumericAndNullKeys;
    procedure TestNonScalarKey;
    procedure TestAliases;
    procedure TestMergeKeys;
    procedure TestYAML11Scalars;
    procedure TestTimestampIsString;
    procedure TestNodesAreReferences;
    procedure TestNormalizedPaths;
    procedure TestSingleDocument;
    procedure TestInvalidQuery;
    procedure TestFunctions;
    procedure TestIRegexp;
  end;

implementation

procedure TTestYAMLPath.TearDown;
begin
  FreeAndNil(FStream);
end;

procedure TTestYAMLPath.Load(const aYAML: String; aOptions: TYAMLParserOptions);
begin
  FreeAndNil(FStream);
  FStream:=YAMLFromString(aYAML,aOptions);
end;

function TTestYAMLPath.Sel(const aQuery: String): String;
// The selected values: scalars as text, collections as <map> or <seq>, separated by |

var
  R : TYAMLPathResult;
  I : Integer;

begin
  Result:='';
  R:=YAMLPathSelect(FStream,aQuery);
  try
    for I:=0 to R.Count-1 do
      begin
      if I>0 then
        Result:=Result+'|';
      if R[I] is TYAMLMapping then
        Result:=Result+'<map>'
      else if R[I] is TYAMLSequence then
        Result:=Result+'<seq>'
      else
        Result:=Result+R[I].AsString;
      end;
  finally
    R.Free;
  end;
end;

function TTestYAMLPath.Paths(const aQuery: String): String;

var
  R : TYAMLPathResult;
  I : Integer;

begin
  Result:='';
  R:=YAMLPathSelect(FStream,aQuery,True);
  try
    for I:=0 to R.Count-1 do
      begin
      if I>0 then
        Result:=Result+' ';
      Result:=Result+R.Paths[I];
      end;
  finally
    R.Free;
  end;
end;

procedure TTestYAMLPath.AssertInvalid(const aQuery: String);

var
  lOK : Boolean;

begin
  lOK:=False;
  try
    YAMLPathSelect(Nil,aQuery).Free;
  except
    on E : EYAMLPath do
      lOK:=True;
  end;
  AssertTrue('invalid: '+aQuery,lOK);
end;

procedure TTestYAMLPath.TestBasic;
begin
  Load('store:'#10'  book:'#10'    - {title: A, price: 8}'#10'    - {title: B, price: 12}'#10'  bike: red'#10);
  AssertEquals('root','<map>',Sel('$'));
  AssertEquals('name','red',Sel('$.store.bike'));
  AssertEquals('bracket','red',Sel('$[''store''][''bike'']'));
  AssertEquals('index','B',Sel('$.store.book[1].title'));
  AssertEquals('wildcard','A|B',Sel('$.store.book[*].title'));
  AssertEquals('missing','',Sel('$.store.car'));
  AssertEquals('union','A|8',Sel('$.store.book[0][''title'',''price'']'));
end;

procedure TTestYAMLPath.TestSlicesAndIndexes;
begin
  Load('[a, b, c, d, e]');
  AssertEquals('last','e',Sel('$[-1]'));
  AssertEquals('slice','b|c',Sel('$[1:3]'));
  AssertEquals('step','a|c|e',Sel('$[::2]'));
  AssertEquals('reverse','e|d|c|b|a',Sel('$[::-1]'));
  AssertEquals('out of range','',Sel('$[9]'));
  AssertEquals('step 0','',Sel('$[::0]'));
end;

procedure TTestYAMLPath.TestDescendant;
begin
  Load('a: {x: 1, b: {x: 2}}'#10'c: [{x: 3}]'#10);
  AssertEquals('descendant','1|2|3',Sel('$..x'));
  AssertEquals('every node','<map>|<seq>|1|<map>|2|<map>|3',Sel('$..*'));
end;

procedure TTestYAMLPath.TestFilter;
begin
  Load('- {n: a, p: 8}'#10'- {n: b, p: 12}'#10'- {n: c}'#10);
  AssertEquals('compare','b',Sel('$[?@.p>10].n'));
  AssertEquals('exists','a|b',Sel('$[?@.p].n'));
  AssertEquals('not exists','c',Sel('$[?!@.p].n'));
  AssertEquals('or','a|c',Sel('$[?@.p<10 || @.n==''c''].n'));
  AssertEquals('string','a',Sel('$[?@.n==''a''].n'));
  AssertEquals('root reference','a|b|c',Sel('$[?$[0].n==''a''].n'));
end;

procedure TTestYAMLPath.TestFlowAndBlockStyles;
begin
  Load('a: [1, {b: 2}]'#10'c:'#10'  - 3'#10'  - d: 4'#10);
  AssertEquals('flow','2',Sel('$.a[1].b'));
  AssertEquals('block','4',Sel('$.c[1].d'));
end;

procedure TTestYAMLPath.TestNumericAndNullKeys;
begin
  Load('1: one'#10'~: nothing'#10'true: yes!'#10);
  AssertEquals('numeric key as text','one',Sel('$[''1'']'));
  AssertEquals('null key','nothing',Sel('$[''null'']'));
  AssertEquals('boolean key as text','yes!',Sel('$[''true'']'));
  AssertEquals('wildcard','one|nothing|yes!',Sel('$.*'));
end;

procedure TTestYAMLPath.TestNonScalarKey;
begin
  Load('? [a, b]'#10': value'#10'k: v'#10);
  AssertEquals('wildcard sees the value','value|v',Sel('$.*'));
  AssertEquals('by name','v',Sel('$.k'));
end;

procedure TTestYAMLPath.TestAliases;
begin
  Load('base: &b {x: 1}'#10'copy: *b'#10);
  AssertEquals('alias is a normal node','1',Sel('$.copy.x'));
  AssertEquals('both','1|1',Sel('$..x'));
end;

procedure TTestYAMLPath.TestMergeKeys;
begin
  Load('base: &b {a: 1, b: 2}'#10'm:'#10'  <<: *b'#10'  a: 10'#10,[ypoMergeKeys]);
  AssertEquals('merged key found','2',Sel('$.m.b'));
  AssertEquals('own key wins','10',Sel('$.m.a'));
  AssertEquals('the << pair is not a member','',Sel('$.m[''<<'']'));
  AssertEquals('wildcard','2|10',Sel('$.m.*'));
  AssertEquals('the << pair is not counted','<map>|<map>',Sel('$[?count(@.*)==2]'));
  Load('m:'#10'  <<: {a: 1}'#10);
  AssertEquals('ordinary key without the option','<map>',Sel('$.m[''<<'']'));
end;

procedure TTestYAMLPath.TestYAML11Scalars;
begin
  Load('- yes'#10'- no'#10'- 0b11'#10'- 1_000'#10'- word'#10,[ypoYAML11Scalars]);
  AssertEquals('booleans','yes',Sel('$[?@==true]'));
  AssertEquals('integers','0b11|1_000',Sel('$[?@>2]'));
  Load('- yes'#10'- 1_000'#10);
  AssertEquals('YAML 1.2: strings','',Sel('$[?@==true]'));
  AssertEquals('YAML 1.2: strings, length','yes|1_000',Sel('$[?length(@)>2]'));
end;

procedure TTestYAMLPath.TestTimestampIsString;
begin
  Load('- 2001-12-14'#10,[]);
  AssertEquals('as string','2001-12-14',Sel('$[?@==''2001-12-14'']'));
  AssertEquals('length','2001-12-14',Sel('$[?length(@)==10]'));
end;

procedure TTestYAMLPath.TestNodesAreReferences;

var
  R : TYAMLPathResult;
  lMap : TYAMLMapping;

begin
  Load('a: {b: 1}'#10);
  lMap:=FStream.Document[0][0] as TYAMLMapping;
  R:=YAMLPathSelect(FStream,'$.a.b');
  try
    AssertEquals('one node',1,R.Count);
    AssertTrue('same node',R[0]=(lMap.Find('a') as TYAMLMapping).Find('b'));
    (R[0] as TYAMLScalar).Value:='2';
  finally
    R.Free;
  end;
  AssertEquals('edited in place','a: {b: 2}'#10,YAMLToString(FStream));
  AssertTrue('first',YAMLPathFirst(FStream,'$.a.b')<>Nil);
  AssertTrue('first, none',YAMLPathFirst(FStream,'$.x')=Nil);
end;

procedure TTestYAMLPath.TestNormalizedPaths;
begin
  Load('a: [x, {b: y}]'#10'"it''s": z'#10);
  AssertEquals('paths','$[''a''][0] $[''a''][1]',Paths('$.a[0,1]'));
  AssertEquals('wildcard','$[''a''][0] $[''a''][1]',Paths('$.a[*]'));
  AssertEquals('escaped quote','$[''it\''s'']',Paths('$["it''s"]'));
  AssertEquals('root','$',Paths('$'));
end;

procedure TTestYAMLPath.TestSingleDocument;

var
  lOK : Boolean;
  R : TYAMLPathResult;

begin
  Load('a: 1'#10'---'#10'b: 2'#10);
  lOK:=False;
  try
    YAMLPathSelect(FStream,'$.a').Free;
  except
    on E : EYAMLPath do
      lOK:=True;
  end;
  AssertTrue('two documents are not a single value',lOK);
  R:=YAMLPathSelect(FStream.Document[1],'$.b');
  try
    AssertEquals('one document',1,R.Count);
  finally
    R.Free;
  end;
end;

procedure TTestYAMLPath.TestInvalidQuery;
begin
  AssertInvalid('');
  AssertInvalid('a');
  AssertInvalid('$.');
  AssertInvalid('$..');
  AssertInvalid('$[');
  AssertInvalid('$[?@.a ==]');
  AssertInvalid('$[01]');
  AssertInvalid('$ ');
  AssertInvalid('$[?length(@.*)>1]');
  AssertInvalid('$[?match(@.a, ''x'')==true]');
  AssertInvalid('$[?foo(@)]');
  AssertInvalid('$[9007199254740992]');
  AssertInvalid('$["\uD800"]');
  // White space is not allowed inside the brackets of a singular query
  AssertInvalid('$[?@[ 0 ] == 1]');
  AssertInvalid('$[?@[''a'' ] == 1]');
end;

procedure TTestYAMLPath.TestFunctions;
begin
  Load('- abc'#10'- "héllo"'#10'- [1, 2, 3]'#10'- {a: 1}'#10'- 5'#10);
  AssertEquals('length string','abc|<seq>',Sel('$[?length(@)==3]'));
  AssertEquals('length counts code points','h'#$C3#$A9'llo',Sel('$[?length(@)==5]'));
  AssertEquals('count','<seq>|<map>',Sel('$[?count(@.*)>0]'));
  AssertEquals('value','5',Sel('$[?value(@)==5]'));
  AssertEquals('match is anchored','abc',Sel('$[?match(@,''a.c'')]'));
  AssertEquals('search is not','abc',Sel('$[?search(@,''b'')]'));
  AssertEquals('match, no','',Sel('$[?match(@,''b'')]'));
end;

procedure TTestYAMLPath.TestIRegexp;
begin
  AssertTrue('literal',IRegexpMatch('abc','abc',True));
  AssertFalse('anchored',IRegexpMatch('b','abc',True));
  AssertTrue('search',IRegexpMatch('b','abc',False));
  AssertTrue('alternation',IRegexpMatch('a(b|c)d','acd',True));
  AssertTrue('quantifier',IRegexpMatch('a{2,3}','aaa',True));
  AssertFalse('quantifier max',IRegexpMatch('a{2,3}','aaaa',True));
  AssertTrue('class',IRegexpMatch('[a-c]+','abcabc',True));
  AssertTrue('negated class',IRegexpMatch('[^a-c]','d',True));
  AssertFalse('dot and newline',IRegexpMatch('.','a'#10,True));
  AssertTrue('dot, U+2028',IRegexpMatch('.',#$E2#$80#$A8,True));
  AssertTrue('category',IRegexpMatch('\p{Lu}+','ABC',True));
  AssertFalse('category, no',IRegexpMatch('\p{Lu}+','aBC',True));
  AssertTrue('escaped',IRegexpMatch('a\.b','a.b',True));
  AssertFalse('escaped',IRegexpMatch('a\.b','axb',True));
  AssertFalse('invalid pattern never matches',IRegexpMatch('(a','a',False));
  AssertFalse('invalid',IRegexpIsValid('a**'));
  AssertFalse('invalid',IRegexpIsValid('[]'));
  AssertFalse('invalid',IRegexpIsValid('\d'));
  AssertTrue('valid',IRegexpIsValid('(a|)'));
  // No anchors: ^ and $ are ordinary characters
  AssertFalse('caret',IRegexpMatch('^b','b',False));
  AssertTrue('caret, literal',IRegexpMatch('^b','^b',True));
  AssertFalse('dollar',IRegexpMatch('b$','b',False));
  AssertTrue('dollar, literal',IRegexpMatch('b$','b$',True));
  // No exponential behaviour
  AssertFalse('(a*)*b',IRegexpMatch('(a*)*b','aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaac',True));
end;

initialization
  RegisterTest(TTestYAMLPath);
end.
