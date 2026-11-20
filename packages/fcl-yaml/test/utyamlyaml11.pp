{
    This file is part of the Free Component Library
    Copyright (c) 2026 by the Free Pascal development team

    YAML tests: YAML 1.1 scalars (yes/no, 0b101, 0777, 1_000), an extension.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit utyamlyaml11;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson,
  fpyaml.types, fpyaml.data, fpyaml.parser, fpyaml.writer, fpyaml.json;

type

  { TTestYAML11Scalars }

  TStrings11 = array of String;

  TTestYAML11Scalars = class(TTestCase)
  private
    FStream : TYAMLStream;
    // for-in over a bracketed list of literals cuts every string to the length of the first one in FPC 3.2.2
    function Strs(const aItems : array of String) : TStrings11;
    function Parse11(const aYAML : String) : TYAMLScalar;
    procedure AssertType(const aValue : String; aType : TYAMLTagType);
    function ToJSON(const aYAML : String; aOptions : TYAMLParserOptions) : String;
  protected
    procedure TearDown; override;
  published
    procedure TestBooleans;
    procedure TestBooleanValues;
    procedure TestIntegers;
    procedure TestIntegerValues;
    procedure TestNotNumbers;
    procedure TestFloat;
    procedure TestOffByDefault;
    procedure TestQuotedAndTagged;
    procedure TestJSON;
    procedure TestRoundTrip;
    procedure TestRoundTripKeys;
    procedure TestEditValue;
    procedure TestClone;
    procedure TestTooBig;
  end;

implementation

function TTestYAML11Scalars.Strs(const aItems : array of String) : TStrings11;

var
  I : Integer;

begin
  Result:=nil;
  SetLength(Result,Length(aItems));
  For I:=0 to High(aItems) do
    Result[I]:=aItems[I];
end;

procedure TTestYAML11Scalars.TearDown;
begin
  FreeAndNil(FStream);
end;

function TTestYAML11Scalars.Parse11(const aYAML: String): TYAMLScalar;
begin
  FreeAndNil(FStream);
  FStream:=YAMLFromString(aYAML,[ypoYAML11Scalars]);
  Result:=FStream.Document[0][0] as TYAMLScalar;
end;

procedure TTestYAML11Scalars.AssertType(const aValue: String; aType: TYAMLTagType);

var
  lCore : String;

begin
  AssertEquals('Type of '+aValue,YAMLTagNames[aType],YAMLTagNames[YAML11ScalarType(aValue,lCore)]);
end;

function TTestYAML11Scalars.ToJSON(const aYAML: String; aOptions: TYAMLParserOptions): String;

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

procedure TTestYAML11Scalars.TestBooleans;

var
  S : String;

begin
  for S in Strs(['yes','Yes','YES','no','No','NO','on','On','ON','off','Off','OFF','true','False']) do
    AssertType(S,yttBoolean);
  // Not booleans: mixed case, and y/n
  for S in Strs(['yEs','nO','oN','oFF','y','n','Y','N','yes ','yess']) do
    AssertType(S,yttString);
end;

procedure TTestYAML11Scalars.TestBooleanValues;

var
  S : String;

begin
  for S in Strs(['yes','Yes','YES','on','On','ON','true']) do
    AssertTrue(S,Parse11(S).AsBoolean);
  for S in Strs(['no','No','NO','off','Off','OFF','false']) do
    AssertFalse(S,Parse11(S).AsBoolean);
  AssertEquals('yes','yes',Parse11('yes').Value);
  AssertEquals('Tag','tag:yaml.org,2002:bool',Parse11('yes').Tag);
end;

procedure TTestYAML11Scalars.TestIntegers;

var
  S : String;

begin
  for S in Strs(['0b1010','-0b11','+0b1','0b1_0','0777','-0777','0_7','00','0_','1_000','-1_000','+1_0','123_456_789',
            '0x_FF','0x1_F','0xFF','-0xFF','+0x3','0o17','0','42','-1']) do
    AssertType(S,yttInteger);
end;

procedure TTestYAML11Scalars.TestIntegerValues;

  procedure Check(const aText : String; aValue : Int64);

  begin
    AssertEquals(aText,aValue,Parse11(aText).AsInt64);
  end;

begin
  Check('0b1010',10);
  Check('-0b11',-3);
  Check('0b1_0',2);
  Check('0777',511);
  Check('-0777',-511);
  Check('0_7',7);
  Check('00',0);
  Check('0',0);
  Check('1_000',1000);
  Check('-1_000',-1000);
  Check('123_456_789',123456789);
  Check('0x_FF',255);
  Check('-0xFF',-255);
  Check('+0x22',34);
  Check('-0x_1_0',-16);
  Check('0x1_F',31);
  Check('0xFF',255);
  Check('0o17',15);
  Check('42',42);
  AssertEquals('Integer',1000,Parse11('1_000').AsInteger);
end;

procedure TTestYAML11Scalars.TestNotNumbers;

var
  S : String;

begin
  // 8 and 9 are not octal digits, and 1.1 has no 0 prefix for decimals
  for S in Strs(['08','0789','0b','0b102','_1','1_a','1__x','0_8','-','1_-2','a_1','__','0x_G']) do
    AssertType(S,yttString);
end;

procedure TTestYAML11Scalars.TestFloat;
begin
  AssertType('1_000.5',yttFloat);
  AssertType('1.5',yttFloat);
  AssertType('.5',yttFloat);
  AssertType('1_0e3',yttFloat);
  AssertTrue(Abs(Parse11('1_000.5').AsDouble-1000.5)<1E-9);
end;

procedure TTestYAML11Scalars.TestOffByDefault;

var
  lStream : TYAMLStream;

begin
  lStream:=YAMLFromString('[yes, 0b1, 1_000, 0777]');
  try
    with lStream.Document[0][0] as TYAMLSequence do
      begin
      AssertEquals('yes','tag:yaml.org,2002:str',Items[0].Tag);
      AssertEquals('0b1','tag:yaml.org,2002:str',Items[1].Tag);
      AssertEquals('1_000','tag:yaml.org,2002:str',Items[2].Tag);
      // YAML 1.2: leading zero is a decimal
      AssertEquals('0777',777,Items[3].AsInteger);
      AssertFalse('flag',(Items[0] as TYAMLScalar).YAML11);
      end;
  finally
    lStream.Free;
  end;
end;

procedure TTestYAML11Scalars.TestQuotedAndTagged;

var
  lSeq : TYAMLSequence;

begin
  FreeAndNil(FStream);
  FStream:=YAMLFromString('["yes", ''on'', !!str no, !!bool yes, !!int 0b1, "0777"]',[ypoYAML11Scalars]);
  lSeq:=FStream.Document[0][0] as TYAMLSequence;
  AssertEquals('"yes"','tag:yaml.org,2002:str',lSeq[0].Tag);
  AssertEquals('''on''','tag:yaml.org,2002:str',lSeq[1].Tag);
  AssertEquals('!!str no','tag:yaml.org,2002:str',lSeq[2].Tag);
  AssertEquals('!!bool','tag:yaml.org,2002:bool',lSeq[3].Tag);
  AssertEquals('"0777"','tag:yaml.org,2002:str',lSeq[5].Tag);
  AssertEquals('"0777"','0777',lSeq[5].AsString);
  AssertFalse('quoted flag',(lSeq[0] as TYAMLScalar).YAML11);
  AssertFalse('tagged flag',(lSeq[3] as TYAMLScalar).YAML11);
end;

procedure TTestYAML11Scalars.TestJSON;
begin
  AssertEquals('1.1','{"a":true,"b":false,"c":10,"d":511,"e":1000,"g":"y","h":"yes"}',
    ToJSON('{a: yes, b: Off, c: 0b1010, d: 0777, e: 1_000, g: y, h: "yes"}',[ypoYAML11Scalars]));
  AssertEquals('1.2','{"a":"yes","b":"Off","c":"0b1010","d":777,"e":"1_000"}',
    ToJSON('{a: yes, b: Off, c: 0b1010, d: 0777, e: 1_000}',[]));
end;

procedure TTestYAML11Scalars.TestRoundTrip;

const
  Src =
    'a: yes'#10 +
    'b: Off'#10 +
    'c: 0b1010'#10 +
    'd: 0777'#10 +
    'e: 1_000'#10 +
    'f: 1_000.5'#10 +
    'g: "yes"'#10;

begin
  FreeAndNil(FStream);
  FStream:=YAMLFromString(Src,[ypoYAML11Scalars]);
  AssertEquals('unchanged',Src,YAMLToString(FStream));
end;

procedure TTestYAML11Scalars.TestRoundTripKeys;

const
  Src =
    'yes: on'#10 +
    '0b11: [no, 1_0]'#10;

begin
  FreeAndNil(FStream);
  FStream:=YAMLFromString(Src,[ypoYAML11Scalars]);
  AssertEquals('unchanged',Src,YAMLToString(FStream));
end;

procedure TTestYAML11Scalars.TestEditValue;

var
  lScalar : TYAMLScalar;

begin
  lScalar:=Parse11('yes');
  lScalar.Value:='off';
  AssertEquals('still a boolean','tag:yaml.org,2002:bool',lScalar.Tag);
  AssertFalse('off',lScalar.AsBoolean);
  AssertEquals('written','off'#10,YAMLToString(FStream));
  lScalar.Value:='0b11';
  AssertEquals('integer','tag:yaml.org,2002:int',lScalar.Tag);
  AssertEquals('3',3,lScalar.AsInteger);
  lScalar.Value:='hello';
  AssertEquals('string','tag:yaml.org,2002:str',lScalar.Tag);
end;

procedure TTestYAML11Scalars.TestClone;

var
  lSeq : TYAMLSequence;

begin
  FreeAndNil(FStream);
  FStream:=YAMLFromString('- &a yes'#10'- *a'#10,[ypoYAML11Scalars]);
  lSeq:=FStream.Document[0][0] as TYAMLSequence;
  AssertTrue('alias value',lSeq[1].AsBoolean);
  AssertTrue('flag copied',(lSeq[1] as TYAMLScalar).YAML11);
  AssertEquals('written','- &a yes'#10'- *a'#10,YAMLToString(FStream));
end;

procedure TTestYAML11Scalars.TestTooBig;

var
  lOK : Boolean;

begin
  lOK:=False;
  try
    Parse11('0b1111111111111111111111111111111111111111111111111111111111111111111').AsInt64;
  except
    on E : EConvertError do
      lOK:=True;
  end;
  AssertTrue('too big for 64 bits',lOK);
end;

initialization
  RegisterTest(TTestYAML11Scalars);
end.
