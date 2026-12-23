{
    This file is part of the Free Component Library
    Copyright (c) 2026 by the Free Pascal development team

    YAML tests: invalid input, limits and resource usage.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit utyamllimits;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  fpyaml.types, fpyaml.scanner, fpyaml.events, fpyaml.data, fpyaml.parser, fpyaml.writer;

type

  { TTestYAMLLimits }

  TTestYAMLLimits = class(TTestCase)
  private
    FStream : TYAMLStream;
    procedure Parse(const aYAML : String; aMaxDepth : Integer = -1);
    procedure AssertScanError(const aMsg,aYAML : String; aLine,aColumn : Integer);
    procedure AssertParseError(const aMsg,aYAML : String; aMaxDepth : Integer = -1);
    procedure AssertSame(const aMsg,aYAML : String);
    // Writing aYAML gives aExpected, writing that again does not change it.
    procedure AssertOutput(const aMsg,aYAML,aExpected : String);
  protected
    procedure TearDown; override;
  published
    // Characters
    procedure TestControlCharacters;
    procedure TestAllowedCharacters;
    procedure TestInvalidUTF8;
    procedure TestNonCharacters;
    procedure TestErrorPosition;
    // Limits
    procedure TestDepthLimit;
    procedure TestDepthLimitBlock;
    procedure TestDepthLimitProperty;
    procedure TestDepthLimitEvents;
    procedure TestRecursiveAlias;
    procedure TestKeyLengthInCharacters;
    // Resource usage
    procedure TestLargeFlowKey;
    procedure TestDeepFlowNesting;
    procedure TestManyTokensInQueue;
    procedure TestStreamWithoutSize;
    // Comments
    procedure TestCommentAfterBlockScalar;
    procedure TestCommentOnEmptyNode;
    procedure TestCommentOnDirectiveLine;
    procedure TestTwoCommentsForOneNode;
    procedure TestCommentAfterEmptyRootBlockScalar;
    // Names
    procedure TestAnchorCharacters;
    // Line breaks, byte order mark, directives
    procedure TestLineBreaksPreserved;
    procedure TestLineBreakProperty;
    procedure TestByteOrderMarkPreserved;
    procedure TestReservedDirectives;
  end;

implementation

type

  { TPipeStream: a stream that can only be read, a few bytes at a time. }

  TPipeStream = class(TStream)
  private
    FData : AnsiString;
    FPos : Integer;
  public
    constructor Create(const aData : AnsiString);
    function Read(var Buffer; Count: Longint): Longint; override;
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
  end;

constructor TPipeStream.Create(const aData: AnsiString);
begin
  FData:=aData;
  FPos:=0;
end;

function TPipeStream.Read(var Buffer; Count: Longint): Longint;
begin
  Result:=Length(FData)-FPos;
  if Result>Count then
    Result:=Count;
  if Result>7 then
    Result:=7;
  if Result>0 then
    begin
    Move(FData[FPos+1],Buffer,Result);
    Inc(FPos,Result);
    end;
end;

function TPipeStream.Write(const Buffer; Count: Longint): Longint;
begin
  Raise EStreamError.Create('Cannot write');
  Result:=0;
end;

function TPipeStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  Raise EStreamError.Create('Cannot seek');
  Result:=0;
end;

{ TTestYAMLLimits }

procedure TTestYAMLLimits.TearDown;
begin
  FreeAndNil(FStream);
  inherited TearDown;
end;

procedure TTestYAMLLimits.Parse(const aYAML: String; aMaxDepth: Integer);

var
  S : TStringStream;
  P : TYAMLParser;

begin
  FreeAndNil(FStream);
  P:=Nil;
  S:=TStringStream.Create(aYAML);
  try
    P:=TYAMLParser.Create(S);
    if aMaxDepth>=0 then
      P.MaxDepth:=aMaxDepth;
    FStream:=P.Parse;
  finally
    P.Free;
    S.Free;
  end;
end;

procedure TTestYAMLLimits.AssertScanError(const aMsg, aYAML: String; aLine, aColumn: Integer);

var
  lOK : Boolean;

begin
  lOK:=False;
  try
    Parse(aYAML);
  except
    on E : EYAMLScanner do
      begin
      lOK:=True;
      if aLine>0 then
        begin
        AssertEquals(aMsg+': line',aLine,E.Position.Line);
        AssertEquals(aMsg+': column',aColumn,E.Position.Column);
        end;
      end;
  end;
  AssertTrue(aMsg+': scanner error expected',lOK);
end;

procedure TTestYAMLLimits.AssertParseError(const aMsg, aYAML: String; aMaxDepth: Integer);

var
  lOK : Boolean;

begin
  lOK:=False;
  try
    Parse(aYAML,aMaxDepth);
  except
    on E : EYAMLParser do
      lOK:=True;
  end;
  AssertTrue(aMsg+': parser error expected',lOK);
end;

procedure TTestYAMLLimits.AssertSame(const aMsg, aYAML: String);
begin
  Parse(aYAML);
  AssertEquals(aMsg,aYAML,YAMLToString(FStream));
end;

procedure TTestYAMLLimits.TestControlCharacters;

var
  C : Integer;

begin
  For C:=0 to 31 do
    if not (C in [9,10,13]) then
      begin
      AssertScanError('plain #'+IntToStr(C),'a: b'+Chr(C)+'c'#10,1,5);
      AssertScanError('quoted #'+IntToStr(C),'a: "b'+Chr(C)+'c"'#10,1,6);
      AssertScanError('comment #'+IntToStr(C),'a: b # '+Chr(C)+#10,1,8);
      AssertScanError('literal #'+IntToStr(C),'a: |'#10'  b'+Chr(C)+#10,2,4);
      end;
  AssertScanError('DEL','a: b'#$7F#10,1,5);
  // C1 controls
  AssertScanError('#x80','a: b'#$C2#$80#10,1,5);
  AssertScanError('#x84','a: b'#$C2#$84#10,1,5);
  AssertScanError('#x86','a: b'#$C2#$86#10,1,5);
  AssertScanError('#x9F','a: b'#$C2#$9F#10,1,5);
end;

procedure TTestYAMLLimits.TestAllowedCharacters;
begin
  Parse('a: "tab'#9'here"'#13#10'b: c'#13'd: e'#10);
  AssertEquals('pairs',3,FStream.Documents[0].Items[0].Count);
  // Next line, no-break space, last character before the surrogates, first after, replacement character
  Parse('a: "'#$C2#$85' '#$C2#$A0' '#$ED#$9F#$BF' '#$EE#$80#$80' '#$EF#$BF#$BD'"'#10);
  // 2, 3 and 4 byte characters, highest code point
  Parse('a: '#$C3#$A9' '#$E2#$98#$BA' '#$F0#$9F#$98#$80' '#$F4#$8F#$BF#$BD#10);
  AssertEquals('value',#$C3#$A9' '#$E2#$98#$BA' '#$F0#$9F#$98#$80' '#$F4#$8F#$BF#$BD,
    (FStream.Documents[0].Items[0] as TYAMLMapping).Items[0].AsString);
end;

procedure TTestYAMLLimits.TestInvalidUTF8;
begin
  AssertScanError('lone continuation byte','a: '#$80#10,1,4);
  AssertScanError('#xFF','a: '#$FF#10,1,4);
  AssertScanError('#xC0 #x80 (overlong NUL)','a: '#$C0#$80#10,1,4);
  AssertScanError('#xC1 (overlong)','a: '#$C1#$BF#10,1,4);
  AssertScanError('overlong 3 bytes','a: '#$E0#$80#$80#10,1,4);
  AssertScanError('overlong 4 bytes','a: '#$F0#$80#$80#$80#10,1,4);
  AssertScanError('surrogate','a: '#$ED#$A0#$80#10,1,4);
  AssertScanError('above #x10FFFF','a: '#$F4#$90#$80#$80#10,1,4);
  AssertScanError('#xF5','a: '#$F5#$80#$80#$80#10,1,4);
  AssertScanError('truncated at end','a: '#$E2#$98,1,4);
  AssertScanError('truncated in text','a: '#$E2#$98'x'#10,1,4);
  AssertScanError('latin-1 text','name: caf'#$E9#10,1,10);
end;

procedure TTestYAMLLimits.TestNonCharacters;
begin
  AssertScanError('#xFFFE','a: '#$EF#$BF#$BE#10,1,4);
  AssertScanError('#xFFFF','a: '#$EF#$BF#$BF#10,1,4);
end;

procedure TTestYAMLLimits.TestErrorPosition;
begin
  // Columns are counted in characters, a CRLF pair is one line break.
  AssertScanError('line 3','a: 1'#13#10'b: 2'#10#$C3#$A9#$C3#$A9': '#1#10,3,5);
  AssertScanError('after BOM',#$EF#$BB#$BF'a'#0,1,2);
end;

function Nested(aOpen,aClose : Char; aCount : Integer) : String;
begin
  Result:=StringOfChar(aOpen,aCount)+StringOfChar(aClose,aCount);
end;

procedure TTestYAMLLimits.TestDepthLimit;
begin
  AssertEquals('default',1000,DefaultMaxDepth);
  Parse(Nested('[',']',DefaultMaxDepth));
  AssertParseError('1 too deep',Nested('[',']',DefaultMaxDepth+1));
  AssertParseError('maps',Nested('{','}',DefaultMaxDepth+1));
  // Used to be a stack overflow
  AssertParseError('100000 levels',StringOfChar('[',100000));
  AssertParseError('100000 levels, closed',Nested('[',']',100000));
end;

procedure TTestYAMLLimits.TestDepthLimitBlock;

var
  B : TStringBuilder;
  I : Integer;

begin
  // Used to be an access violation. The default limit is 1000 levels, so 3000 is enough;
  // a TStringBuilder keeps building the text linear (the indentation alone is 4.5 MB).
  B:=TStringBuilder.Create;
  try
    For I:=0 to 2999 do
      B.Append(StringOfChar(' ',I)).Append('a:'#10);
    AssertParseError('block mappings',B.ToString);
    B.Clear;
    For I:=1 to 30000 do
      B.Append('- ');
    B.Append('a'#10);
    AssertParseError('block sequences',B.ToString);
  finally
    B.Free;
  end;
end;

procedure TTestYAMLLimits.TestDepthLimitProperty;
begin
  Parse('[[[a]]]',3);
  AssertParseError('limit 2','[[[a]]]',2);
  AssertParseError('limit 2, block','a:'#10'  b:'#10'    c: d'#10,2);
  Parse('a:'#10'  b:'#10'    c: d'#10,3);
  // Not nested: no limit on the number of collections
  Parse('[[a],[b],[c],{d: [e]}]',3);
  // No limit
  Parse(Nested('[',']',3000),0);
end;

procedure TTestYAMLLimits.TestDepthLimitEvents;

var
  S : TStringStream;
  E : TYAMLEventParser;
  lCount : Integer;
  lOK : Boolean;

begin
  lCount:=0;
  lOK:=False;
  E:=Nil;
  S:=TStringStream.Create('[[[[a]]]]');
  try
    E:=TYAMLEventParser.Create(S);
    AssertEquals('default',DefaultMaxDepth,E.MaxDepth);
    E.MaxDepth:=3;
    try
      While E.Next.EventType<>yeStreamEnd do
        Inc(lCount);
    except
      on Ex : EYAMLParser do
        lOK:=True;
    end;
    AssertTrue('error',lOK);
    // +STR +DOC +SEQ +SEQ +SEQ
    AssertEquals('events before the error',5,lCount);
  finally
    E.Free;
    S.Free;
  end;
end;

procedure TTestYAMLLimits.TestRecursiveAlias;
begin
  AssertParseError('sequence','&a [1, *a]');
  AssertParseError('mapping value','&a {b: *a}');
  AssertParseError('mapping key','&a {*a : b}');
  AssertParseError('nested','&a'#10'b:'#10'  - c'#10'  - d: *a'#10);
  // Not recursive
  Parse('- &a [1]'#10'- *a'#10'- [*a, *a]'#10);
  AssertEquals('items',3,FStream.Documents[0].Items[0].Count);
  // Redefined anchor: the alias refers to the most recent node, which is the one that contains it.
  AssertParseError('redefined','- &a x'#10'- &a [*a]'#10);
  Parse('- &a x'#10'- &b [*a]'#10'- &a [*b]'#10);
  AssertEquals('copy of first','x',FStream.Documents[0].Items[0].Items[2].Items[0].Items[0].AsString);
end;

procedure TTestYAMLLimits.TestKeyLengthInCharacters;

var
  S : String;
  I : Integer;

begin
  // 1024 characters is the maximum for an implicit key
  Parse(StringOfChar('k',1023)+': v'#10);
  AssertScanError('1025 characters',StringOfChar('k',1025)+': v'#10,0,0);
  // 600 characters of 2 bytes
  S:='';
  For I:=1 to 600 do
    S:=S+#$C3#$A9;
  Parse(S+': v'#10);
  AssertEquals('key',S,(FStream.Documents[0].Items[0] as TYAMLMapping).Key[0].AsString);
end;

procedure TTestYAMLLimits.TestLargeFlowKey;

var
  S : String;
  I : Integer;
  lStart : QWord;
  M : TYAMLMapping;

begin
  // The scanner must look ahead over the whole key to find the ':'. Used to take 15 seconds.
  S:='{ [';
  For I:=1 to 20000 do
    S:=S+'i,';
  S:=S+'x]: v }';
  lStart:=GetTickCount64;
  Parse(S);
  AssertTrue('time is linear',GetTickCount64-lStart<3000);
  M:=FStream.Documents[0].Items[0] as TYAMLMapping;
  AssertEquals('pairs',1,M.Count);
  AssertEquals('key items',20001,M.Key[0].Count);
  AssertEquals('value','v',M.Items[0].AsString);
end;

procedure TTestYAMLLimits.TestDeepFlowNesting;

var
  lStart : QWord;

begin
  lStart:=GetTickCount64;
  Parse(Nested('[',']',20000),0);
  AssertTrue('time is linear',GetTickCount64-lStart<3000);
end;

procedure TTestYAMLLimits.TestManyTokensInQueue;

var
  S : String;
  I : Integer;
  M : TYAMLMapping;

begin
  // Keys preceded by a multi-line flow collection: tokens are queued and a key token is inserted before them.
  S:='';
  For I:=1 to 300 do
    S:=S+'? [a'+IntToStr(I)+','#10'   b, {c: d},'#10'   e]'#10': [f, g]: h'+IntToStr(I)+#10;
  Parse(S);
  M:=FStream.Documents[0].Items[0] as TYAMLMapping;
  AssertEquals('pairs',300,M.Count);
  AssertEquals('first key','a1',M.Key[0].Items[0].AsString);
  AssertEquals('last key','a300',M.Key[299].Items[0].AsString);
  AssertEquals('last value','h300',M.Items[299].Items[0].AsString);
end;

procedure TTestYAMLLimits.TestStreamWithoutSize;

var
  S : TPipeStream;
  lText : String;
  I : Integer;

begin
  lText:='';
  For I:=1 to 20000 do
    lText:=lText+'- item '+IntToStr(I)+#10;
  S:=TPipeStream.Create(lText);
  try
    FStream:=YAMLFromStream(S);
  finally
    S.Free;
  end;
  AssertEquals('items',20000,FStream.Documents[0].Items[0].Count);
  AssertEquals('last','item 20000',FStream.Documents[0].Items[0].Items[19999].AsString);
  S:=TPipeStream.Create('');
  try
    FreeAndNil(FStream);
    FStream:=YAMLFromStream(S);
  finally
    S.Free;
  end;
  AssertEquals('empty',0,FStream.DocumentCount);
end;

procedure TTestYAMLLimits.TestCommentAfterBlockScalar;
begin
  AssertSame('top level','a: |'#10'  text'#10'# comment'#10'b: 1'#10);
  AssertSame('nested','a:'#10'  b: |'#10'    text'#10'  # comment'#10'  c: 1'#10);
  AssertSame('folded, in sequence','- a:'#10'    - >'#10'      text'#10'    # comment 1'#10'    - b'#10'  # comment 2'#10'- c'#10);
  AssertSame('deeper comment','a:'#10'  b: |'#10'    text'#10'  c: 1'#10'  # last'#10'd: 2'#10);
  AssertSame('keep','a:'#10'  b: |+'#10'    text'#10#10'  # comment'#10'  c: 1'#10);
  Parse('a:'#10'  b: |'#10'    text'#10'  # comment'#10'  c: 1'#10);
  AssertEquals('comment is before c','# comment',
    Trim((FStream.Documents[0].Items[0].Items[0] as TYAMLMapping).Key[1].Comments.Before.Text));
end;

procedure TTestYAMLLimits.AssertOutput(const aMsg, aYAML, aExpected: String);
begin
  Parse(aYAML);
  AssertEquals(aMsg,aExpected,YAMLToString(FStream));
  AssertSame(aMsg+' (again)',aExpected);
end;

procedure TTestYAMLLimits.TestCommentOnEmptyNode;
begin
  AssertSame('sequence','- # one'#10'- # two'#10'- x # three'#10);
  AssertSame('mapping value','a: # four'#10'b: 1'#10);
  AssertSame('empty document','--- # c'#10);
  AssertOutput('empty document, no line break','--- # c','--- # c'#10);
  // Comment lines after a key without value used to be lost
  AssertOutput('explicit key','? ke # c1'#10'# comment'#10'--- x'#10,'ke:  # c1'#10'# comment'#10'--- x'#10);
  AssertSame('last value','a:'#10'# tail'#10);
end;

procedure TTestYAMLLimits.TestCommentOnDirectiveLine;
begin
  AssertOutput('version','%YAML 1.2 # dc'#10'---'#10'a: 1'#10,'# dc'#10'%YAML 1.2'#10'---'#10'a: 1'#10);
  AssertOutput('tag','# first'#10'%TAG !e! tag:e.org,2000: # tc'#10'--- !e!x a'#10,
                     '# first'#10'# tc'#10'%TAG !e! tag:e.org,2000:'#10'--- !e!x a'#10);
end;

procedure TTestYAMLLimits.TestTwoCommentsForOneNode;
begin
  // The comment after [ and the comment after the first item: both used to end up on the first item.
  AssertOutput('flow sequence','k: [ # open'#10'  a, # one'#10'  b'#10'  ]'#10,
                               'k: ['#10'    # open'#10'    a, # one'#10'    b'#10'  ]'#10);
  AssertOutput('document start','--- # start'#10'v # val'#10,'---'#10'# start'#10'v # val'#10);
end;

procedure TTestYAMLLimits.TestCommentAfterEmptyRootBlockScalar;

var
  S : String;

begin
  // The comment line must not become the text of the scalar.
  Parse('|   # only'#10);
  AssertEquals('value','',FStream.Documents[0].Items[0].AsString);
  S:=YAMLToString(FStream);
  Parse(S);
  AssertEquals('value after writing: '+S,'',FStream.Documents[0].Items[0].AsString);
  AssertEquals('stable',S,YAMLToString(FStream));
  // Only line breaks
  Parse('--- |2+'#10#10#10'...'#10'# comment'#10);
  AssertEquals('keep',#10#10,FStream.Documents[0].Items[0].AsString);
  S:=YAMLToString(FStream);
  Parse(S);
  AssertEquals('keep, after writing: '+S,#10#10,FStream.Documents[0].Items[0].AsString);
end;

procedure TTestYAMLLimits.TestAnchorCharacters;
begin
  // Next line (#x85) is not a line break in YAML 1.2
  AssertSame('next line','&a'#$C2#$85'b x'#10);
  AssertSame('unicode','- &'#$C3#$A9' x'#10'- *'#$C3#$A9#10);
  // Byte order mark
  AssertScanError('BOM in anchor','&a'#$EF#$BB#$BF'b x'#10,0,0);
  AssertScanError('BOM in alias','- &a x'#10'- *a'#$EF#$BB#$BF#10,0,0);
end;

const
  // A bit of everything that spans lines
  SampleLines : Array[0..17] of String = (
    '# comment',
    'a: 1',
    '',
    'b:',
    '  - x # inline',
    '  - |',
    '    literal',
    '    text',
    '  - >',
    '    folded',
    '    text',
    '',
    '    more',
    'c: [1, 2]',
    'd: "quoted"',
    '---',
    'second: doc',
    '# last');

function Sample(const aBreak : String) : String;

var
  S : String;

begin
  Result:='';
  For S in SampleLines do
    Result:=Result+S+aBreak;
end;

procedure TTestYAMLLimits.TestLineBreaksPreserved;

var
  lLF : TYAMLStream;

begin
  AssertSame('LF',Sample(#10));
  AssertEquals('LF detected',#10,FStream.LineBreak);
  AssertSame('CRLF',Sample(#13#10));
  AssertEquals('CRLF detected',#13#10,FStream.LineBreak);
  AssertSame('CR',Sample(#13));
  AssertEquals('CR detected',#13,FStream.LineBreak);
  // The data does not contain carriage returns
  Parse(Sample(#13#10));
  lLF:=YAMLFromString(Sample(#10));
  try
    AssertEquals('same data',YAMLToString(lLF,[ywoIgnoreSourceFormat]),YAMLToString(FStream,[ywoIgnoreSourceFormat]));
    AssertEquals('literal','literal'#10'text'#10,FStream.Document[0][0].Items[1].Items[1].AsString);
  finally
    lLF.Free;
  end;
  Parse('a: 1'#13#10'b: 2'#13#10);
  AssertEquals('ignore source format','a: 1'#10'b: 2'#10,YAMLToString(FStream,[ywoIgnoreSourceFormat]));
  // No line break in the source
  Parse('a: 1');
  AssertEquals('none','',FStream.LineBreak);
  AssertEquals('default','a: 1'#10,YAMLToString(FStream));
  // New data
  FStream.LineBreak:=#13#10;
  AssertEquals('set on stream','a: 1'#13#10,YAMLToString(FStream));
end;

procedure TTestYAMLLimits.TestLineBreakProperty;

var
  S : TStringStream;
  W : TYAMLWriter;

begin
  Parse('a: 1'#13#10'b: 2'#13#10);
  W:=Nil;
  S:=TStringStream.Create('');
  try
    W:=TYAMLWriter.Create(S);
    W.LineBreak:=#10;
    W.Write(FStream);
    AssertEquals('writer property wins','a: 1'#10'b: 2'#10,S.DataString);
  finally
    W.Free;
    S.Free;
  end;
end;

procedure TTestYAMLLimits.TestByteOrderMarkPreserved;

const
  BOM = #$EF#$BB#$BF;

var
  lCopy : TYAMLData;

begin
  AssertSame('BOM',BOM+'a: 1'#10);
  AssertTrue('BOM detected',FStream.ByteOrderMark);
  AssertSame('BOM and CRLF',BOM+'# c'#13#10'a: 1'#13#10);
  lCopy:=FStream.Clone;
  try
    // A copy has no comments
    AssertEquals('clone',BOM+'a: 1'#13#10,YAMLToString(lCopy));
  finally
    lCopy.Free;
  end;
  AssertEquals('ignore source format','# c'#10'a: 1'#10,YAMLToString(FStream,[ywoIgnoreSourceFormat]));
  AssertSame('no BOM','a: 1'#10);
  AssertFalse('no BOM detected',FStream.ByteOrderMark);
  // UTF-16 little endian with BOM: written as UTF-8 with BOM
  Parse(#$FF#$FE'a'#0':'#0' '#0'1'#0#10#0);
  AssertTrue('UTF-16 BOM detected',FStream.ByteOrderMark);
  AssertEquals('UTF-16',BOM+'a: 1'#10,YAMLToString(FStream));
end;

procedure TTestYAMLLimits.TestReservedDirectives;

var
  D : TYAMLDocument;
  lOK : Boolean;

begin
  AssertSame('one','%FOO bar baz'#10'---'#10'a: 1'#10);
  D:=FStream.Document[0];
  AssertEquals('count',1,Length(D.ReservedDirectives));
  AssertEquals('text','FOO bar baz',D.ReservedDirectives[0]);
  AssertSame('no parameters','%FOO'#10'--- a'#10);
  AssertSame('with others','%YAML 1.2'#10'%TAG !e! tag:e.org,2000:'#10'%FOO 1'#10'%BAR 2'#10'--- !e!x a'#10);
  AssertSame('second document','a'#10'...'#10'%FOO x'#10'--- b'#10);
  AssertOutput('comment','%FOO  bar   # c'#10'--- a'#10,'# c'#10'%FOO bar'#10'--- a'#10);
  // Like %YAML, but not that
  AssertSame('similar name','%YAMLL 1.2'#10'--- a'#10);
  // Added in code: needs the document start marker and, for a later document, an end marker
  Parse('a'#10'---'#10'b'#10);
  D:=FStream.Document[1];
  D.ReservedDirectives:=TYAMLStringArray.Create('X 1');
  AssertEquals('added','a'#10'...'#10'%X 1'#10'--- b'#10,YAMLToString(FStream));
  AssertSame('added, again','a'#10'...'#10'%X 1'#10'--- b'#10);
  D:=FStream.Document[1];
  D.ReservedDirectives:=TYAMLStringArray.Create('X 1'#10'- injected');
  lOK:=False;
  try
    YAMLToString(FStream);
  except
    on E : EYAMLWriter do
      lOK:=True;
  end;
  AssertTrue('line break in directive',lOK);
end;

initialization
  RegisterTest(TTestYAMLLimits);
end.
