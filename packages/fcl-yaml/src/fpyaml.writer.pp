{
    This file is part of the Free Component Library
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    YAML writer: writes YAML data as YAML text.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{
  The writer produces YAML 1.2.2 text from the data classes in fpyaml.data.

  Data that was read by the parser is written back with minimal changes:
  - comments and blank lines are preserved.
  - scalar styles (plain, quoted, literal, folded), collection styles (block, flow),
    anchors, aliases, tags and directives are preserved.
  - the indentation of the block collections is preserved.

  The writer always produces valid YAML: if a scalar cannot be written in
  the requested style, a suitable style is chosen.
}
unit fpyaml.writer;

{$mode ObjFPC}{$H+}

interface

uses
  {$IFDEF FPC_DOTTEDUNITS}
  System.SysUtils, System.Classes,
  {$ELSE}
  sysutils, classes,
  {$ENDIF}
  fpyaml.types, fpyaml.data;

Type
  TYAMLWriterOption = (
    // Always write the document start marker ---
    ywoExplicitDocumentStart,
    // Always write the document end marker ...
    ywoExplicitDocumentEnd,
    // Do not write comments and blank lines
    ywoSkipComments,
    // Do not use the source formatting (indentation, quoted scalars source text): normalize the output.
    ywoIgnoreSourceFormat,
    // Do not indent block sequences in a mapping, when the source indentation is not known.
    ywoIndentlessSequences
  );
  TYAMLWriterOptions = set of TYAMLWriterOption;

  EYAMLWriter = class(EYAML);

  { TYAMLWriter }

  TYAMLWriter = class(TObject)
  private
    type
      TWriteContext = (
        wcRoot,       // Document root. The current line is empty or contains the document start marker.
        wcIndicator,  // The current line ends on a block indicator - ? :
        wcValue,      // The current line ends on an implicit key and colon.
        wcFresh       // The current line is empty. The node must be written at the given column.
      );
  private
    FStream : TStream;
    FOwnsStream : Boolean;
    FOptions: TYAMLWriterOptions;
    FIndent: Integer;
    FLineBreak: TYAMLString;
    FLineBreakSet : Boolean;
    procedure SetLineBreak(const aValue: TYAMLString);
  private
    FLine : TYAMLString;
    FDoc : TYAMLDocument;
    FAnchors : TStringList;
    FInProgress : Array of TYAMLData;
    FInProgressCount : Integer;
    FAfterKeep : Boolean;
    // Previous document was ended with an explicit end marker
    FDocumentEnded : Boolean;
    // Inline comment of a key, to be written on the header line of a block collection value.
    FHeaderComment : TYAMLString;
    FHeaderCommentColumn : Integer;
    procedure SetIndent(const aValue: Integer);
  protected
    // Low-level output
    procedure Emit(const S : TYAMLString);
    procedure EmitIndent(aIndent : Integer);
    procedure NewLine;
    procedure Separate(aFreshColumn : Integer);
    function CurrentColumn : Integer;
    // Comments
    function WriteComments : Boolean;
    procedure WriteCommentLines(aLines : TStrings; aIndent : Integer);
    procedure WriteCommentsBefore(aData : TYAMLData; aIndent : Integer);
    procedure WriteCommentsAfter(aData : TYAMLData; aIndent : Integer);
    procedure WriteInlineText(const aComment : TYAMLString; aColumn : Integer);
    procedure WriteInlineComment(aData : TYAMLData);
    procedure WriteHeaderComment(aData : TYAMLData; aIndent : Integer);
    function HasInline(aData : TYAMLData) : Boolean;
    function HasBefore(aData : TYAMLData) : Boolean;
    function HasInnerComments(aData : TYAMLData) : Boolean;
    // Node properties
    function IsAlias(aData : TYAMLData) : Boolean;
    function TagToText(const aTag : TYAMLString) : TYAMLString;
    function ScalarNeedsTag(aScalar : TYAMLScalar; aPlain : Boolean) : Boolean;
    function NodeProperties(aData : TYAMLData; aPlainScalar : Boolean = False) : TYAMLString;
    // Scalars
    function CanBePlain(const S : TYAMLString; aInFlow,aMultiLine : Boolean; aIsKey : Boolean = False) : Boolean;
    function CanBeSingleQuoted(const S : TYAMLString; aMultiLine : Boolean) : Boolean;
    function CanBeBlockScalar(const S : TYAMLString) : Boolean;
    function PlainAllowedByTag(aScalar : TYAMLScalar) : Boolean;
    function DoubleQuoted(const S : TYAMLString) : TYAMLString;
    function FlowScalarText(aScalar : TYAMLScalar; aInFlow,aMultiLine : Boolean; out aPlain : Boolean; aIsKey : Boolean = False) : TYAMLString;
    function IsBareEmpty(aData : TYAMLData) : Boolean;
    // Flow style
    function FlowText(aData : TYAMLData; aInSequence : Boolean = False) : TYAMLString;
    function FlowKeyText(aKey : TYAMLData) : TYAMLString;
    procedure WriteFlowMultiLine(aData : TYAMLData; aIndent : Integer);
    // Block style
    function IsBlockCollection(aData : TYAMLData) : Boolean;
    function SimpleKeyText(aKey : TYAMLData; out aText : TYAMLString) : Boolean;
    function ChildIndent(aData : TYAMLData; aContext : TWriteContext; aBase,aFreshColumn : Integer) : Integer;
    procedure WriteMultiLineText(const aText : TYAMLString; aIndent : Integer);
    function WriteBlockScalar(aScalar : TYAMLScalar; aContext : TWriteContext; aBase,aFreshColumn : Integer) : Boolean;
    procedure WriteScalar(aScalar : TYAMLScalar; aContext : TWriteContext; aBase,aFreshColumn : Integer);
    procedure WriteBlockHeader(aData : TYAMLData; aContext : TWriteContext; aBase,aIndent : Integer; aFirstBefore : Boolean);
    procedure WriteBlockMapping(aMapping : TYAMLMapping; aContext : TWriteContext; aBase,aFreshColumn : Integer);
    procedure WriteBlockSequence(aSequence : TYAMLSequence; aContext : TWriteContext; aBase,aFreshColumn : Integer);
    procedure WriteNode(aData : TYAMLData; aContext : TWriteContext; aBase,aFreshColumn : Integer);
    procedure WriteDocument(aDocument : TYAMLDocument; aFirst, aForceEnd : Boolean);
    procedure WriteStream(aStream : TYAMLStream);
  public
    constructor Create(aStream : TStream; aOwnsStream : Boolean = False);
    constructor Create(const aFileName : String);
    destructor Destroy; override;
    // Write data. aData can be a stream, a document, or any value: a value is written as a document.
    procedure Write(aData : TYAMLData);
    // Number of spaces used for indentation, if the indentation of the source is not known. Minimum 2, default 2.
    property Indent : Integer Read FIndent Write SetIndent;
    property Options : TYAMLWriterOptions Read FOptions Write FOptions;
    // Line break to use. Default is line feed (#10).
    // A stream that was parsed is written with its own line break (TYAMLStream.LineBreak),
    // unless this property is set or ywoIgnoreSourceFormat is used.
    property LineBreak : TYAMLString Read FLineBreak Write SetLineBreak;
  end;

// Convert YAML data to YAML text.
function YAMLToString(aData : TYAMLData; aOptions : TYAMLWriterOptions = []; aIndent : Integer = 2) : TYAMLString;
// Write YAML data to file.
procedure YAMLToFile(aData : TYAMLData; const aFileName : String; aOptions : TYAMLWriterOptions = []; aIndent : Integer = 2);

implementation

uses fpyaml.strings;

resourcestring
  SErrInvalidDirective = 'Invalid directive: "%s".';

const
  FlowIndicators = [',','[',']','{','}'];
  Indicators = ['-','?',':',',','[',']','{','}','#','&','*','!','|','>','''','"','%','@','`'];
  TagSuffixChars = ['A'..'Z','a'..'z','0'..'9','-','#',';','/','?',':','@','&','=','+','$','_','.','~','*','''','(',')'];
  DefaultTagPrefix = 'tag:yaml.org,2002:';
  MaxSimpleKeyLength = 1024;
  UriChars = ['A'..'Z','a'..'z','0'..'9','-','#',';','/','?',':','@','&','=','+','$',',','_','.','!','~','*','''','(',')','[',']'];

function UriEncode(const aText : TYAMLString) : TYAMLString;
// Percent-encode all bytes that are not URI characters.

var
  C : AnsiChar;

begin
  Result:='';
  For C in aText do
    if C in UriChars then
      Result:=Result+C
    else
      Result:=Result+'%'+HexStr(Ord(C),2);
end;

procedure CheckAnchorName(const aName : TYAMLString);

var
  I : Integer;
  Invalid : Boolean;

begin
  Invalid:=(aName='');
  For I:=1 to Length(aName) do
    if (aName[I] in [#0..#32,#127,',','[',']','{','}']) then
      Invalid:=True;
  // Byte order mark. (Next line, line and paragraph separator are not line breaks in YAML 1.2: they are allowed)
  if (Pos(#$EF#$BB#$BF,aName)>0) then
    Invalid:=True;
  if Invalid then
    Raise EYAMLWriter.CreateFmt(SErrInvalidAnchorName,[aName]);
end;

function YAMLToString(aData : TYAMLData; aOptions : TYAMLWriterOptions = []; aIndent : Integer = 2) : TYAMLString;

var
  S : TMemoryStream;
  W : TYAMLWriter;

begin
  Result:='';
  S:=TMemoryStream.Create;
  try
    W:=TYAMLWriter.Create(S);
    try
      W.Options:=aOptions;
      W.Indent:=aIndent;
      W.Write(aData);
    finally
      W.Free;
    end;
    SetLength(Result,S.Size);
    if S.Size>0 then
      Move(S.Memory^,Result[1],S.Size);
  finally
    S.Free;
  end;
end;


procedure YAMLToFile(aData : TYAMLData; const aFileName : String; aOptions : TYAMLWriterOptions = []; aIndent : Integer = 2);

var
  W : TYAMLWriter;

begin
  W:=TYAMLWriter.Create(aFileName);
  try
    W.Options:=aOptions;
    W.Indent:=aIndent;
    W.Write(aData);
  finally
    W.Free;
  end;
end;


function HasSpecialChars(const S : TYAMLString; aAllowLF : Boolean) : Boolean;
// True if S contains characters that can only be written escaped:
// control characters, some unicode characters, or invalid UTF-8.

var
  I,L,N,J : Integer;
  B : Byte;

begin
  Result:=True;
  I:=1;
  L:=Length(S);
  While I<=L do
    begin
    B:=Ord(S[I]);
    if B<$20 then
      begin
      if not ((B=9) or ((B=10) and aAllowLF)) then
        exit;
      Inc(I);
      end
    else if B<$7F then
      Inc(I)
    else if B=$7F then
      exit
    else
      begin
      if (B and $E0)=$C0 then
        N:=1
      else if (B and $F0)=$E0 then
        N:=2
      else if (B and $F8)=$F0 then
        N:=3
      else
        exit;
      if I+N>L then
        exit;
      For J:=1 to N do
        if (Ord(S[I+J]) and $C0)<>$80 then
          exit;
      // C1 control characters (includes NEL)
      if (B=$C2) and (Ord(S[I+1])<$A0) then
        exit;
      // Line and paragraph separator
      if (B=$E2) and (Ord(S[I+1])=$80) and (Ord(S[I+2]) in [$A8,$A9]) then
        exit;
      // Byte order mark, non-characters
      if (B=$EF) and (Ord(S[I+1])=$BB) and (Ord(S[I+2])=$BF) then
        exit;
      if (B=$EF) and (Ord(S[I+1])=$BF) and (Ord(S[I+2]) in [$BE,$BF]) then
        exit;
      Inc(I,N+1);
      end;
    end;
  Result:=False;
end;


function FoldLines(const S : TYAMLString) : TYAMLString;
// Convert line breaks in a value to the line breaks of a folded (plain or quoted) scalar:
// N line breaks are written as N+1 line breaks.

var
  I : Integer;

begin
  Result:='';
  For I:=1 to Length(S) do
    begin
    if (S[I]=#10) and ((I=1) or (S[I-1]<>#10)) then
      Result:=Result+#10;
    Result:=Result+S[I];
    end;
end;

function SameContent(A,B : TYAMLData) : Boolean;
// Compare the content of 2 nodes, ignoring anchors, styles and comments.

var
  I : Integer;

begin
  Result:=(A.ClassType=B.ClassType) and (A.Tag=B.Tag) and (A.Count=B.Count);
  if not Result then
    exit;
  if A is TYAMLScalar then
    Result:=TYAMLScalar(A).Value=TYAMLScalar(B).Value
  else
    begin
    I:=0;
    While Result and (I<A.Count) do
      begin
      Result:=SameContent(A.Items[I],B.Items[I]);
      if Result and (A is TYAMLMapping) then
        Result:=SameContent(TYAMLMapping(A).Key[I],TYAMLMapping(B).Key[I]);
      Inc(I);
      end;
    end;
end;

type
  TIndexArray = Array of Integer;

function VisibleItems(aData : TYAMLData) : TIndexArray;
// The items to write. A pair that a merge key (<<) added is not written as long as it is
// what the merge key gives: the << pair stands for it. An edited pair is written as an explicit key.

var
  I,N : Integer;
  lSource : TYAMLData;
  lMap : TYAMLMapping;

begin
  Result:=Nil;
  SetLength(Result,aData.Count);
  N:=0;
  For I:=0 to aData.Count-1 do
    begin
    if aData is TYAMLMapping then
      begin
      lMap:=TYAMLMapping(aData);
      if lMap.Merged[I] then
        begin
        lSource:=lMap.MergeSource(lMap.Key[I]);
        if (lSource<>Nil) and SameContent(lSource,lMap.Items[I]) then
          Continue;
        end;
      end;
    Result[N]:=I;
    Inc(N);
    end;
  SetLength(Result,N);
end;

{ TYAMLWriter }

constructor TYAMLWriter.Create(aStream: TStream; aOwnsStream: Boolean);

begin
  FStream:=aStream;
  FOwnsStream:=aOwnsStream;
  FIndent:=2;
  FLineBreak:=#10;
  FAnchors:=TStringList.Create;
  FAnchors.CaseSensitive:=True;
  {$IF FPC_FULLVERSION>=30301}
  FAnchors.UseLocale:=False;
  {$ENDIF}
  FAnchors.Sorted:=True;
end;


constructor TYAMLWriter.Create(const aFileName: String);

begin
  Create(TFileStream.Create(aFileName,fmCreate),True);
end;


destructor TYAMLWriter.Destroy;

begin
  FreeAndNil(FAnchors);
  if FOwnsStream then
    FreeAndNil(FStream);
  inherited Destroy;
end;


procedure TYAMLWriter.SetLineBreak(const aValue: TYAMLString);

begin
  FLineBreak:=aValue;
  FLineBreakSet:=True;
end;


procedure TYAMLWriter.SetIndent(const aValue: Integer);

begin
  FIndent:=aValue;
  if FIndent<2 then
    FIndent:=2
  else if FIndent>9 then
    FIndent:=9;
end;


procedure TYAMLWriter.Emit(const S: TYAMLString);

begin
  FLine:=FLine+S;
end;


procedure TYAMLWriter.EmitIndent(aIndent: Integer);

begin
  if aIndent>0 then
    FLine:=FLine+StringOfChar(' ',aIndent);
end;


procedure TYAMLWriter.NewLine;

begin
  if FLine<>'' then
    begin
    FStream.WriteBuffer(FLine[1],Length(FLine));
    FAfterKeep:=False;
    end;
  if FLineBreak<>'' then
    FStream.WriteBuffer(FLineBreak[1],Length(FLineBreak));
  FLine:='';
end;


procedure TYAMLWriter.Separate(aFreshColumn: Integer);
// Prepare to write content on the current line.

begin
  if FLine='' then
    EmitIndent(aFreshColumn)
  else
    Emit(' ');
end;


function TYAMLWriter.CurrentColumn: Integer;
// Number of characters on the current line.

var
  I : Integer;

begin
  Result:=0;
  For I:=1 to Length(FLine) do
    if (Ord(FLine[I]) and $C0)<>$80 then
      Inc(Result);
end;


function TYAMLWriter.WriteComments: Boolean;

begin
  Result:=not (ywoSkipComments in FOptions);
end;


procedure TYAMLWriter.WriteCommentLines(aLines: TStrings; aIndent: Integer);

var
  I,J : Integer;
  S : TYAMLString;
  L : TStringList;

begin
  if (aLines=Nil) or not WriteComments then
    exit;
  if FLine<>'' then
    NewLine;
  L:=TStringList.Create;
  try
    For I:=0 to aLines.Count-1 do
      begin
      if aLines[i]='' then
        begin
        // An empty line after a block scalar with 'keep' chomping would change the scalar.
        if not FAfterKeep then
          NewLine;
        Continue;
        end;
      // A comment can be multi-line.
      L.Text:=aLines[I];
      For J:=0 to L.Count-1 do
        begin
        S:=TrimRight(L[J]);
        if (S<>'') and (TrimLeft(S)[1]<>'#') then
          S:='# '+S;
        EmitIndent(aIndent);
        Emit(TrimLeft(S));
        NewLine;
        end;
      end;
  finally
    L.Free;
  end;
end;


procedure TYAMLWriter.WriteCommentsBefore(aData: TYAMLData; aIndent: Integer);

begin
  if aData.HasComments and aData.Comments.HasBefore then
    WriteCommentLines(aData.Comments.Before,aIndent);
end;


procedure TYAMLWriter.WriteCommentsAfter(aData: TYAMLData; aIndent: Integer);

begin
  if aData.HasComments and aData.Comments.HasAfter then
    WriteCommentLines(aData.Comments.After,aIndent);
end;


function TYAMLWriter.HasInline(aData: TYAMLData): Boolean;

begin
  Result:=WriteComments and aData.HasComments and (aData.Comments.Inline<>'');
end;


function TYAMLWriter.HasBefore(aData: TYAMLData): Boolean;

begin
  Result:=WriteComments and aData.HasComments and aData.Comments.HasBefore;
end;


function TYAMLWriter.HasInnerComments(aData: TYAMLData): Boolean;
// True if one of the items in a collection has comments.

var
  I : Integer;
  lItem : TYAMLData;

begin
  Result:=False;
  if not WriteComments then
    exit;
  if not ((aData is TYAMLMapping) or (aData is TYAMLDataList)) or IsAlias(aData) then
    exit;
  Result:=aData.HasComments and aData.Comments.HasAfter;
  I:=0;
  While (not Result) and (I<aData.Count) do
    begin
    lItem:=aData.Items[I];
    Result:=lItem.HasComments or HasInnerComments(lItem);
    if (not Result) and (aData is TYAMLMapping) then
      begin
      lItem:=TYAMLMapping(aData).Key[i];
      Result:=lItem.HasComments or HasInnerComments(lItem);
      end;
    Inc(I);
    end;
end;


procedure TYAMLWriter.WriteInlineText(const aComment: TYAMLString; aColumn: Integer);

var
  S : TYAMLString;
  P : Integer;

begin
  S:=Trim(aComment);
  // Must be a single line
  P:=Pos(#10,S);
  if P>0 then
    S:=TrimRight(Copy(S,1,P-1));
  if S='' then
    exit;
  if S[1]<>'#' then
    S:='# '+S;
  if FLine<>'' then
    begin
    // Keep the comment in the same column as in the source, if possible.
    P:=CurrentColumn;
    if (aColumn>0) and (P<aColumn-1) and not (ywoIgnoreSourceFormat in FOptions) then
      EmitIndent(aColumn-1-P)
    else
      Emit(' ');
    end;
  Emit(S);
end;


procedure TYAMLWriter.WriteInlineComment(aData: TYAMLData);

begin
  if HasInline(aData) then
    WriteInlineText(aData.Comments.Inline,aData.Comments.InlineColumn);
end;


procedure TYAMLWriter.WriteHeaderComment(aData: TYAMLData; aIndent: Integer);
// Write comment on the line that starts a block collection.
// This can be the comment of the key and/or the comment of the collection itself.

begin
  if FHeaderComment<>'' then
    begin
    WriteInlineText(FHeaderComment,FHeaderCommentColumn);
    FHeaderComment:='';
    if HasInline(aData) then
      begin
      NewLine;
      EmitIndent(aIndent);
      WriteInlineText(aData.Comments.Inline,0);
      end;
    end
  else
    WriteInlineComment(aData);
end;


function TYAMLWriter.IsAlias(aData: TYAMLData): Boolean;
// A node is written as an alias if the anchor was written, and the node is still equal to the anchored node.

var
  Idx,I : Integer;
  lTarget : TYAMLData;

begin
  Result:=False;
  if (aData.AliasOf='') or not FAnchors.Find(aData.AliasOf,Idx) then
    exit;
  lTarget:=TYAMLData(FAnchors.Objects[Idx]);
  if lTarget=aData then
    exit;
  Result:=SameContent(aData,lTarget);
  // Recursive structure
  I:=0;
  While (not Result) and (I<FInProgressCount) do
    begin
    Result:=(FInProgress[i]=lTarget);
    Inc(I);
    end;
end;


function TYAMLWriter.TagToText(const aTag: TYAMLString): TYAMLString;

  function Shorthand(const aHandle,aSuffix : TYAMLString; out aText : TYAMLString) : Boolean;
  var
    C : AnsiChar;
  begin
    aText:=aHandle;
    For C in aSuffix do
      if C in TagSuffixChars then
        aText:=aText+C
      else
        aText:=aText+'%'+HexStr(Ord(C),2);
    Result:=(aSuffix<>'');
  end;

var
  I : Integer;
  lPrimary,lSecondary : Boolean;
  lTags : TYAMLTagArray;

begin
  lPrimary:=False;
  lSecondary:=False;
  lTags:=Nil;
  if Assigned(FDoc) then
    lTags:=FDoc.TagDirectives;
  For I:=0 to Length(lTags)-1 do
    begin
    if lTags[i].Handle='!' then
      lPrimary:=True
    else if lTags[i].Handle='!!' then
      lSecondary:=True;
    if (lTags[i].Prefix<>'') and (Length(aTag)>Length(lTags[i].Prefix))
       and (Copy(aTag,1,Length(lTags[i].Prefix))=lTags[i].Prefix) then
      if Shorthand(lTags[i].Handle,Copy(aTag,Length(lTags[i].Prefix)+1,Length(aTag)),Result) then
        exit;
    end;
  if (not lSecondary) and (Length(aTag)>Length(DefaultTagPrefix)) and (Copy(aTag,1,Length(DefaultTagPrefix))=DefaultTagPrefix) then
    if Shorthand('!!',Copy(aTag,Length(DefaultTagPrefix)+1,Length(aTag)),Result) then
      exit;
  if (aTag='!') then
    Exit('!');
  if (not lPrimary) and (Length(aTag)>1) and (aTag[1]='!') then
    if Shorthand('!',Copy(aTag,2,Length(aTag)),Result) then
      exit;
  Result:='!<'+UriEncode(aTag)+'>';
end;


function TYAMLWriter.PlainAllowedByTag(aScalar: TYAMLScalar): Boolean;
// A string that looks like a number, boolean or null, cannot be written as a plain scalar.

begin
  if aScalar.TagExplicit or (aScalar.Tag<>YAMLTagNames[yttString]) then
    Result:=True
  else
    Result:=YAMLCoreScalarType(aScalar.Value)=yttString;
end;


function TYAMLWriter.ScalarNeedsTag(aScalar: TYAMLScalar; aPlain: Boolean): Boolean;

var
  T : TYAMLString;

begin
  T:=aScalar.Tag;
  if aScalar.TagExplicit then
    Exit(T<>'');
  if (T='') or (T=YAMLTagNames[yttString]) then
    Exit(False);
  // Timestamps are not part of the core schema, they are strings.
  if (T=YAMLTagNames[yttTimeStamp]) then
    Exit(False);
  if aPlain then
    Result:=(T<>YAMLTagNames[YAMLCoreScalarType(aScalar.Value)])
  else
    Result:=True;
end;


function TYAMLWriter.NodeProperties(aData: TYAMLData; aPlainScalar: Boolean): TYAMLString;
// Anchor and tag.

var
  lNeedTag : Boolean;
  Idx : Integer;

begin
  Result:='';
  if aData.Anchor<>'' then
    begin
    CheckAnchorName(aData.Anchor);
    Result:='&'+aData.Anchor;
    if FAnchors.Find(aData.Anchor,Idx) then
      FAnchors.Objects[Idx]:=aData
    else
      FAnchors.AddObject(aData.Anchor,aData);
    end;
  if aData is TYAMLScalar then
    lNeedTag:=ScalarNeedsTag(TYAMLScalar(aData),aPlainScalar)
  else if aData is TYAMLSequence then
    lNeedTag:=(aData.Tag<>'') and (aData.TagExplicit or (aData.Tag<>YAMLTagNames[yttSequence]))
  else if aData is TYAMLMapping then
    lNeedTag:=(aData.Tag<>'') and (aData.TagExplicit or (aData.Tag<>YAMLTagNames[yttMap]))
  else
    lNeedTag:=False;
  if lNeedTag then
    begin
    if Result<>'' then
      Result:=Result+' ';
    Result:=Result+TagToText(aData.Tag);
    end;
end;


function TYAMLWriter.CanBePlain(const S: TYAMLString; aInFlow, aMultiLine: Boolean; aIsKey : Boolean = False): Boolean;
// aIsKey : the scalar is a block mapping key, it is immediately followed by a colon.

var
  I,L : Integer;
  C,C2,lLast : AnsiChar;

begin
  if aIsKey then
    lLast:=':'
  else
    lLast:=#0;
  L:=Length(S);
  if L=0 then
    Exit(True);
  Result:=False;
  if (S[1] in [' ',#9,#10]) or (S[L] in [' ',#9,#10]) then
    exit;
  if HasSpecialChars(S,aMultiLine) then
    exit;
  C:=S[1];
  if L>1 then
    C2:=S[2]
  else
    C2:=lLast;
  if C in ['-','?',':'] then
    begin
    if (C2 in [#0,' ',#9,#10]) or (aInFlow and (C2 in FlowIndicators)) then
      exit;
    end
  else if C in Indicators then
    exit;
  // Document markers
  if (L>=3) and ((Copy(S,1,3)='---') or (Copy(S,1,3)='...')) and ((L=3) or (S[4] in [' ',#9,#10])) then
    exit;
  For I:=1 to L do
    begin
    C:=S[I];
    if I<L then
      C2:=S[I+1]
    else
      C2:=lLast;
    Case C of
      ':' :
        if (C2 in [#0,' ',#9,#10]) or (aInFlow and (C2 in FlowIndicators)) then
          exit;
      '#' :
        if (I>1) and (S[I-1] in [' ',#9,#10]) then
          exit;
      #10 :
        // No whitespace around line breaks
        if (S[I-1] in [' ',#9]) or (C2 in [' ',#9]) then
          exit;
      ',','[',']','{','}' :
        if aInFlow then
          exit;
    end;
    end;
  Result:=True;
end;


function TYAMLWriter.CanBeSingleQuoted(const S: TYAMLString; aMultiLine: Boolean): Boolean;

var
  I,L : Integer;

begin
  Result:=False;
  if HasSpecialChars(S,aMultiLine) then
    exit;
  L:=Length(S);
  For I:=1 to L do
    if S[I]=#10 then
      begin
      // No whitespace around line breaks
      if ((I>1) and (S[I-1] in [' ',#9])) or ((I<L) and (S[I+1] in [' ',#9])) then
        exit;
      end;
  Result:=True;
end;


function TYAMLWriter.CanBeBlockScalar(const S: TYAMLString): Boolean;

begin
  Result:=not HasSpecialChars(S,True);
end;


function TYAMLWriter.DoubleQuoted(const S: TYAMLString): TYAMLString;

var
  I,L,N,J : Integer;
  B : Byte;
  lValid : Boolean;

begin
  Result:='"';
  I:=1;
  L:=Length(S);
  While I<=L do
    begin
    B:=Ord(S[I]);
    N:=0;
    Case B of
      0 : Result:=Result+'\0';
      7 : Result:=Result+'\a';
      8 : Result:=Result+'\b';
      9 : Result:=Result+'\t';
      10 : Result:=Result+'\n';
      11 : Result:=Result+'\v';
      12 : Result:=Result+'\f';
      13 : Result:=Result+'\r';
      27 : Result:=Result+'\e';
      Ord('"') : Result:=Result+'\"';
      Ord('\') : Result:=Result+'\\';
      1..6,14..26,28..31,$7F : Result:=Result+'\x'+HexStr(B,2);
      $20,$21,$23..$5B,$5D..$7E : Result:=Result+S[I];
    else
      if (B and $E0)=$C0 then
        N:=1
      else if (B and $F0)=$E0 then
        N:=2
      else if (B and $F8)=$F0 then
        N:=3;
      lValid:=(N>0) and (I+N<=L);
      if lValid then
        For J:=1 to N do
          if (Ord(S[I+J]) and $C0)<>$80 then
            lValid:=False;
      if not lValid then
        begin
        Result:=Result+'\x'+HexStr(B,2);
        N:=0;
        end
      else if (B=$C2) and (Ord(S[I+1])=$85) then
        Result:=Result+'\N'
      else if (B=$C2) and (Ord(S[I+1])<$A0) then
        Result:=Result+'\x'+HexStr(Ord(S[I+1]),2)
      else if (B=$E2) and (Ord(S[I+1])=$80) and (Ord(S[I+2])=$A8) then
        Result:=Result+'\L'
      else if (B=$E2) and (Ord(S[I+1])=$80) and (Ord(S[I+2])=$A9) then
        Result:=Result+'\P'
      else if (B=$EF) and (Ord(S[I+1])=$BB) and (Ord(S[I+2])=$BF) then
        Result:=Result+'\'+'uFEFF'
      else if (B=$EF) and (Ord(S[I+1])=$BF) and (Ord(S[I+2]) in [$BE,$BF]) then
        Result:=Result+'\uFF'+HexStr($80+(Ord(S[I+2]) and $3F),2)
      else
        Result:=Result+Copy(S,I,N+1);
    end;
    Inc(I,N+1);
    end;
  Result:=Result+'"';
end;


function TYAMLWriter.IsBareEmpty(aData: TYAMLData): Boolean;
// An empty plain scalar without anchor or tag: nothing is written.

var
  lPlain : Boolean;

begin
  Result:=(aData is TYAMLScalar) and (TYAMLScalar(aData).Value='') and (aData.Anchor='') and not IsAlias(aData);
  if Result then
    Result:=(FlowScalarText(TYAMLScalar(aData),False,False,lPlain)='') and not ScalarNeedsTag(TYAMLScalar(aData),lPlain);
end;


function TYAMLWriter.FlowScalarText(aScalar: TYAMLScalar; aInFlow, aMultiLine: Boolean; out aPlain: Boolean; aIsKey : Boolean = False): TYAMLString;
// Text for a scalar in plain, single quoted or double quoted style.
// If aMultiLine is true, the result can contain line breaks.

var
  lKind : TYAMLScalarKind;
  lValue,lSource : TYAMLString;

begin
  aPlain:=False;
  lValue:=aScalar.Value;
  lKind:=aScalar.Kind;
  if ywoIgnoreSourceFormat in FOptions then
    lSource:=''
  else
    lSource:=aScalar.SourceText;
  // Block scalars cannot be used here
  if lKind in [yskLiteral,yskFolded] then
    lKind:=yskPlain;
  if lKind=yskPlain then
    begin
    if CanBePlain(lValue,aInFlow,aMultiLine,aIsKey) and PlainAllowedByTag(aScalar) then
      begin
      aPlain:=True;
      if Pos(#10,lValue)>0 then
        Exit(FoldLines(lValue));
      Exit(lValue);
      end;
    lSource:='';
    lKind:=yskSingle;
    // Prefer double quotes if single quotes need escaping
    if Pos('''',lValue)>0 then
      lKind:=yskDouble;
    end;
  if (lKind=yskSingle) and CanBeSingleQuoted(lValue,aMultiLine) then
    begin
    if (Length(lSource)>1) and (lSource[1]='''') then
      Exit(lSource);
    Result:=''''+StringReplace(lValue,'''','''''',[rfReplaceAll])+'''';
    if Pos(#10,lValue)>0 then
      Result:=FoldLines(Result);
    Exit;
    end;
  if (lKind=yskDouble) and (Length(lSource)>1) and (lSource[1]='"') then
    Exit(lSource);
  Result:=DoubleQuoted(lValue);
end;


function TYAMLWriter.FlowKeyText(aKey: TYAMLData): TYAMLString;

begin
  if IsAlias(aKey) then
    // A colon can be part of an alias name: a space is required.
    Result:='*'+aKey.AliasOf+' '
  else if IsBareEmpty(aKey) then
    Result:=''
  else
    begin
    Result:=FlowText(aKey);
    // Only anchor and/or tag: a colon would become part of the anchor or tag.
    if (aKey is TYAMLScalar) and (TYAMLScalar(aKey).Value='') and (Result<>'')
       and not (Result[Length(Result)] in ['''','"']) then
      Result:=Result+' ';
    end;
end;


function TYAMLWriter.FlowText(aData: TYAMLData; aInSequence: Boolean): TYAMLString;
// Single line text for a node in flow style.

var
  I : Integer;
  lPlain : Boolean;
  lProps,lKey,lText : TYAMLString;
  lMap : TYAMLMapping;
  lVisible : TIndexArray;
  N : Integer;

begin
  if IsAlias(aData) then
    Exit('*'+aData.AliasOf);
  if aData is TYAMLScalar then
    begin
    Result:=FlowScalarText(TYAMLScalar(aData),True,False,lPlain);
    lProps:=NodeProperties(aData,lPlain);
    if (Result='') and (lProps='') and aInSequence then
      // An empty entry is not possible in a flow sequence.
      Result:='null'
    else if (lProps<>'') and (Result<>'') then
      Result:=lProps+' '+Result
    else
      Result:=lProps+Result;
    Exit;
    end;
  lProps:=NodeProperties(aData);
  if lProps<>'' then
    lProps:=lProps+' ';
  if aData is TYAMLMapping then
    begin
    lMap:=TYAMLMapping(aData);
    Result:='';
    lVisible:=VisibleItems(lMap);
    For N:=0 to High(lVisible) do
      begin
      I:=lVisible[N];
      if N>0 then
        Result:=Result+', ';
      lKey:=FlowKeyText(lMap.Key[i]);
      if IsBareEmpty(lMap[I]) then
        begin
        if lKey='' then
          Result:=Result+':'
        else if (lMap.Key[i] is TYAMLScalar) or IsAlias(lMap.Key[i]) then
          Result:=Result+TrimRight(lKey)
        else
          Result:=Result+lKey+':';
        end
      else
        begin
        lText:=FlowText(lMap[I]);
        Result:=Result+lKey+': '+lText;
        end;
      end;
    Result:=lProps+'{'+Result+'}';
    end
  else if aData is TYAMLDataList then
    begin
    Result:='';
    For I:=0 to aData.Count-1 do
      begin
      if I>0 then
        Result:=Result+', ';
      Result:=Result+FlowText(aData[I],True);
      end;
    Result:=lProps+'['+Result+']';
    end
  else
    Raise EYAMLWriter.CreateFmt(SErrCannotWrite,[aData.ClassName]);
end;


procedure TYAMLWriter.WriteFlowMultiLine(aData: TYAMLData; aIndent: Integer);
// Write a flow collection with every item on a separate line: needed when the items have comments.
// On entry, the current line is positioned to write the node. On exit, the closing bracket is written.

var
  I,lItemIndent : Integer;
  lMap : TYAMLMapping;
  lItem,lKey : TYAMLData;
  lIsMap : Boolean;
  lText : TYAMLString;
  lVisible : TIndexArray;
  N : Integer;

begin
  lIsMap:=aData is TYAMLMapping;
  lMap:=Nil;
  if lIsMap then
    lMap:=TYAMLMapping(aData);
  lText:=NodeProperties(aData);
  if lText<>'' then
    Emit(lText+' ');
  if lIsMap then
    Emit('{')
  else
    Emit('[');
  NewLine;
  lItemIndent:=aIndent+FIndent;
  lVisible:=VisibleItems(aData);
  For N:=0 to High(lVisible) do
    begin
    I:=lVisible[N];
    lItem:=aData.Items[I];
    lKey:=Nil;
    if lIsMap then
      begin
      lKey:=lMap.Key[i];
      WriteCommentsBefore(lKey,lItemIndent);
      if HasInline(lKey) and HasInline(lItem) then
        begin
        EmitIndent(lItemIndent);
        WriteInlineText(lKey.Comments.Inline,0);
        NewLine;
        end;
      end;
    WriteCommentsBefore(lItem,lItemIndent);
    EmitIndent(lItemIndent);
    if lIsMap then
      begin
      lText:=FlowKeyText(lKey);
      if IsBareEmpty(lItem) and (lText<>'') and (lKey is TYAMLScalar) then
        Emit(TrimRight(lText))
      else
        Emit(lText+':');
      end;
    if not (lIsMap and IsBareEmpty(lItem)) then
      begin
      if lIsMap then
        Emit(' ');
      if HasInnerComments(lItem) then
        WriteFlowMultiLine(lItem,lItemIndent)
      else
        Emit(FlowText(lItem,not lIsMap));
      end;
    if N<High(lVisible) then
      Emit(',');
    if HasInline(lItem) then
      WriteInlineComment(lItem)
    else if Assigned(lKey) then
      WriteInlineComment(lKey);
    NewLine;
    end;
  WriteCommentsAfter(aData,lItemIndent);
  EmitIndent(aIndent);
  if lIsMap then
    Emit('}')
  else
    Emit(']');
end;


function TYAMLWriter.IsBlockCollection(aData: TYAMLData): Boolean;
// Non-empty collection, to be written in block style.

begin
  Result:=False;
  if IsAlias(aData) or (aData.Count=0) then
    exit;
  if aData is TYAMLMapping then
    Result:=TYAMLMapping(aData).Kind=yckBlock
  else if aData is TYAMLSequence then
    Result:=TYAMLSequence(aData).Kind=yckBlock;
end;


function TYAMLWriter.SimpleKeyText(aKey: TYAMLData; out aText: TYAMLString): Boolean;
// Check if a key can be written as an implicit key: on a single line, max 1024 characters.

var
  lPlain : Boolean;
  lProps : TYAMLString;

begin
  aText:='';
  Result:=False;
  if IsAlias(aKey) then
    begin
    aText:='*'+aKey.AliasOf+' ';
    Exit(True);
    end;
  if aKey is TYAMLScalar then
    begin
    if (TYAMLScalar(aKey).Kind in [yskLiteral,yskFolded]) and CanBeBlockScalar(TYAMLScalar(aKey).Value) then
      exit;
    aText:=FlowScalarText(TYAMLScalar(aKey),False,False,lPlain,True);
    lProps:=NodeProperties(aKey,lPlain);
    if (lProps<>'') and (aText<>'') then
      aText:=lProps+' '+aText
    else if (lProps<>'') then
      // A colon can be part of an anchor name
      aText:=lProps+' '
    else
      aText:=lProps+aText;
    end
  else
    begin
    if IsBlockCollection(aKey) or HasInnerComments(aKey) then
      exit;
    aText:=FlowText(aKey);
    end;
  Result:=Length(aText)<=MaxSimpleKeyLength;
end;


function TYAMLWriter.ChildIndent(aData: TYAMLData; aContext: TWriteContext; aBase, aFreshColumn: Integer): Integer;
// Determine the indentation for the items of a block collection.

var
  lDelta : Integer;
  lIsSequence : Boolean;

begin
  lIsSequence:=aData is TYAMLSequence;
  if lIsSequence then
    lDelta:=TYAMLSequence(aData).SourceIndent
  else
    lDelta:=TYAMLMapping(aData).SourceIndent;
  if ywoIgnoreSourceFormat in FOptions then
    lDelta:=-1;
  Case aContext of
    wcRoot : Result:=0;
    wcFresh : Result:=aFreshColumn;
    wcIndicator :
      begin
      // Compact notation: at least indicator and space
      if lDelta<2 then
        lDelta:=FIndent;
      Result:=aBase+lDelta;
      end;
  else
    // wcValue
    if lIsSequence then
      begin
      if lDelta<0 then
        begin
        if ywoIndentlessSequences in FOptions then
          lDelta:=0
        else
          lDelta:=FIndent;
        end;
      end
    else if lDelta<1 then
      lDelta:=FIndent;
    Result:=aBase+lDelta;
  end;
end;


procedure TYAMLWriter.WriteMultiLineText(const aText: TYAMLString; aIndent: Integer);
// Write text. Continuation lines are indented.

var
  P,lStart : Integer;
  lFirst : Boolean;
  S : TYAMLString;

begin
  lStart:=1;
  lFirst:=True;
  Repeat
    P:=lStart;
    While (P<=Length(aText)) and (aText[P]<>#10) do
      Inc(P);
    S:=Copy(aText,lStart,P-lStart);
    if not lFirst then
      begin
      NewLine;
      if S<>'' then
        EmitIndent(aIndent);
      end;
    Emit(S);
    lFirst:=False;
    lStart:=P+1;
  until P>Length(aText);
end;


function TYAMLWriter.WriteBlockScalar(aScalar: TYAMLScalar; aContext: TWriteContext; aBase, aFreshColumn: Integer): Boolean;
// Write literal or folded scalar. Returns false if the scalar cannot be written as a block scalar.

var
  lValue,lBody,lHeader,lProps,S : TYAMLString;
  lContentIndent,lIndicator,I,P,lStart,lSourceIndent : Integer;
  lFolded,lNeedIndicator,lRootEmpty : Boolean;

begin
  Result:=False;
  lValue:=aScalar.Value;
  if not CanBeBlockScalar(lValue) then
    exit;
  // The indentation of a block scalar without text is not known. At the root, a following comment line
  // would become the text of the scalar.
  // This is avoided with an indentation indicator.
  lRootEmpty:=(aContext=wcRoot) and (Trim(lValue)='');
  // A folded scalar can only be written from its source text: write a literal otherwise.
  // If there are only line breaks, there is nothing to fold.
  lBody:=lValue;
  lFolded:=False;
  if (aScalar.Kind=yskFolded) and not (ywoIgnoreSourceFormat in FOptions) then
    begin
    if aScalar.SourceText<>'' then
      begin
      lFolded:=True;
      lBody:=aScalar.SourceText;
      end
    else
      lFolded:=(Trim(lValue)='') and (Pos(' ',lValue)=0) and (Pos(#9,lValue)=0);
    end;
  // Chomping
  if lValue='' then
    lHeader:=''
  else if lValue[Length(lValue)]<>#10 then
    lHeader:='-'
  else if (Length(lValue)=1) or (lValue[Length(lValue)-1]=#10) then
    lHeader:='+'
  else
    lHeader:='';
  // The last line break is written by writing the last line.
  if lFolded and (aScalar.SourceText<>'') then
    begin
    if (lHeader='+') and (lBody<>'') and (lBody[Length(lBody)]=#10) then
      SetLength(lBody,Length(lBody)-1);
    end
  else if (lBody<>'') and (lBody[Length(lBody)]=#10) then
    SetLength(lBody,Length(lBody)-1);
  // Indentation
  lSourceIndent:=aScalar.SourceIndent;
  if (ywoIgnoreSourceFormat in FOptions) or (lSourceIndent<1) or (lSourceIndent>9) then
    lSourceIndent:=FIndent;
  Case aContext of
    wcRoot : lContentIndent:=lSourceIndent;
    wcFresh : lContentIndent:=aFreshColumn;
  else
    lContentIndent:=aBase+lSourceIndent;
  end;
  // Indentation indicator is needed if the first non-empty line starts with a space
  I:=1;
  While (I<=Length(lBody)) and (lBody[I]=#10) do
    Inc(I);
  lNeedIndicator:=(I<=Length(lBody)) and (lBody[I]=' ');
  if lNeedIndicator then
    begin
    if (aContext=wcRoot) or (aBase<0) then
      exit;
    lIndicator:=lContentIndent-aBase;
    if (lIndicator<1) or (lIndicator>9) then
      exit;
    lHeader:=IntToStr(lIndicator)+lHeader;
    end
  else if lRootEmpty then
    // The indentation of the root node is -1: this makes column 1 the first column that is not text.
    lHeader:='2'+lHeader;
  if lFolded then
    lHeader:='>'+lHeader
  else
    lHeader:='|'+lHeader;
  Result:=True;
  lProps:=NodeProperties(aScalar,False);
  Separate(aFreshColumn);
  if lProps<>'' then
    Emit(lProps+' ');
  Emit(lHeader);
  WriteInlineComment(aScalar);
  NewLine;
  // Content
  if (lValue<>'') then
    begin
    lStart:=1;
    Repeat
      P:=lStart;
      While (P<=Length(lBody)) and (lBody[P]<>#10) do
        Inc(P);
      S:=Copy(lBody,lStart,P-lStart);
      if S<>'' then
        EmitIndent(lContentIndent);
      Emit(S);
      NewLine;
      lStart:=P+1;
    until P>Length(lBody);
    end;
  FAfterKeep:=(Pos('+',lHeader)>0);
end;


procedure TYAMLWriter.WriteScalar(aScalar: TYAMLScalar; aContext: TWriteContext; aBase, aFreshColumn: Integer);

var
  lText,lProps : TYAMLString;
  lPlain : Boolean;
  lIndent : Integer;

begin
  // A plain scalar with line breaks is written as a literal scalar, unless it was a plain scalar in the source.
  if (aScalar.Kind in [yskLiteral,yskFolded])
     or ((aScalar.Kind=yskPlain) and (Pos(#10,aScalar.Value)>0)
         and ((aScalar.SourceText='') or (ywoIgnoreSourceFormat in FOptions))) then
    if WriteBlockScalar(aScalar,aContext,aBase,aFreshColumn) then
      exit;
  lText:=FlowScalarText(aScalar,False,True,lPlain);
  lProps:=NodeProperties(aScalar,lPlain);
  if (lProps<>'') and (lText<>'') then
    lText:=lProps+' '+lText
  else
    lText:=lProps+lText;
  if lText<>'' then
    begin
    Separate(aFreshColumn);
    Case aContext of
      wcRoot : lIndent:=FIndent;
      wcFresh : lIndent:=aFreshColumn;
    else
      lIndent:=aBase+FIndent;
    end;
    WriteMultiLineText(lText,lIndent);
    end;
  WriteInlineComment(aScalar);
  if FLine<>'' then
    NewLine;
end;


procedure TYAMLWriter.WriteBlockHeader(aData: TYAMLData; aContext: TWriteContext; aBase, aIndent: Integer; aFirstBefore: Boolean);
// Prepare for writing the first item of a block collection.
// On exit, the current line is empty (the first item starts on a new line),
// or the first item can be written on the current line (compact notation).

var
  lProps : TYAMLString;

begin
  lProps:=NodeProperties(aData);
  if (lProps<>'') or HasInline(aData) or (FHeaderComment<>'') or aFirstBefore
     or ((FLine<>'') and (aContext<>wcIndicator)) then
    begin
    if lProps<>'' then
      begin
      // Properties on their own line must be indented deeper than the parent (indentless sequence).
      if (FLine='') and (aContext=wcFresh) and (aIndent<=aBase) then
        Separate(aBase+FIndent)
      else
        Separate(aIndent);
      Emit(lProps);
      end;
    WriteHeaderComment(aData,aIndent);
    if FLine<>'' then
      NewLine;
    end
  else if (aContext=wcIndicator) then
    // Compact notation
    EmitIndent(aIndent-aBase-1);
end;


procedure TYAMLWriter.WriteBlockMapping(aMapping: TYAMLMapping; aContext: TWriteContext; aBase, aFreshColumn: Integer);

var
  I,lIndent,lValueColumn : Integer;
  lKey,lValue : TYAMLData;
  lText : TYAMLString;
  lValueOnNextLine : Boolean;
  lVisible : TIndexArray;
  N : Integer;

begin
  lIndent:=ChildIndent(aMapping,aContext,aBase,aFreshColumn);
  WriteBlockHeader(aMapping,aContext,aBase,lIndent,HasBefore(aMapping.Key[0]));
  lVisible:=VisibleItems(aMapping);
  For N:=0 to High(lVisible) do
    begin
    I:=lVisible[N];
    lKey:=aMapping.Key[I];
    lValue:=aMapping.Items[I];
    WriteCommentsBefore(lKey,lIndent);
    if FLine='' then
      EmitIndent(lIndent);
    if SimpleKeyText(lKey,lText) then
      begin
      Emit(lText+':');
      // The value must be on a new line if there are comments between key and value.
      lValueOnNextLine:=HasBefore(lValue);
      if HasInline(lKey) then
        begin
        if IsBlockCollection(lValue) and not lValueOnNextLine then
          begin
          FHeaderComment:=lKey.Comments.Inline;
          FHeaderCommentColumn:=lKey.Comments.InlineColumn;
          end
        else
          begin
          WriteInlineComment(lKey);
          lValueOnNextLine:=not IsBareEmpty(lValue);
          end;
        end;
      if lValueOnNextLine then
        begin
        NewLine;
        if IsBlockCollection(lValue) then
          lValueColumn:=ChildIndent(lValue,wcValue,lIndent,0)
        else
          lValueColumn:=lIndent+FIndent;
        WriteCommentsBefore(lValue,lValueColumn);
        WriteNode(lValue,wcFresh,lIndent,lValueColumn);
        end
      else
        WriteNode(lValue,wcValue,lIndent,0);
      end
    else
      begin
      // Explicit key
      Emit('?');
      WriteNode(lKey,wcIndicator,lIndent,0);
      // An empty value can only be omitted if the next key does not start with ':'
      if (not (IsBareEmpty(lValue) and not lValue.HasComments))
         or ((N<High(lVisible)) and IsBareEmpty(aMapping.Key[lVisible[N+1]])) then
        begin
        WriteCommentsBefore(lValue,lIndent);
        EmitIndent(lIndent);
        Emit(':');
        WriteNode(lValue,wcIndicator,lIndent,0);
        end;
      end;
    end;
  WriteCommentsAfter(aMapping,lIndent);
end;


procedure TYAMLWriter.WriteBlockSequence(aSequence: TYAMLSequence; aContext: TWriteContext; aBase, aFreshColumn: Integer);

var
  I,lIndent : Integer;
  lItem : TYAMLData;

begin
  lIndent:=ChildIndent(aSequence,aContext,aBase,aFreshColumn);
  WriteBlockHeader(aSequence,aContext,aBase,lIndent,HasBefore(aSequence[0]));
  For I:=0 to aSequence.Count-1 do
    begin
    lItem:=aSequence[I];
    WriteCommentsBefore(lItem,lIndent);
    if FLine='' then
      EmitIndent(lIndent);
    Emit('-');
    WriteNode(lItem,wcIndicator,lIndent,0);
    end;
  WriteCommentsAfter(aSequence,lIndent);
end;


procedure TYAMLWriter.WriteNode(aData: TYAMLData; aContext: TWriteContext; aBase, aFreshColumn: Integer);

var
  lIndent : Integer;

begin
  if aData=Nil then
    Raise EYAMLWriter.CreateFmt(SErrCannotWrite,['Nil']);
  if IsAlias(aData) then
    begin
    Separate(aFreshColumn);
    Emit('*'+aData.AliasOf);
    WriteInlineComment(aData);
    NewLine;
    end
  else if aData is TYAMLScalar then
    WriteScalar(TYAMLScalar(aData),aContext,aBase,aFreshColumn)
  else if (aData is TYAMLMapping) or (aData is TYAMLSequence) then
    begin
    if FInProgressCount=Length(FInProgress) then
      SetLength(FInProgress,FInProgressCount+32);
    FInProgress[FInProgressCount]:=aData;
    Inc(FInProgressCount);
    if IsBlockCollection(aData) then
      begin
      if aData is TYAMLMapping then
        WriteBlockMapping(TYAMLMapping(aData),aContext,aBase,aFreshColumn)
      else
        WriteBlockSequence(TYAMLSequence(aData),aContext,aBase,aFreshColumn);
      end
    else
      begin
      // Flow style
      Separate(aFreshColumn);
      if HasInnerComments(aData) then
        begin
        Case aContext of
          wcRoot : lIndent:=0;
          wcFresh : lIndent:=aFreshColumn;
        else
          lIndent:=aBase+FIndent;
        end;
        WriteFlowMultiLine(aData,lIndent);
        end
      else
        Emit(FlowText(aData));
      WriteInlineComment(aData);
      NewLine;
      end;
    Dec(FInProgressCount);
    end
  else
    Raise EYAMLWriter.CreateFmt(SErrCannotWrite,[aData.ClassName]);
end;


procedure TYAMLWriter.WriteDocument(aDocument: TYAMLDocument; aFirst, aForceEnd: Boolean);

var
  lNeedStart : Boolean;
  lRoot : TYAMLData;
  I : Integer;
  S : TYAMLString;

begin
  FDoc:=aDocument;
  FAnchors.Clear;
  FInProgressCount:=0;
  FHeaderComment:='';
  lRoot:=Nil;
  if aDocument.Count>0 then
    lRoot:=aDocument[0];
  WriteCommentsBefore(aDocument,0);
  lNeedStart:=aDocument.ExplicitStart or (ywoExplicitDocumentStart in FOptions) or not (aFirst or FDocumentEnded)
              or not aDocument.Version.IsEmpty or (Length(aDocument.TagDirectives)>0)
              or (Length(aDocument.ReservedDirectives)>0)
              or (lRoot=Nil) or IsBareEmpty(lRoot);
  if not aDocument.Version.IsEmpty then
    begin
    Emit('%YAML '+aDocument.Version.ToString);
    NewLine;
    end;
  For I:=0 to Length(aDocument.TagDirectives)-1 do
    begin
    Emit('%TAG '+aDocument.TagDirectives[i].Handle+' '+UriEncode(aDocument.TagDirectives[i].Prefix));
    NewLine;
    end;
  For I:=0 to Length(aDocument.ReservedDirectives)-1 do
    begin
    S:=aDocument.ReservedDirectives[I];
    if (S='') or (S[1] in [' ',#9]) or (Pos(#10,S)>0) or (Pos(#13,S)>0) then
      Raise EYAMLWriter.CreateFmt(SErrInvalidDirective,[S]);
    Emit('%'+S);
    NewLine;
    end;
  if lNeedStart then
    Emit('---');
  if lRoot=Nil then
    NewLine
  else
    begin
    if HasBefore(lRoot) then
      WriteCommentsBefore(lRoot,0);
    WriteNode(lRoot,wcRoot,-1,0);
    end;
  if FLine<>'' then
    NewLine;
  WriteCommentsAfter(aDocument,0);
  FDocumentEnded:=aDocument.ExplicitEnd or aForceEnd or (ywoExplicitDocumentEnd in FOptions);
  if FDocumentEnded then
    begin
    Emit('...');
    NewLine;
    end;
  FDoc:=Nil;
end;


procedure TYAMLWriter.WriteStream(aStream: TYAMLStream);

var
  lDocs : TYAMLDocumentArray;
  I : Integer;
  lForceEnd : Boolean;
  lSaved : TYAMLString;

const
  UTF8BOM : TYAMLString = #$EF#$BB#$BF;

begin
  lSaved:=FLineBreak;
  try
    if not (ywoIgnoreSourceFormat in FOptions) then
      begin
      // Byte order mark and line breaks as in the text that was parsed.
      if aStream.ByteOrderMark then
        FStream.WriteBuffer(UTF8BOM[1],Length(UTF8BOM));
      if (aStream.LineBreak<>'') and not FLineBreakSet then
        FLineBreak:=aStream.LineBreak;
      end;
    lDocs:=aStream.Documents;
    For I:=0 to Length(lDocs)-1 do
      begin
      // Directives can only follow an explicit document end
      lForceEnd:=(I<Length(lDocs)-1)
                 and (not lDocs[I+1].Version.IsEmpty or (Length(lDocs[I+1].TagDirectives)>0)
                      or (Length(lDocs[I+1].ReservedDirectives)>0));
      WriteDocument(lDocs[i],I=0,lForceEnd);
      end;
    WriteCommentsAfter(aStream,0);
  finally
    FLineBreak:=lSaved;
  end;
end;


procedure TYAMLWriter.Write(aData: TYAMLData);

var
  lDoc : TYAMLDocument;

begin
  FLine:='';
  FAfterKeep:=False;
  if aData is TYAMLStream then
    WriteStream(TYAMLStream(aData))
  else if aData is TYAMLDocument then
    WriteDocument(TYAMLDocument(aData),True,False)
  else
    begin
    // Wrap in temporary document
    lDoc:=TYAMLDocument.Create;
    try
      lDoc.Add(aData);
      try
        WriteDocument(lDoc,True,False);
      finally
        lDoc.Extract(0);
      end;
    finally
      lDoc.Free;
    end;
    end;
end;

end.
