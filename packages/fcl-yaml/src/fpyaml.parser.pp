{
    This file is part of the Free Component Library
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    YAML Parser

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{
  The parser builds the YAML data (see fpyaml.data) from the events
  of the event parser (see fpyaml.events).

  - Plain scalars are resolved using the YAML 1.2.2 core schema.
  - Anchors, tags, styles, comments and blank lines are kept in the data,
    so the data can be written again with minimal changes (see fpyaml.writer).
  - An alias is represented by a copy of the anchored node, with the
    AliasOf property set to the anchor name.
}
unit fpyaml.parser;

{$mode ObjFPC}{$H+}

interface

uses
  {$IFDEF FPC_DOTTEDUNITS}
  System.SysUtils, System.DateUtils, System.Classes,
  {$ELSE}
  sysutils, dateutils, classes,
  {$ENDIF}
  fpyaml.scanner, fpyaml.events, fpyaml.data, fpyaml.types;

Type
  EYAMLParser = fpyaml.events.EYAMLParser;

  TYAMLParserOption = (
    // Do not resolve plain scalars that look like an ISO 8601 date/time to the timestamp tag:
    // timestamps are not part of the YAML 1.2 core schema, they are strings then.
    ypoNoTimestamps,
    // Do not attach comments and blank lines to the data.
    ypoSkipComments,
    // Extension, not YAML 1.2: documents that are flow collections can follow each other on separate lines,
    // without a --- marker in between. Use this to read JSON Lines / NDJSON.
    ypoFlowDocumentsByNewline,
    // Extension, not YAML 1.2: apply YAML 1.1 merge keys (<<: *alias or <<: [*a, *b]). The pairs of the merged
    // mappings are added to the mapping after the << pair; keys in the mapping itself win, then earlier mappings.
    // Without this option, << is an ordinary key, as the YAML 1.2 core schema says.
    ypoMergeKeys,
    // Extension, not YAML 1.2: resolve plain scalars with the YAML 1.1 notations: yes/no/on/off are booleans,
    // 0b1010, 0777 (octal), 1_000 are integers, 1_000.5 is a float. The text of the scalar is kept as written.
    // Not supported: y/n, sexagesimal numbers (1:30). Without this option, these are strings (or core integers).
    ypoYAML11Scalars,
    // An empty document (--- followed by nothing) has a null value, as the YAML 1.2 specification says.
    // Without this option, it has no value at all (Count is 0), as it always had.
    ypoEmptyDocumentIsNull
  );
  TYAMLParserOptions = set of TYAMLParserOption;

  { TYAMLParser }

  TYAMLParser = class(TObject)
  private
    FScanner : TYAMLScanner;
    FOwnsScanner : Boolean;
    FEvents : TYAMLEventParser;
    FStream : TStream;
    FAnchors : TStringList;
    FOptions: TYAMLParserOptions;
    FLastScalarEmpty : Boolean;  // the last scalar was an empty node without tag and anchor
    FMaxAliasNodes: Int64;
    FAliasNodes : Int64;
    // Comment handling
    FCommentIdx : Integer;
    FLeaf : TYAMLData;
    FLeafLine : Cardinal;
    // Columns of block collections being parsed
    FBlockColumns : Array of Integer;
    FBlockCount : Integer;
    // Collections being parsed
    FOpen : Array of TYAMLData;
    FOpenCount : Integer;
    function GetMaxDepth: Integer;
    procedure SetMaxDepth(aValue: Integer);
    procedure PushOpen(aNode : TYAMLData);
    procedure PushBlock(aColumn : Integer);
    procedure PopBlock;
    function ParentBlockColumn : Integer;
    procedure ClaimInlineComment(const aLimit : TYAMLPos);
    procedure SetLeaf(aNode : TYAMLData; aLine : Cardinal);
    procedure TakeCommentsBefore(aNode : TYAMLData; const aPos : TYAMLPos);
    procedure TakeCommentsAfter(aNode : TYAMLData; aColumn : Integer; const aLimit : TYAMLPos);
    procedure RegisterAnchor(const aAnchor : TYAMLString; aNode : TYAMLData);
    procedure SetNodeProperties(aNode : TYAMLData; const aEvent : TYAMLEvent);
  protected
    procedure Error(const aPos : TYAMLPos; const aMsg : String);
    procedure Error(const aPos : TYAMLPos; const aFmt : String; const aArgs: array of const);
    function GuessTagFromScalarValue(const aValue: TYAMLString; aKind: TYAMLScalarKind): TYAMLTagType; virtual;
    Function CreateScanner(aInput : TStream) : TYAMLScanner; virtual;
    function CreateYAMLData(aClass: TYAMLDataClass; aTag : TYAMLTagType = yttCustom): TYAMLData; virtual;
    function CreateDocument : TYAMLDocument;
    function CreateTagData : TYAMLTagData;
    function CreateStream: TYAMLStream;
    function CreateSequence(aKind : TYAMLCollectionKind) : TYAMLSequence;
    function CreateMapping(aKind : TYAMLCollectionKind) : TYAMLMapping;
    function CreateScalar(const aValue : TYAMLString; aTag : TYAMLTagType): TYAMLScalar; virtual;
    function ParseAlias(const aEvent : TYAMLEvent): TYAMLData; virtual;
    function ParseScalar(const aEvent : TYAMLEvent): TYAMLScalar; virtual;
    function ParseSequence(const aEvent : TYAMLEvent): TYAMLSequence; virtual;
    function ParseMapping(const aEvent : TYAMLEvent): TYAMLMapping; virtual;
    // Parse a node: scalar, alias, sequence or mapping.
    function ParseValue: TYAMLData; virtual;
    function ParseDocument: TYAMLDocument; virtual;
    function ParseSingleDocument(aStream: TYAMLStream): TYAMLDocument;
    Property Scanner : TYAMLScanner Read FScanner;
    Property Events : TYAMLEventParser Read FEvents;
  public
    Constructor Create(aScanner : TYAMLScanner; aOwnsScanner : Boolean = False);
    Constructor Create(aStream: TStream);
    Constructor Create(aInput: TStrings);
    Constructor Create(const aInput : array of string);
    Constructor Create(const aFileName : string);
    Destructor Destroy; override;
    Class function IsYamlFileName(const aFileName : string) : Boolean; inline;
    // Parse next document in the stream. Returns Nil if there are no more documents.
    function ParseSingleDocument: TYAMLDocument;
    // Parse all documents in the stream.
    Function Parse : TYAMLStream;
    Property Options : TYAMLParserOptions Read FOptions Write FOptions;
    // Maximum number of nodes that can be created by expanding aliases. Protects against
    // 'billion laughs' documents. 0 means no limit.
    Property MaxAliasNodes : Int64 Read FMaxAliasNodes Write FMaxAliasNodes;
    // Maximum nesting depth of collections (default DefaultMaxDepth). Deeper input is an error.
    // 0 means no limit: very deep input will then cause a stack overflow.
    Property MaxDepth : Integer Read GetMaxDepth Write SetMaxDepth;
  end;

Const
  DefaultMaxAliasNodes = 1000000;

// Parse a string, file or stream containing YAML. The caller must free the result.
function YAMLFromString(const aYAML : TYAMLString; aOptions : TYAMLParserOptions = []) : TYAMLStream;
function YAMLFromFile(const aFileName : String; aOptions : TYAMLParserOptions = []) : TYAMLStream;
function YAMLFromStream(aStream : TStream; aOptions : TYAMLParserOptions = []) : TYAMLStream;

implementation

uses fpyaml.strings;

resourcestring
  SErrRecursiveAlias = 'Alias "%s" refers to a node that contains the alias: recursive data is not supported.';
  SErrDuplicateMergeKey = 'A mapping can have only one merge key (<<).';
  SErrInvalidMergeValue = 'The value of a merge key (<<) must be a mapping or a sequence of mappings.';
  SErrInvalidMergeItem = 'An item of a merge key (<<) sequence must be a mapping.';

function YAMLFromStream(aStream : TStream; aOptions : TYAMLParserOptions = []) : TYAMLStream;

var
  P : TYAMLParser;

begin
  P:=TYAMLParser.Create(aStream);
  try
    P.Options:=aOptions;
    Result:=P.Parse;
  finally
    P.Free;
  end;
end;


function YAMLFromString(const aYAML : TYAMLString; aOptions : TYAMLParserOptions = []) : TYAMLStream;

var
  S : TStream;

begin
  S:=TMemoryStream.Create;
  try
    if aYAML<>'' then
      S.WriteBuffer(aYAML[1],Length(aYAML));
    S.Position:=0;
    Result:=YAMLFromStream(S,aOptions);
  finally
    S.Free;
  end;
end;


function YAMLFromFile(const aFileName : String; aOptions : TYAMLParserOptions = []) : TYAMLStream;

var
  S : TStream;

begin
  S:=TFileStream.Create(aFileName,fmOpenRead or fmShareDenyWrite);
  try
    Result:=YAMLFromStream(S,aOptions);
  finally
    S.Free;
  end;
end;


function CountNodes(aData : TYAMLData) : Int64;

var
  I : Integer;

begin
  Result:=1;
  if aData is TYAMLMapping then
    begin
    For I:=0 to aData.Count-1 do
      Result:=Result+CountNodes(TYAMLMapping(aData).Key[i])+CountNodes(aData.Items[i]);
    end
  else if aData is TYAMLDataList then
    For I:=0 to aData.Count-1 do
      Result:=Result+CountNodes(aData.Items[i]);
end;

{ TYAMLParser }

constructor TYAMLParser.create(aScanner: TYAMLScanner; aOwnsScanner: Boolean);

begin
  FScanner:=aScanner;
  FOwnsScanner:=aOwnsScanner;
  FEvents:=TYAMLEventParser.Create(FScanner,False);
  FAnchors:=TStringList.Create;
  FAnchors.CaseSensitive:=True;
  FAnchors.Sorted:=True;
  FAnchors.Duplicates:=dupError;
  // Anchor names must be compared as bytes, not with the rules of the current locale.
  FAnchors.UseLocale:=False;
  FMaxAliasNodes:=DefaultMaxAliasNodes;
end;


function TYAMLParser.GetMaxDepth: Integer;

begin
  Result:=FEvents.MaxDepth;
end;


procedure TYAMLParser.SetMaxDepth(aValue: Integer);

begin
  FEvents.MaxDepth:=aValue;
end;


procedure TYAMLParser.PushOpen(aNode: TYAMLData);

begin
  if FOpenCount=Length(FOpen) then
    SetLength(FOpen,FOpenCount+32);
  FOpen[FOpenCount]:=aNode;
  Inc(FOpenCount);
end;


constructor TYAMLParser.create(aStream: TStream);

begin
  Create(CreateScanner(aStream),True);
end;


constructor TYAMLParser.create(aInput: TStrings);

begin
  FStream:=TMemoryStream.Create;
  aInput.SaveToStream(FStream);
  FStream.Position:=0;
  Create(FStream);
end;


constructor TYAMLParser.create(const aInput: array of string);

var
  L : TStrings;

begin
  L:=TStringList.Create;
  try
    L.AddStrings(aInput);
    Create(L);
  finally
    L.Free;
  end;
end;


constructor TYAMLParser.create(const aFileName: string);

begin
  FStream:=TFileStream.Create(aFileName,fmOpenRead or fmShareDenyWrite);
  Create(FStream);
end;


destructor TYAMLParser.Destroy;

begin
  FreeAndNil(FAnchors);
  FreeAndNil(FEvents);
  if FOwnsScanner then
    FreeAndNil(FScanner);
  FreeAndNil(FStream);
  inherited Destroy;
end;


class function TYAMLParser.IsYamlFileName(const aFileName: string): Boolean;

begin
  Result:=fpyaml.types.IsYamlFileName(aFileName);
end;


function TYAMLParser.CreateScanner(aInput: TStream): TYAMLScanner;

begin
  Result:=TYAMLScanner.Create(aInput);
end;


procedure TYAMLParser.Error(const aPos: TYAMLPos; const aMsg: String);

var
  Err : EYAMLParser;

begin
  Err:=EYAMLParser.CreateFmt(SErrAtPosition,[aMsg,aPos.Line,aPos.Column]);
  Err.Pos:=aPos;
  Raise Err;
end;


procedure TYAMLParser.Error(const aPos: TYAMLPos; const aFmt: String; const aArgs: array of const);

begin
  Error(aPos,Format(aFmt,aArgs));
end;


function TYAMLParser.GuessTagFromScalarValue(const aValue : TYAMLString; aKind : TYAMLScalarKind): TYAMLTagType;

var
  D : TDateTime;
  lCore : TYAMLString;

begin
  // Only plain scalars are resolved
  if aKind<>yskPlain then
    Exit(yttString);
  if ypoYAML11Scalars in Options then
    Result:=YAML11ScalarType(aValue,lCore)
  else
    Result:=YAMLCoreScalarType(aValue);
  if (Result=yttString) and (not (ypoNoTimestamps in Options)) then
    if (Length(aValue)>=10) and (aValue[1] in ['0'..'9']) and (aValue[5]='-') and (aValue[8]='-')
       and (TryISO8601ToDate(aValue,D) or TryISOStrToDate(aValue,D) or TryISOStrToDateTime(aValue,D)) then
      Result:=yttTimeStamp;
end;


function TYAMLParser.CreateYAMLData(aClass : TYAMLDataClass; aTag : TYAMLTagType) : TYAMLData;

begin
  if aTag=yttCustom then
    Result:=aClass.Create
  else
    Result:=aClass.Create('',YAMLTagNames[aTag]);
end;


function TYAMLParser.CreateDocument : TYAMLDocument;

begin
  Result:=TYAMLDocument(CreateYAMLData(TYAMLDocument));
end;


function TYAMLParser.CreateTagData: TYAMLTagData;
begin
  Result:=TYAMLTagData(CreateYAMLData(TYAMLTagData));
end;


function TYAMLParser.CreateStream : TYAMLStream;

begin
  Result:=TYAMLStream(CreateYAMLData(TYAMLStream));
end;


function TYAMLParser.CreateSequence(aKind: TYAMLCollectionKind): TYAMLSequence;

begin
  Result:=TYAMLSequence(CreateYAMLData(TYAMLSequence));
  Result.Kind:=aKind;
end;


function TYAMLParser.CreateMapping(aKind: TYAMLCollectionKind): TYAMLMapping;

begin
  Result:=TYAMLMapping(CreateYAMLData(TYAMLMapping));
  Result.Kind:=aKind;
end;


function TYAMLParser.CreateScalar(const aValue: TYAMLString; aTag: TYAMLTagType): TYAMLScalar;

begin
  Result:=TYAMLScalar(CreateYAMLData(TYAMLScalar,aTag));
  Result.YAML11:=ypoYAML11Scalars in Options; // so that Value keeps the tag; ParseScalar sets it exactly
  Result.Value:=aValue;
end;

{ Comment handling:

  The scanner keeps a list of all comments and blank lines.
  - Comment lines before a node are attached to the node (Before).
  - A comment on the same line, after a scalar, alias or flow collection is attached to it (Inline).
  - Comment lines after the last item of a collection or document are attached to the collection (After).
}

procedure TYAMLParser.SetLeaf(aNode: TYAMLData; aLine: Cardinal);

begin
  if ypoSkipComments in Options then
    exit;
  FLeaf:=aNode;
  FLeafLine:=aLine;
end;


procedure TYAMLParser.ClaimInlineComment(const aLimit: TYAMLPos);

var
  C : TYAMLCommentData;

begin
  if FLeaf=Nil then
    exit;
  if (FCommentIdx<FScanner.CommentCount) then
    begin
    C:=FScanner.Comments[FCommentIdx];
    if C.Inline and (C.Position.Line=FLeafLine) then
      begin
      // Not yet reached: an empty node is between the leaf and its comment.
      if not C.Position.IsBefore(aLimit) then
        exit;
      // The node already has a comment from the line it started on ([ # comment): keep that as a comment line.
      if FLeaf.Comments.Inline<>'' then
        FLeaf.Comments.Before.Add(FLeaf.Comments.Inline);
      FLeaf.Comments.Inline:=C.Text;
      FLeaf.Comments.InlineColumn:=C.Position.Column;
      Inc(FCommentIdx);
      end;
    end;
  FLeaf:=Nil;
end;


procedure TYAMLParser.TakeCommentsBefore(aNode: TYAMLData; const aPos: TYAMLPos);

var
  C : TYAMLCommentData;

begin
  ClaimInlineComment(aPos);
  While (FCommentIdx<FScanner.CommentCount) do
    begin
    C:=FScanner.Comments[FCommentIdx];
    if not C.Position.IsBefore(aPos) then
      Break;
    if not (ypoSkipComments in Options) then
      begin
      if C.Inline and not (aNode.HasComments and (aNode.Comments.Inline<>'')) then
        begin
        aNode.Comments.Inline:=C.Text;
        aNode.Comments.InlineColumn:=C.Position.Column;
        end
      else
        aNode.Comments.Before.Add(C.Text);
      end;
    Inc(FCommentIdx);
    end;
end;


procedure TYAMLParser.TakeCommentsAfter(aNode: TYAMLData; aColumn: Integer; const aLimit: TYAMLPos);
// Attach all comments up to the last comment that is before aLimit and is indented at least to aColumn.

var
  C : TYAMLCommentData;
  I,lLast : Integer;

begin
  ClaimInlineComment(aLimit);
  lLast:=-1;
  I:=FCommentIdx;
  While (I<FScanner.CommentCount) do
    begin
    C:=FScanner.Comments[I];
    if not C.Position.IsBefore(aLimit) then
      Break;
    if (C.Text<>'') and (Integer(C.Position.Column)>=aColumn) then
      lLast:=I;
    Inc(I);
    end;
  While FCommentIdx<=lLast do
    begin
    if not (ypoSkipComments in Options) then
      aNode.Comments.After.Add(FScanner.Comments[FCommentIdx].Text);
    Inc(FCommentIdx);
    end;
end;


procedure TYAMLParser.PushBlock(aColumn: Integer);

begin
  if FBlockCount=Length(FBlockColumns) then
    SetLength(FBlockColumns,FBlockCount+32);
  FBlockColumns[FBlockCount]:=aColumn;
  Inc(FBlockCount);
end;


procedure TYAMLParser.PopBlock;

begin
  if FBlockCount>0 then
    Dec(FBlockCount);
end;


function TYAMLParser.ParentBlockColumn: Integer;

begin
  if FBlockCount=0 then
    Result:=0
  else
    Result:=FBlockColumns[FBlockCount-1];
end;


procedure TYAMLParser.RegisterAnchor(const aAnchor: TYAMLString; aNode: TYAMLData);

var
  Idx : Integer;

begin
  // An anchor can be redefined: aliases refer to the most recent definition.
  if FAnchors.Find(aAnchor,Idx) then
    FAnchors.Objects[Idx]:=aNode
  else
    FAnchors.AddObject(aAnchor,aNode);
end;


procedure TYAMLParser.SetNodeProperties(aNode: TYAMLData; const aEvent: TYAMLEvent);

begin
  aNode.SourceLine:=aEvent.ContentPos.Line;
  aNode.SourceColumn:=aEvent.ContentPos.Column;
  if (aEvent.Tag<>'') then
    begin
    aNode.TagExplicit:=True;
    // The non-specific tag ! forces the default type for the kind of node.
    if (aEvent.Tag<>'!') then
      aNode.Tag:=aEvent.Tag
    else if aNode is TYAMLScalar then
      aNode.Tag:=YAMLTagNames[yttString];
    end;
  if aEvent.Anchor<>'' then
    begin
    aNode.Anchor:=aEvent.Anchor;
    RegisterAnchor(aEvent.Anchor,aNode);
    end;
  if aEvent.Empty and (aEvent.EventType=yeScalar) then
    // There is nothing in the source for an empty node: comment lines belong to what follows.
    ClaimInlineComment(aEvent.StartPos)
  else
    TakeCommentsBefore(aNode,aEvent.StartPos);
end;


function TYAMLParser.ParseAlias(const aEvent: TYAMLEvent): TYAMLData;

var
  Idx,I : Integer;
  lTarget : TYAMLData;

begin
  if not FAnchors.Find(aEvent.Anchor,Idx) then
    Error(aEvent.StartPos,SErrUnknownAlias,[aEvent.Anchor]);
  lTarget:=TYAMLData(FAnchors.Objects[Idx]);
  // An alias is a copy of the node, so a node cannot contain itself.
  For I:=FOpenCount-1 downto 0 do
    if FOpen[I]=lTarget then
      Error(aEvent.StartPos,SErrRecursiveAlias,[aEvent.Anchor]);
  if FMaxAliasNodes>0 then
    begin
    FAliasNodes:=FAliasNodes+CountNodes(lTarget);
    if FAliasNodes>FMaxAliasNodes then
      Error(aEvent.StartPos,SErrAliasExpansionTooBig,[FMaxAliasNodes]);
    end;
  Result:=lTarget.Clone;
  Result.AliasOf:=aEvent.Anchor;
  Result.SourceLine:=aEvent.StartPos.Line;
  Result.SourceColumn:=aEvent.StartPos.Column;
  TakeCommentsBefore(Result,aEvent.StartPos);
  SetLeaf(Result,aEvent.EndPos.Line);
end;


function TYAMLParser.ParseScalar(const aEvent: TYAMLEvent): TYAMLScalar;

begin
  FLastScalarEmpty:=aEvent.Empty and (aEvent.Tag='') and (aEvent.Anchor='');
  if aEvent.Tag='' then
    Result:=CreateScalar(aEvent.Value,GuessTagFromScalarValue(aEvent.Value,aEvent.ScalarKind))
  else
    Result:=CreateScalar(aEvent.Value,yttString);
  Result.Kind:=aEvent.ScalarKind;
  Result.YAML11:=(ypoYAML11Scalars in Options) and (aEvent.Tag='') and (aEvent.ScalarKind=yskPlain);
  if (aEvent.ScalarKind=yskPlain) and (Pos(#10,aEvent.Value)>0) then
    // Multi-line plain scalar: remember that it was a plain scalar in the source.
    Result.SourceText:=aEvent.Value
  else
    Result.SourceText:=aEvent.Source;
  Result.SourceIndent:=aEvent.Indent;
  SetNodeProperties(Result,aEvent);
  if not aEvent.Empty then
    begin
    // For block scalars, a comment can only be on the header line.
    if aEvent.ScalarKind in [yskLiteral,yskFolded] then
      SetLeaf(Result,aEvent.ContentPos.Line)
    else
      SetLeaf(Result,aEvent.EndPos.Line);
    end
  else if (FLeaf=Nil) then
    // An empty node after an indicator (- # comment): the comment on that line belongs to the empty node.
    SetLeaf(Result,aEvent.StartPos.Line);
end;


function TYAMLParser.ParseSequence(const aEvent: TYAMLEvent): TYAMLSequence;

var
  lEnd : TYAMLEvent;
  lColumn : Integer;

begin
  Result:=CreateSequence(aEvent.CollectionKind);
  try
    SetNodeProperties(Result,aEvent);
    lColumn:=aEvent.ContentPos.Column;
    if (aEvent.CollectionKind=yckBlock) then
      begin
      if (FBlockCount>0) and (lColumn>=ParentBlockColumn) then
        Result.SourceIndent:=lColumn-ParentBlockColumn;
      PushBlock(lColumn);
      end;
    PushOpen(Result);
    While FEvents.Peek.EventType<>yeSequenceEnd do
      Result.Add(ParseValue);
    Dec(FOpenCount);
    lEnd:=FEvents.Next;
    if (aEvent.CollectionKind=yckBlock) then
      begin
      PopBlock;
      TakeCommentsAfter(Result,lColumn,lEnd.StartPos);
      end
    else
      begin
      TakeCommentsAfter(Result,0,lEnd.StartPos);
      SetLeaf(Result,lEnd.EndPos.Line);
      end;
  except
    Result.Free;
    Raise;
  end;
end;


function TYAMLParser.ParseMapping(const aEvent: TYAMLEvent): TYAMLMapping;

var
  lEnd : TYAMLEvent;
  lColumn : Integer;
  lKey,lValue,lErrNode : TYAMLData;
  lMergeError : TYAMLMergeError;
  lPos : TYAMLPos;

begin
  Result:=CreateMapping(aEvent.CollectionKind);
  try
    SetNodeProperties(Result,aEvent);
    lColumn:=aEvent.ContentPos.Column;
    if (aEvent.CollectionKind=yckBlock) then
      begin
      if (FBlockCount>0) and (lColumn>=ParentBlockColumn) then
        Result.SourceIndent:=lColumn-ParentBlockColumn;
      PushBlock(lColumn);
      end;
    PushOpen(Result);
    While FEvents.Peek.EventType<>yeMappingEnd do
      begin
      lKey:=ParseValue;
      try
        lValue:=ParseValue;
      except
        lKey.Free;
        Raise;
      end;
      Result.Add(lKey,lValue);
      end;
    Dec(FOpenCount);
    lEnd:=FEvents.Next;
    if ypoMergeKeys in FOptions then
      if not Result.ResolveMergeKeys(lErrNode,lMergeError) then
        begin
        lPos.Line:=lErrNode.SourceLine;
        lPos.Column:=lErrNode.SourceColumn;
        case lMergeError of
          ymeDuplicate : Error(lPos,SErrDuplicateMergeKey);
          ymeInvalidItem : Error(lPos,SErrInvalidMergeItem);
        else
          Error(lPos,SErrInvalidMergeValue);
        end;
        end;
    if (aEvent.CollectionKind=yckBlock) then
      begin
      PopBlock;
      TakeCommentsAfter(Result,lColumn,lEnd.StartPos);
      end
    else
      begin
      TakeCommentsAfter(Result,0,lEnd.StartPos);
      // A single pair mapping in a flow sequence has no end marker.
      if lEnd.EndPos.IsBefore(lEnd.StartPos) or (lEnd.EndPos.Column<>lEnd.StartPos.Column) then
        SetLeaf(Result,lEnd.EndPos.Line);
      end;
  except
    Result.Free;
    Raise;
  end;
end;


function TYAMLParser.ParseValue : TYAMLData;

var
  lEvent : TYAMLEvent;

begin
  Result:=Nil;
  lEvent:=FEvents.Next;
  case lEvent.EventType of
    yeAlias : Result:=ParseAlias(lEvent);
    yeScalar : Result:=ParseScalar(lEvent);
    yeSequenceStart : Result:=ParseSequence(lEvent);
    yeMappingStart : Result:=ParseMapping(lEvent);
  else
    Error(lEvent.StartPos,SErrUnexpectedEvent,[lEvent.ToString]);
  end;
end;


function TYAMLParser.ParseDocument : TYAMLDocument;

var
  lEvent : TYAMLEvent;
  lValue : TYAMLData;
  lEmpty : Boolean;

begin
  lEvent:=FEvents.Next;
  if lEvent.EventType<>yeDocumentStart then
    Error(lEvent.StartPos,SErrUnexpectedEvent,[lEvent.ToString]);
  Result:=CreateDocument;
  try
    Result.Version:=lEvent.Version;
    Result.TagDirectives:=lEvent.TagDirectives;
    Result.ReservedDirectives:=lEvent.ReservedDirectives;
    Result.ExplicitStart:=not lEvent.Implicit;
    Result.SourceLine:=lEvent.StartPos.Line;
    Result.SourceColumn:=lEvent.StartPos.Column;
    FAnchors.Clear;
    FBlockCount:=0;
    FOpenCount:=0;
    // Comments before the document. A comment at the end of a directive line is kept as a comment line.
    ClaimInlineComment(lEvent.ContentPos);
    While (FCommentIdx<FScanner.CommentCount) and FScanner.Comments[FCommentIdx].Position.IsBefore(lEvent.ContentPos) do
      begin
      if not (ypoSkipComments in Options) then
        Result.Comments.Before.Add(FScanner.Comments[FCommentIdx].Text);
      Inc(FCommentIdx);
      end;
    lValue:=ParseValue;
    lEmpty:=(lValue is TYAMLScalar) and FLastScalarEmpty;
    Result.Add(lValue);
    lEvent:=FEvents.Next;
    if lEvent.EventType<>yeDocumentEnd then
      Error(lEvent.StartPos,SErrUnexpectedEvent,[lEvent.ToString]);
    Result.ExplicitEnd:=not lEvent.Implicit;
    TakeCommentsAfter(Result,0,lEvent.StartPos);
    // Blank lines too
    ClaimInlineComment(lEvent.StartPos);
    While (FCommentIdx<FScanner.CommentCount) and FScanner.Comments[FCommentIdx].Position.IsBefore(lEvent.StartPos) do
      begin
      if not (ypoSkipComments in Options) then
        Result.Comments.After.Add(FScanner.Comments[FCommentIdx].Text);
      Inc(FCommentIdx);
      end;
    // An empty document has no value, unless the option says so. A comment on the empty node keeps the node.
    if lEmpty and not (ypoEmptyDocumentIsNull in Options) and not lValue.HasComments then
      begin
      if FLeaf=lValue then
        FLeaf:=Nil;
      Result.Delete(0);
      end;
  except
    Result.Free;
    Raise;
  end;
end;


function TYAMLParser.Parse: TYAMLStream;

var
  lDoc : TYAMLDocument;
  lDone : Boolean;

begin
  lDone:=False;
  Result:=CreateStream;
  try
    Result.ByteOrderMark:=FScanner.ByteOrderMark;
    Result.LineBreak:=FScanner.LineBreak;
    Repeat
      lDoc:=ParseSingleDocument(Result);
      lDone:=lDoc=Nil;
      if not lDone then
        Result.Add(lDoc);
    until lDone;
  except
    Result.Free;
    Raise;
  end;
end;


function TYAMLParser.ParseSingleDocument: TYAMLDocument;
begin
  Result:=ParseSingleDocument(Nil);
end;


function TYAMLParser.ParseSingleDocument(aStream : TYAMLStream): TYAMLDocument;

var
  lEvent : TYAMLEvent;
  lTag : TYAMLTagData;
  I : Integer;

begin
  Result:=Nil;
  FEvents.FlowDocumentsByNewline:=ypoFlowDocumentsByNewline in Options;
  lEvent:=FEvents.Peek;
  if lEvent.EventType=yeStreamStart then
    begin
    FEvents.Next;
    lEvent:=FEvents.Peek;
    end;
  if lEvent.EventType=yeStreamEnd then
    begin
    // Remaining comments belong to the stream.
    FLeaf:=Nil;
    While (FCommentIdx<FScanner.CommentCount) do
      begin
      if Assigned(aStream) and not (ypoSkipComments in Options) then
        aStream.Comments.After.Add(FScanner.Comments[FCommentIdx].Text);
      Inc(FCommentIdx);
      end;
    Exit;
    end;
  // For backwards compatibility, tag directives are also added to the stream.
  if Assigned(aStream) then
    For I:=0 to Length(lEvent.TagDirectives)-1 do
      begin
      lTag:=CreateTagData;
      lTag.Data:=lEvent.TagDirectives[i];
      aStream.Add(lTag);
      end;
  Result:=ParseDocument;
end;

end.
