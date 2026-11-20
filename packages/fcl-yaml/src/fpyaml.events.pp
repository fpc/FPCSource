{
    This file is part of the Free Component Library
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    YAML event parser: converts the scanner tokens to a stream of events.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{
  The event parser implements the YAML 1.2.2 grammar on top of the scanner tokens.
  It is a pull parser: it does not build any data in memory, and can be used
  to process huge YAML streams (SAX-like).

  The events (and their textual representation, see TYAMLEvent.ToString)
  are the ones used by the YAML test suite:
  https://github.com/yaml/yaml-test-suite
}
unit fpyaml.events;

{$mode ObjFPC}{$H+}
{$modeswitch advancedrecords}

interface

uses
  {$IFDEF FPC_DOTTEDUNITS}
  System.SysUtils, System.Classes,
  {$ELSE}
  sysutils, classes,
  {$ENDIF}
  fpyaml.types, fpyaml.scanner;

Type
  TYAMLEventType = (
    yeNone,
    yeStreamStart,
    yeStreamEnd,
    yeDocumentStart,
    yeDocumentEnd,
    yeAlias,
    yeScalar,
    yeSequenceStart,
    yeSequenceEnd,
    yeMappingStart,
    yeMappingEnd);

  { TYAMLEvent }

  TYAMLEvent = record
    EventType : TYAMLEventType;
    // Start of the node, including anchor and tag.
    StartPos : TYAMLPos;
    // Start of the node content
    ContentPos : TYAMLPos;
    EndPos : TYAMLPos;
    // Anchor name, for alias: name of the alias.
    Anchor : TYAMLString;
    // Explicit tag, fully resolved. Empty if there is no tag, '!' for the non-specific tag.
    Tag : TYAMLString;
    // Scalar value
    Value : TYAMLString;
    // Scalar source text, if available (see TYAMLTokenData.Source)
    Source : TYAMLString;
    ScalarKind : TYAMLScalarKind;
    // Block scalars: indentation of the content, relative to the parent block.
    Indent : Integer;
    CollectionKind : TYAMLCollectionKind;
    // Document start/end: no explicit --- or ... marker
    Implicit : Boolean;
    // Scalar: there is no actual scalar in the source (empty node)
    Empty : Boolean;
    // Document start: directives.
    Version : TYAMLVersion;
    TagDirectives : TYAMLTagArray;
    // Document start: directives other than %YAML and %TAG, as written but without the % : 'NAME parameters'
    ReservedDirectives : TYAMLStringArray;
    // Representation of the event as used in the YAML test suite.
    function ToString : TYAMLString;
  end;

  EYAMLParser = class(EYAML)
    Pos : TYAMLPos;
  end;

  { TYAMLEventParser }

  TYAMLEventParser = class(TObject)
  private
    type
      TParseState = (
        psStreamStart,
        psImplicitDocumentStart,
        psDocumentStart,
        psDocumentContent,
        psDocumentEnd,
        psBlockNode,
        psBlockSequenceFirstEntry,
        psBlockSequenceEntry,
        psIndentlessSequenceEntry,
        psBlockMappingFirstKey,
        psBlockMappingKey,
        psBlockMappingValue,
        psFlowSequenceFirstEntry,
        psFlowSequenceEntry,
        psFlowSequenceEntryMappingKey,
        psFlowSequenceEntryMappingValue,
        psFlowSequenceEntryMappingEnd,
        psFlowMappingFirstKey,
        psFlowMappingKey,
        psFlowMappingValue,
        psFlowMappingEmptyValue,
        psEnd);
  private
    FScanner : TYAMLScanner;
    FOwnsScanner : Boolean;
    FState : TParseState;
    FStates : Array of TParseState;
    FStateCount : Integer;
    FTagDirectives : TYAMLTagArray;
    FReservedDirectives : TYAMLStringArray;
    FHaveEvent : Boolean;
    FEvent : TYAMLEvent;
    // Previous document was ended with an explicit ... marker (or there is no previous document)
    FBareDocumentAllowed : Boolean;
    // Line of explicit document start marker, 0 if none or if a node was already seen.
    FDocStartLine : Cardinal;
    // End of the explicit document start marker
    FDocStartEnd : TYAMLPos;
    FFlowDocumentsByNewline : Boolean;
    // Line on which the flow collection that is the root node of the current document ended. 0 if none.
    FRootFlowEndLine : Cardinal;
    FMaxDepth : Integer;
    // Number of collections that are open
    FDepth : Integer;
    procedure PushState(aState : TParseState);
    function PopState : TParseState;
    function ResolveTag(const aToken : TYAMLTokenData) : TYAMLString;
    procedure ProcessDirectives(out aVersion : TYAMLVersion);
    function EmptyScalar(const aPos : TYAMLPos) : TYAMLEvent;
    function NewEvent(aType : TYAMLEventType; const aStart,aEnd : TYAMLPos) : TYAMLEvent;
    function ParseDocumentStart(aFirst : Boolean) : TYAMLEvent;
    function ParseDocumentContent : TYAMLEvent;
    function ParseDocumentEnd : TYAMLEvent;
    function ParseNode(aBlock, aIndentlessSequence : Boolean) : TYAMLEvent;
    function ParseBlockSequenceEntry(aFirst : Boolean) : TYAMLEvent;
    function ParseIndentlessSequenceEntry : TYAMLEvent;
    function ParseBlockMappingKey(aFirst : Boolean) : TYAMLEvent;
    function ParseBlockMappingValue : TYAMLEvent;
    function ParseFlowSequenceEntry(aFirst : Boolean) : TYAMLEvent;
    function ParseFlowSequenceEntryMappingKey : TYAMLEvent;
    function ParseFlowSequenceEntryMappingValue : TYAMLEvent;
    function ParseFlowSequenceEntryMappingEnd : TYAMLEvent;
    function ParseFlowMappingKey(aFirst : Boolean) : TYAMLEvent;
    function ParseFlowMappingValue(aEmpty : Boolean) : TYAMLEvent;
    function StateMachine : TYAMLEvent;
  protected
    procedure Error(const aPos : TYAMLPos; const aMsg : String);
    procedure Error(const aPos : TYAMLPos; const aFmt : String; const aArgs: array of const);
  public
    constructor Create(aScanner : TYAMLScanner; aOwnsScanner : Boolean = False);
    constructor Create(aStream : TStream);
    destructor Destroy; override;
    // Look at next event, without removing it.
    function Peek : TYAMLEvent;
    // Get next event. After the stream end event, the stream end event is returned again.
    function Next : TYAMLEvent;
    // No more events: stream end was returned.
    function Done : Boolean;
    property Scanner : TYAMLScanner Read FScanner;
    // Extension, not YAML 1.2: a document whose root node is a flow collection can be followed by
    // another such document on a later line, without a --- marker in between.
    // This allows to read JSON Lines / NDJSON. (Proposed for YAML 1.3 as RFC-0006).
    property FlowDocumentsByNewline : Boolean Read FFlowDocumentsByNewline Write FFlowDocumentsByNewline;
    // Maximum nesting depth of collections: deeper input is an error. 0 means no limit.
    // Code that handles the data recursively (such as TYAMLParser) needs a limit to be safe for untrusted input.
    property MaxDepth : Integer Read FMaxDepth Write FMaxDepth;
  end;

Const
  YAMLDefaultTagPrefix = 'tag:yaml.org,2002:';
  DefaultMaxDepth = 1000;

implementation

uses fpyaml.strings;

resourcestring
  SErrMaxDepthExceeded = 'Collections are nested deeper than the maximum of %d levels.';

{ TYAMLEvent }

function TYAMLEvent.ToString: TYAMLString;

  function Props : TYAMLString;
  begin
    Result:='';
    if Anchor<>'' then
      Result:=Result+' &'+Anchor;
    if Tag<>'' then
      Result:=Result+' <'+Tag+'>';
  end;

  function Escaped(const S : TYAMLString) : TYAMLString;
  var
    C : AnsiChar;
  begin
    Result:='';
    For C in S do
      Case C of
        '\' : Result:=Result+'\\';
        #0 : Result:=Result+'\0';
        #8 : Result:=Result+'\b';
        #9 : Result:=Result+'\t';
        #10 : Result:=Result+'\n';
        #13 : Result:=Result+'\r';
      else
        Result:=Result+C;
      end;
  end;

const
  Styles : Array[TYAMLScalarKind] of AnsiChar = (':','''','"','|','>');

begin
  Case EventType of
    yeStreamStart : Result:='+STR';
    yeStreamEnd : Result:='-STR';
    yeDocumentStart :
      if Implicit then
        Result:='+DOC'
      else
        Result:='+DOC ---';
    yeDocumentEnd :
      if Implicit then
        Result:='-DOC'
      else
        Result:='-DOC ...';
    yeAlias : Result:='=ALI *'+Anchor;
    yeScalar : Result:='=VAL'+Props+' '+Styles[ScalarKind]+Escaped(Value);
    yeSequenceStart :
      if CollectionKind=yckFlow then
        Result:='+SEQ []'+Props
      else
        Result:='+SEQ'+Props;
    yeSequenceEnd : Result:='-SEQ';
    yeMappingStart :
      if CollectionKind=yckFlow then
        Result:='+MAP {}'+Props
      else
        Result:='+MAP'+Props;
    yeMappingEnd : Result:='-MAP';
  else
    Result:='';
  end;
end;

{ TYAMLEventParser }

constructor TYAMLEventParser.Create(aScanner: TYAMLScanner; aOwnsScanner: Boolean);

begin
  FScanner:=aScanner;
  FOwnsScanner:=aOwnsScanner;
  FState:=psStreamStart;
  FBareDocumentAllowed:=True;
  FMaxDepth:=DefaultMaxDepth;
end;


constructor TYAMLEventParser.Create(aStream: TStream);

begin
  Create(TYAMLScanner.Create(aStream),True);
end;


destructor TYAMLEventParser.Destroy;

begin
  if FOwnsScanner then
    FreeAndNil(FScanner);
  inherited Destroy;
end;


procedure TYAMLEventParser.Error(const aPos: TYAMLPos; const aMsg: String);

var
  Err : EYAMLParser;

begin
  Err:=EYAMLParser.CreateFmt(SErrAtPosition,[aMsg,aPos.Line,aPos.Column]);
  Err.Pos:=aPos;
  Raise Err;
end;


procedure TYAMLEventParser.Error(const aPos: TYAMLPos; const aFmt: String; const aArgs: array of const);

begin
  Error(aPos,Format(aFmt,aArgs));
end;


function TYAMLEventParser.Peek: TYAMLEvent;

begin
  if not FHaveEvent then
    begin
    FEvent:=StateMachine;
    FHaveEvent:=True;
    Case FEvent.EventType of
      yeSequenceStart,
      yeMappingStart :
        begin
        Inc(FDepth);
        if (FMaxDepth>0) and (FDepth>FMaxDepth) then
          Error(FEvent.StartPos,SErrMaxDepthExceeded,[FMaxDepth]);
        end;
      yeSequenceEnd,
      yeMappingEnd :
        Dec(FDepth);
    else
      // Nothing to do
    end;
    end;
  Result:=FEvent;
end;


function TYAMLEventParser.Next: TYAMLEvent;

begin
  Result:=Peek;
  if FEvent.EventType<>yeStreamEnd then
    FHaveEvent:=False;
end;


function TYAMLEventParser.Done: Boolean;

begin
  Result:=FHaveEvent and (FEvent.EventType=yeStreamEnd);
end;


procedure TYAMLEventParser.PushState(aState: TParseState);

begin
  if FStateCount=Length(FStates) then
    SetLength(FStates,FStateCount+32);
  FStates[FStateCount]:=aState;
  Inc(FStateCount);
end;


function TYAMLEventParser.PopState: TParseState;

begin
  if FStateCount=0 then
    Exit(psEnd);
  Dec(FStateCount);
  Result:=FStates[FStateCount];
end;


function TYAMLEventParser.NewEvent(aType: TYAMLEventType; const aStart, aEnd: TYAMLPos): TYAMLEvent;

begin
  Result:=Default(TYAMLEvent);
  Result.EventType:=aType;
  Result.StartPos:=aStart;
  Result.ContentPos:=aStart;
  Result.EndPos:=aEnd;
end;


function TYAMLEventParser.EmptyScalar(const aPos: TYAMLPos): TYAMLEvent;

begin
  Result:=NewEvent(yeScalar,aPos,aPos);
  Result.ScalarKind:=yskPlain;
  Result.Empty:=True;
end;


function TYAMLEventParser.StateMachine: TYAMLEvent;

begin
  Case FState of
    psStreamStart :
      begin
      Result:=NewEvent(yeStreamStart,FScanner.Peek.beginpos,FScanner.Peek.beginpos);
      FState:=psImplicitDocumentStart;
      end;
    psImplicitDocumentStart : Result:=ParseDocumentStart(True);
    psDocumentStart : Result:=ParseDocumentStart(False);
    psDocumentContent : Result:=ParseDocumentContent;
    psDocumentEnd : Result:=ParseDocumentEnd;
    psBlockNode : Result:=ParseNode(True,False);
    psBlockSequenceFirstEntry : Result:=ParseBlockSequenceEntry(True);
    psBlockSequenceEntry : Result:=ParseBlockSequenceEntry(False);
    psIndentlessSequenceEntry : Result:=ParseIndentlessSequenceEntry;
    psBlockMappingFirstKey : Result:=ParseBlockMappingKey(True);
    psBlockMappingKey : Result:=ParseBlockMappingKey(False);
    psBlockMappingValue : Result:=ParseBlockMappingValue;
    psFlowSequenceFirstEntry : Result:=ParseFlowSequenceEntry(True);
    psFlowSequenceEntry : Result:=ParseFlowSequenceEntry(False);
    psFlowSequenceEntryMappingKey : Result:=ParseFlowSequenceEntryMappingKey;
    psFlowSequenceEntryMappingValue : Result:=ParseFlowSequenceEntryMappingValue;
    psFlowSequenceEntryMappingEnd : Result:=ParseFlowSequenceEntryMappingEnd;
    psFlowMappingFirstKey : Result:=ParseFlowMappingKey(True);
    psFlowMappingKey : Result:=ParseFlowMappingKey(False);
    psFlowMappingValue : Result:=ParseFlowMappingValue(False);
    psFlowMappingEmptyValue : Result:=ParseFlowMappingValue(True);
  else
    Result:=NewEvent(yeStreamEnd,FScanner.Peek.beginpos,FScanner.Peek.beginpos);
  end;
end;


procedure TYAMLEventParser.ProcessDirectives(out aVersion: TYAMLVersion);

var
  lToken : TYAMLTokenData;
  I,lCount : Integer;

begin
  aVersion:=Default(TYAMLVersion);
  FTagDirectives:=Nil;
  FReservedDirectives:=Nil;
  lCount:=0;
  lToken:=FScanner.Peek;
  While lToken.token in [ytVersionDirective,ytTagDirective,ytReservedDirective] do
    begin
    Case lToken.token of
    ytVersionDirective:
      begin
      if not aVersion.IsEmpty then
        Error(lToken.beginpos,SErrDoubleVersion,[lToken.value+'.'+lToken.value2,aVersion.ToString]);
      aVersion:=TYAMLVersion.Create(StrToIntDef(lToken.value,0),StrToIntDef(lToken.value2,0));
      if (aVersion.Major<>1) then
        Error(lToken.beginpos,SErrUnsupportedVersion,[aVersion.ToString]);
      end;
    ytTagDirective:
      begin
      For I:=0 to lCount-1 do
        if FTagDirectives[i].Handle=lToken.value then
          Error(lToken.beginpos,SErrDuplicateTagDirective,[lToken.value]);
      SetLength(FTagDirectives,lCount+1);
      FTagDirectives[lCount]:=TYAMLTag.Create(lToken.value,lToken.value2);
      Inc(lCount);
      end;
    else
      // Reserved directive: it has no meaning for us, but it is kept.
      I:=Length(FReservedDirectives);
      SetLength(FReservedDirectives,I+1);
      FReservedDirectives[I]:=lToken.value;
      if lToken.value2<>'' then
        FReservedDirectives[I]:=FReservedDirectives[I]+' '+lToken.value2;
    end;
    FScanner.ConsumeToken;
    lToken:=FScanner.Peek;
    end;
end;


function TYAMLEventParser.ResolveTag(const aToken: TYAMLTokenData): TYAMLString;

var
  I : Integer;

begin
  // Verbatim
  if aToken.value='' then
    Exit(aToken.value2);
  // Non-specific
  if (aToken.value='!') and (aToken.value2='') then
    Exit('!');
  For I:=0 to Length(FTagDirectives)-1 do
    if FTagDirectives[i].Handle=aToken.value then
      Exit(FTagDirectives[i].Prefix+aToken.value2);
  if aToken.value='!' then
    Result:='!'+aToken.value2
  else if aToken.value='!!' then
    Result:=YAMLDefaultTagPrefix+aToken.value2
  else
    Error(aToken.beginpos,SErrUndefinedTagHandle,[aToken.value]);
end;


function TYAMLEventParser.ParseDocumentStart(aFirst: Boolean): TYAMLEvent;

var
  lToken : TYAMLTokenData;
  lVersion : TYAMLVersion;

begin
  lToken:=FScanner.Peek;
  // Skip stray document end markers
  While lToken.token=ytDocumentEnd do
    begin
    FBareDocumentAllowed:=True;
    FScanner.ConsumeToken;
    lToken:=FScanner.Peek;
    end;
  FDocStartLine:=0;
  FRootFlowEndLine:=0;
  if lToken.token=ytEOF then
    begin
    Result:=NewEvent(yeStreamEnd,lToken.beginpos,lToken.endpos);
    FState:=psEnd;
    end
  else if FBareDocumentAllowed and
          not (lToken.token in [ytVersionDirective,ytTagDirective,ytReservedDirective,ytDocumentStart]) then
    begin
    // Bare document
    FTagDirectives:=Nil;
    Result:=NewEvent(yeDocumentStart,lToken.beginpos,lToken.beginpos);
    Result.Implicit:=True;
    PushState(psDocumentEnd);
    FState:=psBlockNode;
    end
  else
    begin
    if (lToken.token<>ytDocumentStart) and not FBareDocumentAllowed then
      begin
      if lToken.token in [ytVersionDirective,ytTagDirective,ytReservedDirective] then
        Error(lToken.beginpos,SErrDirectiveNotAllowed)
      else
        Error(lToken.beginpos,SErrExpectedDocumentStart);
      end;
    Result:=NewEvent(yeDocumentStart,lToken.beginpos,lToken.endpos);
    ProcessDirectives(lVersion);
    lToken:=FScanner.Peek;
    if (lToken.token<>ytDocumentStart) then
      Error(lToken.beginpos,SErrExpectedDocumentStart);
    Result.Version:=lVersion;
    Result.TagDirectives:=Copy(FTagDirectives);
    Result.ReservedDirectives:=Copy(FReservedDirectives);
    Result.ContentPos:=lToken.beginpos;
    Result.EndPos:=lToken.endpos;
    FDocStartLine:=lToken.beginpos.Line;
    FDocStartEnd:=lToken.endpos;
    FScanner.ConsumeToken;
    PushState(psDocumentEnd);
    FState:=psDocumentContent;
    end;
  if aFirst then ; // Silence compiler
end;


function TYAMLEventParser.ParseDocumentContent: TYAMLEvent;

var
  lToken : TYAMLTokenData;

begin
  lToken:=FScanner.Peek;
  if lToken.token in [ytVersionDirective,ytTagDirective,ytReservedDirective,ytDocumentStart,ytDocumentEnd,ytEOF] then
    begin
    FState:=PopState;
    // The empty node is after the document start marker, not on the line of the next token.
    Result:=EmptyScalar(FDocStartEnd);
    end
  else
    Result:=ParseNode(True,False);
end;


function TYAMLEventParser.ParseDocumentEnd: TYAMLEvent;

var
  lToken : TYAMLTokenData;
  lNextFlow : Boolean;

begin
  lNextFlow:=False;
  lToken:=FScanner.Peek;
  Result:=NewEvent(yeDocumentEnd,lToken.beginpos,lToken.beginpos);
  Result.Implicit:=True;
  if lToken.token=ytDocumentEnd then
    begin
    Result.EndPos:=lToken.endpos;
    Result.Implicit:=False;
    FScanner.ConsumeToken;
    end
  else if FFlowDocumentsByNewline and (FRootFlowEndLine>0)
          and (lToken.token in [ytFlowSequenceStart,ytFlowMappingStart])
          and (lToken.beginpos.Line>FRootFlowEndLine) then
    lNextFlow:=True
  else if not (lToken.token in [ytDocumentStart,ytEOF,ytVersionDirective,ytTagDirective,ytReservedDirective]) then
    Error(lToken.beginpos,SErrExpectedDocumentStart);
  FBareDocumentAllowed:=lNextFlow or not Result.Implicit;
  FTagDirectives:=Nil;
  FState:=psDocumentStart;
end;


function TYAMLEventParser.ParseNode(aBlock, aIndentlessSequence: Boolean): TYAMLEvent;

const
  ScalarKinds : Array[ytScalarPlain..ytScalarDouble] of TYAMLScalarKind
              = (yskPlain,yskLiteral,yskFolded,yskSingle,yskDouble);

var
  lToken : TYAMLTokenData;
  lAnchor,lTag : TYAMLString;
  lStart : TYAMLPos;
  lHaveAnchor,lHaveTag : Boolean;
  lDocStartLine : Cardinal;

begin
  lDocStartLine:=FDocStartLine;
  FDocStartLine:=0;
  lToken:=FScanner.Peek;
  if lToken.token=ytAlias then
    begin
    FState:=PopState;
    Result:=NewEvent(yeAlias,lToken.beginpos,lToken.endpos);
    Result.Anchor:=lToken.value;
    FScanner.ConsumeToken;
    Exit;
    end;
  lStart:=lToken.beginpos;
  lAnchor:='';
  lTag:='';
  lHaveAnchor:=False;
  lHaveTag:=False;
  While lToken.token in [ytAnchor,ytTag] do
    begin
    if lToken.token=ytAnchor then
      begin
      if lHaveAnchor then
        Error(lToken.beginpos,SErrDuplicateProperty);
      lHaveAnchor:=True;
      lAnchor:=lToken.value;
      end
    else
      begin
      if lHaveTag then
        Error(lToken.beginpos,SErrDuplicateProperty);
      lHaveTag:=True;
      lTag:=ResolveTag(lToken);
      end;
    FScanner.ConsumeToken;
    lToken:=FScanner.Peek;
    end;
  // A block collection cannot start on the --- line
  if (lDocStartLine<>0) and (lToken.token in [ytBlockMappingStart,ytBlockSequenceStart])
     and (lToken.beginpos.Line=lDocStartLine) then
    Error(lToken.beginpos,SErrBlockCollectionOnDocStartLine);
  if aIndentlessSequence and (lToken.token=ytBlockEntry) then
    begin
    Result:=NewEvent(yeSequenceStart,lStart,lToken.endpos);
    Result.CollectionKind:=yckBlock;
    FState:=psIndentlessSequenceEntry;
    end
  else
    Case lToken.token of
    ytScalarPlain..ytScalarDouble :
      begin
      FState:=PopState;
      Result:=NewEvent(yeScalar,lStart,lToken.endpos);
      Result.Value:=lToken.value;
      Result.Source:=lToken.source;
      Result.ScalarKind:=ScalarKinds[lToken.token];
      if lToken.token in [ytScalarLiteral,ytScalarFolded] then
        Result.Indent:=StrToIntDef(lToken.value2,0);
      FScanner.ConsumeToken;
      end;
    ytFlowSequenceStart :
      begin
      Result:=NewEvent(yeSequenceStart,lStart,lToken.endpos);
      Result.CollectionKind:=yckFlow;
      FState:=psFlowSequenceFirstEntry;
      end;
    ytFlowMappingStart :
      begin
      Result:=NewEvent(yeMappingStart,lStart,lToken.endpos);
      Result.CollectionKind:=yckFlow;
      FState:=psFlowMappingFirstKey;
      end;
    else
      if aBlock and (lToken.token=ytBlockSequenceStart) then
        begin
        Result:=NewEvent(yeSequenceStart,lStart,lToken.endpos);
        Result.CollectionKind:=yckBlock;
        FState:=psBlockSequenceFirstEntry;
        end
      else if aBlock and (lToken.token=ytBlockMappingStart) then
        begin
        Result:=NewEvent(yeMappingStart,lStart,lToken.endpos);
        Result.CollectionKind:=yckBlock;
        FState:=psBlockMappingFirstKey;
        end
      else if lHaveAnchor or lHaveTag then
        begin
        // Empty node with properties
        FState:=PopState;
        Result:=EmptyScalar(lStart);
        Result.EndPos:=lToken.beginpos;
        end
      else
        Error(lToken.beginpos,SErrExpectedNodeContent,[lToken.token.ToString]);
    end;
  Result.ContentPos:=lToken.beginpos;
  Result.Anchor:=lAnchor;
  Result.Tag:=lTag;
end;


function TYAMLEventParser.ParseBlockSequenceEntry(aFirst: Boolean): TYAMLEvent;

var
  lToken : TYAMLTokenData;
  lPos : TYAMLPos;

begin
  if aFirst then
    FScanner.ConsumeToken;
  lToken:=FScanner.Peek;
  if lToken.token=ytBlockEntry then
    begin
    lPos:=lToken.endpos;
    FScanner.ConsumeToken;
    lToken:=FScanner.Peek;
    if not (lToken.token in [ytBlockEntry,ytBlockEnd]) then
      begin
      PushState(psBlockSequenceEntry);
      Result:=ParseNode(True,False);
      end
    else
      begin
      FState:=psBlockSequenceEntry;
      Result:=EmptyScalar(lPos);
      end;
    end
  else if lToken.token=ytBlockEnd then
    begin
    FState:=PopState;
    Result:=NewEvent(yeSequenceEnd,lToken.beginpos,lToken.endpos);
    FScanner.ConsumeToken;
    end
  else
    Error(lToken.beginpos,SErrExpectedBlockEntry,[lToken.token.ToString]);
end;


function TYAMLEventParser.ParseIndentlessSequenceEntry: TYAMLEvent;

var
  lToken : TYAMLTokenData;
  lPos : TYAMLPos;

begin
  lToken:=FScanner.Peek;
  if lToken.token=ytBlockEntry then
    begin
    lPos:=lToken.endpos;
    FScanner.ConsumeToken;
    lToken:=FScanner.Peek;
    if not (lToken.token in [ytBlockEntry,ytKey,ytValue,ytBlockEnd]) then
      begin
      PushState(psIndentlessSequenceEntry);
      Result:=ParseNode(True,False);
      end
    else
      begin
      FState:=psIndentlessSequenceEntry;
      Result:=EmptyScalar(lPos);
      end;
    end
  else
    begin
    FState:=PopState;
    Result:=NewEvent(yeSequenceEnd,lToken.beginpos,lToken.beginpos);
    end;
end;


function TYAMLEventParser.ParseBlockMappingKey(aFirst: Boolean): TYAMLEvent;

var
  lToken : TYAMLTokenData;
  lPos : TYAMLPos;

begin
  if aFirst then
    FScanner.ConsumeToken;
  lToken:=FScanner.Peek;
  if lToken.token=ytKey then
    begin
    lPos:=lToken.endpos;
    FScanner.ConsumeToken;
    lToken:=FScanner.Peek;
    if not (lToken.token in [ytKey,ytValue,ytBlockEnd]) then
      begin
      PushState(psBlockMappingValue);
      Result:=ParseNode(True,True);
      end
    else
      begin
      FState:=psBlockMappingValue;
      Result:=EmptyScalar(lPos);
      end;
    end
  else if lToken.token=ytValue then
    begin
    // Empty key
    FState:=psBlockMappingValue;
    Result:=EmptyScalar(lToken.beginpos);
    end
  else if lToken.token=ytBlockEnd then
    begin
    FState:=PopState;
    Result:=NewEvent(yeMappingEnd,lToken.beginpos,lToken.endpos);
    FScanner.ConsumeToken;
    end
  else
    Error(lToken.beginpos,SErrExpectedKey,[lToken.token.ToString]);
end;


function TYAMLEventParser.ParseBlockMappingValue: TYAMLEvent;

var
  lToken : TYAMLTokenData;
  lPos : TYAMLPos;

begin
  lToken:=FScanner.Peek;
  if lToken.token=ytValue then
    begin
    lPos:=lToken.endpos;
    FScanner.ConsumeToken;
    lToken:=FScanner.Peek;
    if not (lToken.token in [ytKey,ytValue,ytBlockEnd]) then
      begin
      PushState(psBlockMappingKey);
      Result:=ParseNode(True,True);
      end
    else
      begin
      FState:=psBlockMappingKey;
      Result:=EmptyScalar(lPos);
      end;
    end
  else
    begin
    FState:=psBlockMappingKey;
    Result:=EmptyScalar(lToken.beginpos);
    end;
end;


function TYAMLEventParser.ParseFlowSequenceEntry(aFirst: Boolean): TYAMLEvent;

var
  lToken : TYAMLTokenData;

begin
  if aFirst then
    FScanner.ConsumeToken;
  lToken:=FScanner.Peek;
  if lToken.token<>ytFlowSequenceEnd then
    begin
    if not aFirst then
      begin
      if lToken.token=ytFlowEntry then
        begin
        FScanner.ConsumeToken;
        lToken:=FScanner.Peek;
        end
      else
        Error(lToken.beginpos,SErrExpectedFlowSeqEnd,[lToken.token.ToString]);
      end;
    if lToken.token in [ytKey,ytValue] then
      begin
      // Single pair mapping
      FState:=psFlowSequenceEntryMappingKey;
      Result:=NewEvent(yeMappingStart,lToken.beginpos,lToken.endpos);
      Result.CollectionKind:=yckFlow;
      if lToken.token=ytKey then
        FScanner.ConsumeToken;
      Exit;
      end
    else if lToken.token<>ytFlowSequenceEnd then
      begin
      PushState(psFlowSequenceEntry);
      Result:=ParseNode(False,False);
      Exit;
      end;
    end;
  FState:=PopState;
  if FState=psDocumentEnd then
    FRootFlowEndLine:=lToken.beginpos.Line;
  Result:=NewEvent(yeSequenceEnd,lToken.beginpos,lToken.endpos);
  FScanner.ConsumeToken;
end;


function TYAMLEventParser.ParseFlowSequenceEntryMappingKey: TYAMLEvent;

var
  lToken : TYAMLTokenData;

begin
  lToken:=FScanner.Peek;
  if not (lToken.token in [ytValue,ytFlowEntry,ytFlowSequenceEnd]) then
    begin
    PushState(psFlowSequenceEntryMappingValue);
    Result:=ParseNode(False,False);
    end
  else
    begin
    FState:=psFlowSequenceEntryMappingValue;
    Result:=EmptyScalar(lToken.beginpos);
    end;
end;


function TYAMLEventParser.ParseFlowSequenceEntryMappingValue: TYAMLEvent;

var
  lToken : TYAMLTokenData;
  lPos : TYAMLPos;

begin
  lToken:=FScanner.Peek;
  if lToken.token=ytValue then
    begin
    lPos:=lToken.endpos;
    FScanner.ConsumeToken;
    lToken:=FScanner.Peek;
    if not (lToken.token in [ytFlowEntry,ytFlowSequenceEnd]) then
      begin
      PushState(psFlowSequenceEntryMappingEnd);
      Result:=ParseNode(False,False);
      Exit;
      end;
    FState:=psFlowSequenceEntryMappingEnd;
    Result:=EmptyScalar(lPos);
    Exit;
    end;
  FState:=psFlowSequenceEntryMappingEnd;
  Result:=EmptyScalar(lToken.beginpos);
end;


function TYAMLEventParser.ParseFlowSequenceEntryMappingEnd: TYAMLEvent;

var
  lToken : TYAMLTokenData;

begin
  lToken:=FScanner.Peek;
  FState:=psFlowSequenceEntry;
  Result:=NewEvent(yeMappingEnd,lToken.beginpos,lToken.beginpos);
end;


function TYAMLEventParser.ParseFlowMappingKey(aFirst: Boolean): TYAMLEvent;

var
  lToken : TYAMLTokenData;
  lPos : TYAMLPos;

begin
  if aFirst then
    FScanner.ConsumeToken;
  lToken:=FScanner.Peek;
  if lToken.token<>ytFlowMappingEnd then
    begin
    if not aFirst then
      begin
      if lToken.token=ytFlowEntry then
        begin
        FScanner.ConsumeToken;
        lToken:=FScanner.Peek;
        end
      else
        Error(lToken.beginpos,SErrExpectedFlowMapEnd,[lToken.token.ToString]);
      end;
    if lToken.token=ytKey then
      begin
      lPos:=lToken.endpos;
      FScanner.ConsumeToken;
      lToken:=FScanner.Peek;
      if not (lToken.token in [ytValue,ytFlowEntry,ytFlowMappingEnd]) then
        begin
        PushState(psFlowMappingValue);
        Result:=ParseNode(False,False);
        end
      else
        begin
        FState:=psFlowMappingValue;
        Result:=EmptyScalar(lPos);
        end;
      Exit;
      end
    else if lToken.token=ytValue then
      begin
      // Empty key
      FState:=psFlowMappingValue;
      Result:=EmptyScalar(lToken.beginpos);
      Exit;
      end
    else if lToken.token<>ytFlowMappingEnd then
      begin
      PushState(psFlowMappingEmptyValue);
      Result:=ParseNode(False,False);
      Exit;
      end;
    end;
  FState:=PopState;
  if FState=psDocumentEnd then
    FRootFlowEndLine:=lToken.beginpos.Line;
  Result:=NewEvent(yeMappingEnd,lToken.beginpos,lToken.endpos);
  FScanner.ConsumeToken;
end;


function TYAMLEventParser.ParseFlowMappingValue(aEmpty: Boolean): TYAMLEvent;

var
  lToken : TYAMLTokenData;
  lPos : TYAMLPos;

begin
  lToken:=FScanner.Peek;
  if aEmpty then
    begin
    FState:=psFlowMappingKey;
    Exit(EmptyScalar(lToken.beginpos));
    end;
  if lToken.token=ytValue then
    begin
    lPos:=lToken.endpos;
    FScanner.ConsumeToken;
    lToken:=FScanner.Peek;
    if not (lToken.token in [ytFlowEntry,ytFlowMappingEnd]) then
      begin
      PushState(psFlowMappingKey);
      Exit(ParseNode(False,False));
      end;
    FState:=psFlowMappingKey;
    Exit(EmptyScalar(lPos));
    end;
  FState:=psFlowMappingKey;
  Result:=EmptyScalar(lToken.beginpos);
end;

end.
