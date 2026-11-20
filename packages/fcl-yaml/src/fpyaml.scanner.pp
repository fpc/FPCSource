{
    This file is part of the Free Component Library
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    YAML scanner

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{
  This unit takes some ideas from the libYAML C scanner:
  https://github.com/yaml/libyaml/

  The scanner implements YAML 1.2.2 (https://yaml.org/spec/1.2.2/) and is
  validated against the YAML test suite (https://github.com/yaml/yaml-test-suite).

  Besides tokens, the scanner records all comments and blank lines it
  encounters (see TYAMLScanner.Comments), so a parser can attach them to
  the data and write them back (comment round-tripping).
}
unit fpyaml.scanner;

{$mode ObjFPC}
{$H+}
{$modeswitch advancedrecords}
{$modeswitch typehelpers}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses System.SysUtils, System.TypInfo, System.Classes, System.Types, fpyaml.types;
{$ELSE}
uses sysutils, TypInfo, classes, types, fpyaml.types;
{$ENDIF}



type
  TYAMLString = AnsiString;

  { Line and column are 1-based. }
  TYAMLPos = record
    Line: Cardinal;
    Column: Cardinal;
    Constructor Create(const aLine, aColumn: Cardinal);
    // True if this position is before aPos
    function IsBefore(const aPos : TYAMLPos) : Boolean;
  end;
  { TYAMLKey }

  TYAMLKey = record
    Possible: Boolean;
    Required: Boolean;
    // Key is preceded by a tab in the indentation
    TabIndent : Boolean;
    TokenNumber: Cardinal;
    Position : TYAMLPos;
    // Byte offset in the input
    Offset : Integer;
    constructor Create (aPossible, aRequired : Boolean; aTokenNumber : Cardinal);
    function CheckPossibleAt(at : TYAMLPos) : Boolean;
  end;
  PYAMLKey = ^TYAMLKey;

  TYAMLKeyArray = Array of TYAMLKey;

  TYAMLToken = (
    ytNoToken,
    ytEOF,

    ytVersionDirective,
    ytTagDirective,
    ytReservedDirective,
    ytDocumentStart,
    ytDocumentEnd,

    ytAlias,
    ytAnchor,
    ytTag,

    ytScalarPlain,
    ytScalarLiteral,
    ytScalarFolded,
    ytScalarSingle,
    ytScalarDouble,

    ytBlockSequenceStart,
    ytBlockMappingStart,
    ytBlockEntry,
    ytBlockEnd,

    ytFlowSequenceStart,
    ytFlowSequenceEnd,
    ytFlowMappingStart,
    ytFlowMappingEnd,
    ytFlowEntry,

    ytKey,
    ytValue);

  { TYAMLTokenHelper }

  TYAMLTokenHelper = type helper for TYAMLToken
    function ToString : String;
  end;

  { TYAMLTokenData }

  TYAMLTokenData = record
    token : TYAMLToken;
    beginpos,
    endpos : TYAMLPos;
    // Scalar: value. Anchor/Alias: name. Tag: handle. Directives: name/handle/major version
    value : TYAMLString;
    // Tag: suffix. Directives: prefix/minor version. Block scalars: indentation of the content.
    value2 : TYAMLString;
    // Quoted scalars on a single line: the source text, including quotes.
    // Folded scalars: the source lines, without indentation.
    source : TYAMLString;
    constructor Create(aToken : TYAMLToken; aBegin,aEnd : TYAMLPos; aValue : TYAMLString=''; aValue2 : TYAMLString='');
    constructor Create(aToken : TYAMLToken; aPos : TYAMLPos);
  end;
  TYAMLTokenDataArray = Array of TYAMLTokenData;

  { A comment or a blank line in the source.
    A blank line has an empty text. }

  TYAMLCommentData = record
    Position : TYAMLPos;
    // Comment follows a token on the same line
    Inline : Boolean;
    // Comment text, including the # character. Empty for a blank line.
    Text : TYAMLString;
  end;
  TYAMLCommentDataArray = Array of TYAMLCommentData;

  { EYAMLScannerError }

  EYAMLScanner = class(EYAML)
    FPos: TYAMLPos;
  public
    constructor Create(const aPos: TYAMLPos; const aMessage: TYAMLString); overload;
    property Position : TYAMLPos Read FPos;
  end;


  { TYAMLScanner }

  TYAMLScanner = class
  private
    FSrc : TYAMLString;
    FLen : Integer;
    // Current position: byte index in FSrc (1-based), line (1-based), column (0-based).
    FPos : Integer;
    FLine : Integer;
    FCol : Integer;
    // Byte index of first character of current line.
    FLineStart : Integer;
    FCurrIndent: Integer;
    FAllowKey: Boolean;
    FDone : Boolean;
    // A token or comment was encountered on the current line
    FLineHasContent : Boolean;
    // Previous token was a block indicator ( - ? : )
    FAfterBlockIndicator : Boolean;
    // Whitespace before current token contains a tab that acts as indentation
    FTabBeforeToken : Boolean;
    // Previous token was a JSON-like node (quoted scalar, flow collection): allows adjacent value
    FAdjacentValue : Boolean;
    FFlowLevel: Integer;
    FConsumedTokens: Integer;
    // Queue
    FByteOrderMark : Boolean;
    FLineBreak : TYAMLString;
    // The queue is FTokens[FTokenHead..FTokenHead+FTokenCount-1]
    FTokens: TYAMLTokenDataArray;
    FTokenHead : Integer;
    FTokenCount : Integer;
    // Stack, 1 per flow level
    FKeys: TYAMLKeyArray;
    FFlowIsMap : Array of Boolean;
    FKeyCount : Integer;
    // No key below this index is possible / is a possible key that can expire.
    FFirstPossibleKey : Integer;
    FFirstExpiringKey : Integer;
    // Invalid character in the input: reported when the first token is requested.
    FInputError : TYAMLString;
    FInputErrorPos : TYAMLPos;
    // Stack
    FIndents: TIntegerDynArray;
    FIndentCount: Integer;
    // Comments
    FComments : TYAMLCommentDataArray;
    FCommentCount : Integer;
    function GetComment(aIndex : Integer): TYAMLCommentData;
  Protected
    // Error handling
    procedure Error(const aPos: TYAMLPos; const aMessage: TYAMLString); virtual;
    procedure Error(const aPos: TYAMLPos; const aFmt: TYAMLString; const aArgs : Array of const); virtual;
    // Character stream handling
    procedure SetSource(aInput : TStream);
    procedure ValidateSource;
    function GetEscapeChar: TYAMLString;
    Function CurrPos : TYAMLPos;
    function GetCurrChar: AnsiChar; inline;
    function GetNextChar: AnsiChar; inline;
    function PeekChar(aOffset : Integer) : AnsiChar; inline;
    function AtEOF : Boolean; inline;
    procedure Forward; inline;
    procedure Forward(aCount : Integer);
    procedure SkipBreak;
    function LeadingSpaces : Integer;
    function IsDocumentStart: Boolean;
    function IsDocumentEnd: Boolean;
    function IsCurrAlpha: Boolean;
    function IsCurrDigit: Boolean;
    function IsCurrBlank(AllowEOF: boolean=True): Boolean;
    function IsCurrBreak : Boolean; inline;
    function IsCurrBlankOrBreak : Boolean; inline;
    function IsNextBlank: Boolean;
    procedure CheckFlowIndent;
    procedure AddComment(const aPos : TYAMLPos; aInline : Boolean; const aText : TYAMLString);
    procedure ScanComment;
    procedure ScanToNextToken;
    // Actual scanning
    function ScanDirective: TYAMLTokenData;
    function ScanAnchorOrAlias(ATokenType: TYAMLToken): TYAMLTokenData;
    function ScanTag: TYAMLTokenData;
    function ScanTagUri(aVerbatim : Boolean): TYAMLString;
    function ScanBlockScalar(aFolded: Boolean): TYAMLTokenData;
    function ScanFlowScalar(AIsSingle: Boolean): TYAMLTokenData;
    function ScanFlowScalarBreaks : TYAMLString;
    function ScanPlainScalar: TYAMLTokenData;
    // Indent stack
    function PopIndent: Integer;
    procedure PushIndent(aIndent: Integer);
    procedure Indent(AColumn: Integer; ANumber: Integer; ATokenType: TYAMLToken; aPos: TYAMLPos);
    procedure Undent(AColumn: Integer);
    // Key stack
    procedure PushKey(aKey: TYAMLKey);
    function PeekKey: PYAMLKey;
    procedure PopKey;
    function CheckMoreTokensNeeded: Boolean;
    procedure CheckPossibleKeys;
    procedure RemoveSimpleKey;
    procedure SaveSimpleKey;
    // Token handling
    procedure MaybeGrowTokens;
    function FirstToken: TYAMLTokenData;
    procedure QueueToken(aToken: TYAMLTokenData);
    procedure InsertToken(aAtPos : Integer; aToken: TYAMLTokenData);
    procedure FetchMoreTokens;
    function FetchNextToken : Boolean;
    function RemoveFirstToken: TYAMLTokenData;
    procedure IncreaseFlowLevel(aIsMap : Boolean);
    procedure DecreaseFlowLevel;
    procedure HandleStreamStart;
    procedure HandleStreamEnd;
    procedure HandleDirective;
    procedure HandleDocumentIndicator(ATokenType: TYAMLToken);
    procedure HandleFlowCollectionStart(ATokenType: TYAMLToken);
    procedure HandleFlowCollectionEnd(ATokenType: TYAMLToken);
    procedure HandleFlowEntry;
    procedure HandleBlockEntry;
    procedure HandleKey;
    procedure HandleValue;
    procedure HandleAnchorOrAlias(ATokenType: TYAMLToken);
    procedure HandleTag;
    procedure HandleBlockScalar(aFolded: Boolean);
    procedure HandleFlowScalar(aSingle: Boolean);
    procedure HandlePlainScalar;
  public
    constructor Create(aInput: TStream);
    destructor Destroy; override;
    procedure ConsumeToken;
    function Peek: TYAMLTokenData;
    Function GetNextToken : TYAMLTokenData;
    function InFlowContext : Boolean;
    // Comments and blank lines encountered so far, in source order.
    property Comments[aIndex : Integer] : TYAMLCommentData read GetComment;
    property CommentCount : Integer Read FCommentCount;
    // The input started with a byte order mark.
    property ByteOrderMark : Boolean Read FByteOrderMark;
    // The first line break in the input: #10, #13#10 or #13. Empty if there is no line break.
    property LineBreak : TYAMLString Read FLineBreak;
  end;

implementation

uses fpyaml.strings;

resourcestring
  SErrInvalidControlChar = 'Control character #x%.2x is not allowed in a YAML stream.';
  SErrInvalidUTF8 = 'Invalid UTF-8: unexpected byte #x%.2x.';
  SErrInvalidNonCharacter = 'A Unicode non-character is not allowed in a YAML stream (byte #x%.2x).';

const
  MaxVersionDigitLength = 9;
  MaxSimpleKeyLength = 1024;
  TabChar = #9;
  WhiteSpace = [#32, #9];
  LineBreaks = [#10, #13];
  AlphaChars = ['A'..'Z', 'a'..'z', '0'..'9', '_', '-'];
  DigitChars = ['0'..'9'];
  NotScalarStartChars = ['-', '?', ':', ',', '[', ']', '{', '}', '#', '&', '*', '!', '|', '>', '''', '"', '%', '@', '`' ];
  URIChars = ['A'..'Z', 'a'..'z', '0'..'9', '-', '#', ';', '/', '?', ':', '@', '&', '=', '+', '$', ',', '_', '.', '!', '~', '*', '''', '(', ')', '[', ']', '%'];
  HexChars = ['A'..'F','a'..'f','0'..'9'];
  FlowIndicatorChars = [',', '[', ']', '{', '}'];

{ TYAMLPos }

constructor TYAMLPos.Create(const aLine, aColumn : Cardinal);

begin
  Line:=aLine;
  Column:=aColumn;
end;


function TYAMLPos.IsBefore(const aPos: TYAMLPos): Boolean;

begin
  Result:=(Line<aPos.Line) or ((Line=aPos.Line) and (Column<aPos.Column));
end;

{ TYAMLKey }

constructor TYAMLKey.Create(aPossible, aRequired: Boolean; aTokenNumber: Cardinal);

begin
  Possible:=aPossible;
  Required:=aRequired;
  TokenNumber:=aTokenNumber;
  TabIndent:=False;
  Offset:=0;
end;


function TYAMLKey.CheckPossibleAt(at: TYAMLPos): Boolean;

begin
  Result:=(Position.Line=at.Line) and ((at.Column-Position.Column) <= MaxSimpleKeyLength);
end;

{ TYAMLTokenHelper }

function TYAMLTokenHelper.ToString: String;
begin
  Result:=GetEnumName(TypeInfo(TYAMLToken),Ord(Self))
end;


{ TYAMLTokenData }

constructor TYAMLTokenData.Create(aToken: TYAMLToken; aBegin, aEnd: TYAMLPos; aValue: TYAMLString; aValue2 : TYAMLString='');

begin
  Token:=aToken;
  BeginPos:=aBegin;
  EndPos:=aEnd;
  Value:=aValue;
  Value2:=aValue2;
  Source:='';
end;


constructor TYAMLTokenData.Create(aToken: TYAMLToken; aPos: TYAMLPos);

begin
  Token:=aToken;
  BeginPos:=aPos;
  EndPos:=aPos;
  Value:='';
  Value2:='';
  Source:='';
end;

{ EYAMLScannerError }

constructor EYAMLScanner.Create(const aPos: TYAMLPos; const aMessage: TYAMLString);

begin
  inherited CreateFmt(SErrAtPosition,[aMessage,aPos.Line,aPos.Column]);
  FPos:=aPos;
end;


{ TYAMLScanner }

constructor TYAMLScanner.Create(aInput: TStream);

begin
  SetLength(FTokens,100);
  SetLength(FKeys,10);
  SetLength(FFlowIsMap,10);
  SetLength(FIndents,100);
  FTokenCount:=0;
  FConsumedTokens:=0;
  FFlowLevel:=0;
  FCurrIndent:=0;
  SetSource(aInput);
  HandleStreamStart;
end;


destructor TYAMLScanner.Destroy;

begin
  inherited Destroy;
end;


procedure TYAMLScanner.SetSource(aInput: TStream);
// Read the complete input, and convert it to UTF-8 if needed (YAML 1.2.2, 5.2: Character encodings).

  procedure SetRaw(const S : RawByteString);
  // Assign without codepage conversion
  begin
    FSrc:='';
    SetLength(FSrc,Length(S));
    if Length(S)>0 then
      Move(S[1],FSrc[1],Length(S));
  end;

  function GetByte(const S : RawByteString; aIndex : Integer) : Byte; inline;
  begin
    if aIndex<=Length(S) then
      Result:=Ord(S[aIndex])
    else
      Result:=$FF;
  end;

var
  lRaw : RawByteString;
  lSize : Int64;
  B1,B2,B3,B4 : Byte;
  lUnits : Integer; // 0 : UTF8, 2: UTF16, 4: UTF32
  lBigEndian : Boolean;
  lSkip,I,lCount,lChunk,lRead : Integer;
  U : UnicodeString;
  U4 : UCS4String;
  W : Word;
  C : Cardinal;

begin
  lRaw:='';
  if Assigned(aInput) then
    begin
    // Read until the end: the size of a stream is not always known (pipes, sockets).
    lSize:=0;
    lChunk:=64*1024;
    Repeat
      SetLength(lRaw,lSize+lChunk);
      lRead:=aInput.Read(lRaw[lSize+1],lChunk);
      if lRead>0 then
        Inc(lSize,lRead);
      if lChunk<lSize then
        lChunk:=lSize;
    until lRead<=0;
    SetLength(lRaw,lSize);
    end;
  B1:=GetByte(lRaw,1);
  B2:=GetByte(lRaw,2);
  B3:=GetByte(lRaw,3);
  B4:=GetByte(lRaw,4);
  lUnits:=0;
  lSkip:=0;
  lBigEndian:=False;
  if Length(lRaw)>=2 then
    begin
    if (Length(lRaw)>=4) and (B1=0) and (B2=0) and (B3=$FE) and (B4=$FF) then
      begin lUnits:=4; lBigEndian:=True; lSkip:=4; end
    else if (Length(lRaw)>=4) and (B1=0) and (B2=0) and (B3=0) then
      begin lUnits:=4; lBigEndian:=True; end
    else if (Length(lRaw)>=4) and (B1=$FF) and (B2=$FE) and (B3=0) and (B4=0) then
      begin lUnits:=4; lSkip:=4; end
    else if (Length(lRaw)>=4) and (B2=0) and (B3=0) and (B4=0) then
      lUnits:=4
    else if (B1=$FE) and (B2=$FF) then
      begin lUnits:=2; lBigEndian:=True; lSkip:=2; end
    else if (B1=0) then
      begin lUnits:=2; lBigEndian:=True; end
    else if (B1=$FF) and (B2=$FE) then
      begin lUnits:=2; lSkip:=2; end
    else if (B2=0) then
      lUnits:=2;
    end;
  Case lUnits of
  2 :
    begin
    lCount:=(Length(lRaw)-lSkip) div 2;
    U:='';
    SetLength(U,lCount);
    For I:=0 to lCount-1 do
      begin
      if lBigEndian then
        W:=(Ord(lRaw[lSkip+I*2+1]) shl 8) or Ord(lRaw[lSkip+I*2+2])
      else
        W:=(Ord(lRaw[lSkip+I*2+2]) shl 8) or Ord(lRaw[lSkip+I*2+1]);
      U[I+1]:=WideChar(W);
      end;
    SetRaw(UTF8Encode(U));
    end;
  4 :
    begin
    lCount:=(Length(lRaw)-lSkip) div 4;
    U4:=nil;
    SetLength(U4,lCount+1);
    For I:=0 to lCount-1 do
      begin
      if lBigEndian then
        C:=(Ord(lRaw[lSkip+I*4+1]) shl 24) or (Ord(lRaw[lSkip+I*4+2]) shl 16) or (Ord(lRaw[lSkip+I*4+3]) shl 8) or Ord(lRaw[lSkip+I*4+4])
      else
        C:=(Ord(lRaw[lSkip+I*4+4]) shl 24) or (Ord(lRaw[lSkip+I*4+3]) shl 16) or (Ord(lRaw[lSkip+I*4+2]) shl 8) or Ord(lRaw[lSkip+I*4+1]);
      U4[I]:=C;
      end;
    U4[lCount]:=0;
    SetRaw(UTF8Encode(UCS4StringToUnicodeString(U4)));
    end;
  else
    SetRaw(lRaw);
  end;
  FLen:=Length(FSrc);
  FPos:=1;
  FLine:=1;
  FCol:=0;
  FLineStart:=1;
  FByteOrderMark:=(lSkip>0);
  // Skip UTF-8 byte order mark
  if (FLen>=3) and (FSrc[1]=#$EF) and (FSrc[2]=#$BB) and (FSrc[3]=#$BF) then
    begin
    FPos:=4;
    FLineStart:=4;
    FByteOrderMark:=True;
    end;
  // Kind of line break used
  FLineBreak:='';
  I:=FPos;
  While (I<=FLen) and not (FSrc[I] in [#10,#13]) do
    Inc(I);
  if (I<=FLen) then
    begin
    if (FSrc[I]=#10) then
      FLineBreak:=#10
    else if (I<FLen) and (FSrc[I+1]=#10) then
      FLineBreak:=#13#10
    else
      FLineBreak:=#13;
    end;
  ValidateSource;
end;


procedure TYAMLScanner.ValidateSource;
{ YAML 1.2.2, 5.1: a stream consists of printable characters only:
    tab, line feed, carriage return, #x20-#x7E, #x85, #xA0-#xD7FF, #xE000-#xFFFD, #x10000-#x10FFFF.
  The input must be valid UTF-8.
  The first invalid character is remembered, the error is raised when the first token is requested. }

var
  P,lLine,lCol,N,J : Integer;
  B,B2 : Byte;
  lValid : Boolean;

  procedure Invalid(const aFmt : TYAMLString);
  begin
    FInputErrorPos:=TYAMLPos.Create(lLine,lCol+1);
    FInputError:=Format(aFmt,[B]);
  end;

begin
  FInputError:='';
  P:=FPos;
  lLine:=1;
  lCol:=0;
  While P<=FLen do
    begin
    B:=Ord(FSrc[P]);
    if B<$80 then
      begin
      if (B=10) or ((B=13) and not ((P<FLen) and (FSrc[P+1]=#10))) then
        begin
        Inc(lLine);
        lCol:=-1;
        end
      else if ((B<32) and not (B in [9,13])) or (B=$7F) then
        begin
        Invalid(SErrInvalidControlChar);
        exit;
        end;
      Inc(P);
      Inc(lCol);
      Continue;
      end;
    if (B>=$C2) and (B<=$DF) then
      N:=1
    else if (B>=$E0) and (B<=$EF) then
      N:=2
    else if (B>=$F0) and (B<=$F4) then
      N:=3
    else
      N:=0;
    lValid:=(N>0) and (P+N<=FLen);
    if lValid then
      For J:=1 to N do
        if (Ord(FSrc[P+J]) and $C0)<>$80 then
          lValid:=False;
    if lValid then
      begin
      B2:=Ord(FSrc[P+1]);
      Case B of
        // Overlong encoding
        $E0 : lValid:=(B2>=$A0);
        // UTF-16 surrogates
        $ED : lValid:=(B2<$A0);
        $F0 : lValid:=(B2>=$90);
        // Above #x10FFFF
        $F4 : lValid:=(B2<$90);
      end;
      end;
    if not lValid then
      begin
      Invalid(SErrInvalidUTF8);
      exit;
      end;
    // C1 control characters, except next line (#x85)
    if (B=$C2) and (B2<$A0) and (B2<>$85) then
      begin
      B:=B2;
      Invalid(SErrInvalidControlChar);
      exit;
      end;
    // #xFFFE, #xFFFF
    if (B=$EF) and (B2=$BF) and (Ord(FSrc[P+2])>=$BE) then
      begin
      Invalid(SErrInvalidNonCharacter);
      exit;
      end;
    Inc(P,N+1);
    Inc(lCol);
    end;
end;


function TYAMLScanner.GetComment(aIndex : Integer): TYAMLCommentData;

begin
  if (aIndex<0) or (aIndex>=FCommentCount) then
    Raise EListError.CreateFmt(SErrIndexOutOfBounds,[aIndex]);
  Result:=FComments[aIndex];
end;


function TYAMLScanner.CurrPos: TYAMLPos;

begin
  Result:=TYAMLPos.Create(FLine,FCol+1);
end;


function TYAMLScanner.AtEOF: Boolean;

begin
  Result:=FPos>FLen;
end;


function TYAMLScanner.GetCurrChar: AnsiChar;

begin
  if (FPos>FLen) then
    Result:=#0
  else
    Result:=FSrc[FPos];
end;


function TYAMLScanner.GetNextChar: AnsiChar;

begin
  if FPos>=FLen then
    Result:=#0
  else
    Result:=FSrc[FPos+1];
end;


function TYAMLScanner.PeekChar(aOffset: Integer): AnsiChar;

begin
  if (FPos+aOffset>FLen) then
    Result:=#0
  else
    Result:=FSrc[FPos+aOffset];
end;


procedure TYAMLScanner.Forward;

begin
  // Columns count characters, not bytes: do not count UTF-8 continuation bytes
  if (FPos<=FLen) then
    begin
    if (Ord(FSrc[FPos]) and $C0)<>$80 then
      Inc(FCol);
    Inc(FPos);
    end;
end;


procedure TYAMLScanner.Forward(aCount: Integer);

var
  I : Integer;

begin
  For I:=1 to aCount do
    Forward;
end;


procedure TYAMLScanner.SkipBreak;
// Skip CR, LF or CRLF

begin
  if (FPos>FLen) then
    exit;
  if (FSrc[FPos]=#13) and (FPos<FLen) and (FSrc[FPos+1]=#10) then
    Inc(FPos,2)
  else if FSrc[FPos] in LineBreaks then
    Inc(FPos)
  else
    exit;
  Inc(FLine);
  FCol:=0;
  FLineStart:=FPos;
  FLineHasContent:=False;
end;


function TYAMLScanner.LeadingSpaces: Integer;
// Number of indentation spaces of the current line.

var
  P : Integer;

begin
  P:=FLineStart;
  While (P<=FLen) and (FSrc[P]=' ') do
    Inc(P);
  Result:=P-FLineStart;
end;


function TYAMLScanner.IsNextBlank : Boolean;
// Next character is whitespace, linebreak or EOF.

begin
  Result:=(FPos>=FLen) or (FSrc[FPos+1] in WhiteSpace+LineBreaks);
end;


function TYAMLScanner.IsCurrBlank(AllowEOF: boolean=True) : Boolean;
// Current character is whitespace. If AllowEOF is true, line break and EOF count too.

begin
  if FPos>FLen then
    Result:=AllowEOF
  else if AllowEOF then
    Result:=FSrc[FPos] in WhiteSpace+LineBreaks
  else
    Result:=FSrc[FPos] in WhiteSpace;
end;


function TYAMLScanner.IsCurrBreak: Boolean;

begin
  Result:=(FPos<=FLen) and (FSrc[FPos] in LineBreaks);
end;


function TYAMLScanner.IsCurrBlankOrBreak: Boolean;

begin
  Result:=(FPos>FLen) or (FSrc[FPos] in WhiteSpace+LineBreaks);
end;


function TYAMLScanner.IsDocumentStart : Boolean;

begin
  Result:=(FCol=0)
          and (GetCurrChar='-')
          and (PeekChar(1)='-')
          and (PeekChar(2)='-')
          And ((FPos+3>FLen) or (FSrc[FPos+3] in WhiteSpace+LineBreaks));
end;


function TYAMLScanner.IsDocumentEnd : Boolean;

begin
  Result:=(FCol=0)
          and (GetCurrChar='.')
          and (PeekChar(1)='.')
          and (PeekChar(2)='.')
          And ((FPos+3>FLen) or (FSrc[FPos+3] in WhiteSpace+LineBreaks));
end;


procedure TYAMLScanner.IncreaseFlowLevel(aIsMap: Boolean);

var
  lKey: TYAMLKey;

begin
  lKey:=Default(TYAMLKey);
  PushKey(lKey);
  FFlowIsMap[FKeyCount-1]:=aIsMap;
  Inc(FFlowLevel);
end;


procedure TYAMLScanner.DecreaseFlowLevel;

begin
  if (FFlowLevel > 0) then
    begin
    Dec(FFlowLevel);
    PopKey;
    end;
end;


procedure TYAMLScanner.Error(const aPos: TYAMLPos; const aMessage: TYAMLString);

begin
  raise EYAMLScanner.Create(aPos,aMessage);
end;


procedure TYAMLScanner.Error(const aPos: TYAMLPos; const aFmt: TYAMLString; const aArgs: array of const);

begin
  Error(aPos,Format(aFmt,aArgs));
end;


function TYAMLScanner.RemoveFirstToken: TYAMLTokenData;

begin
  if FTokenCount=0 then
    Exit(TYAMLTokenData.Create(ytEOF,CurrPos));
  Result:=FTokens[FTokenHead];
  // Release the strings
  FTokens[FTokenHead]:=Default(TYAMLTokenData);
  Inc(FTokenHead);
  Dec(FTokenCount);
  if FTokenCount=0 then
    FTokenHead:=0;
end;


function TYAMLScanner.FirstToken: TYAMLTokenData;

begin
  if FTokenCount=0 then
    Result:=TYAMLTokenData.Create(ytEOF,CurrPos)
  else
    Result:=FTokens[FTokenHead];
end;


function TYAMLScanner.Peek: TYAMLTokenData;

begin
  FetchMoreTokens;
  Result:=FirstToken;
end;


function TYAMLScanner.GetNextToken: TYAMLTokenData;

begin
  Result:=Peek;
  ConsumeToken;
end;

function TYAMLScanner.InFlowContext: Boolean;
begin
  Result:=(FFlowLevel>0);
end;


procedure TYAMLScanner.ConsumeToken;

begin
  if FTokenCount=0 then
    exit;
  Inc(FConsumedTokens);
  RemoveFirstToken;
end;


procedure TYAMLScanner.FetchMoreTokens;

var
  lMore: Boolean;
begin
  Repeat
    // Check if we really need to get more tokens.
    lMore:=Not FDone;
    if lMore and (FTokenCount>0) then
      begin
      CheckPossibleKeys;
      lMore:=CheckMoreTokensNeeded;
      end;
    if lMore then
      FetchNextToken;
  until not lMore;
end;

function TYAMLScanner.CheckMoreTokensNeeded: Boolean;
// Check if we need more tokens to determine a key

begin
  // Keys of outer levels are older than keys of inner levels:
  // the first possible key is the one with the lowest token number.
  While (FFirstPossibleKey<FKeyCount) and not FKeys[FFirstPossibleKey].Possible do
    Inc(FFirstPossibleKey);
  Result:=(FFirstPossibleKey<FKeyCount) and (FKeys[FFirstPossibleKey].TokenNumber=FConsumedTokens);
end;

procedure TYAMLScanner.CheckPossibleKeys;

var
  i : Integer;
  lKey: PYAMLKey;
  lStale : Boolean;

begin
  { An implicit key is limited to a single line and has at most 1024 characters.
    Exception: keys in a flow mapping can span multiple lines, they do not expire.
    Keys of outer levels are older than keys of inner levels: if a key is still valid,
    the keys after it are valid too. }
  I:=FFirstExpiringKey;
  While I<FKeyCount do
    begin
    lKey:=@FKeys[i];
    if (not lKey^.Possible) or ((I>0) and FFlowIsMap[I]) then
      begin
      if I=FFirstExpiringKey then
        Inc(FFirstExpiringKey);
      Inc(I);
      Continue;
      end;
    lStale:=(lKey^.Position.Line<>FLine) or ((FCol+1-Integer(lKey^.Position.Column))>MaxSimpleKeyLength);
    if not lStale then
      Break;
    if (lKey^.Required) then
      Error(lkey^.Position,SErrMissingColonInKey);
    lKey^.Possible:=False;
    Inc(I);
    end;
end;


procedure TYAMLScanner.AddComment(const aPos: TYAMLPos; aInline: Boolean; const aText: TYAMLString);

begin
  if FCommentCount=Length(FComments) then
    SetLength(FComments,FCommentCount+(FCommentCount div 2)+16);
  FComments[FCommentCount].Position:=aPos;
  FComments[FCommentCount].Inline:=aInline;
  FComments[FCommentCount].Text:=aText;
  Inc(FCommentCount);
end;


procedure TYAMLScanner.ScanComment;
// On entry, we are on the # character. On exit, we are on the line break or EOF.

var
  lPos : TYAMLPos;
  lStart : Integer;

begin
  lPos:=CurrPos;
  lStart:=FPos;
  While (FPos<=FLen) and not (FSrc[FPos] in LineBreaks) do
    Forward;
  AddComment(lPos,FLineHasContent,Copy(FSrc,lStart,FPos-lStart));
  FLineHasContent:=True;
end;


procedure TYAMLScanner.ScanToNextToken;

var
  lIndentation : Boolean;

begin
  // Whitespace is indentation if it is at the start of the line or follows a block indicator.
  // Tabs are not allowed in indentation.
  lIndentation:=(FCol=0) or FAfterBlockIndicator;
  FTabBeforeToken:=False;
  While True do
    begin
    While (FPos<=FLen) and (FSrc[FPos] in WhiteSpace) do
      begin
      if (FSrc[FPos]=TabChar) and lIndentation then
        FTabBeforeToken:=True;
      Forward;
      end;
    // A comment must be preceded by whitespace.
    if (GetCurrChar='#') and ((FPos=FLineStart) or (FSrc[FPos-1] in WhiteSpace)) then
      ScanComment;
    if IsCurrBreak then
      begin
      if not FLineHasContent then
        AddComment(TYAMLPos.Create(FLine,1),False,'');
      SkipBreak;
      // In block mode, we can have a key now.
      if (FFlowLevel=0) then
        FAllowKey:=True;
      lIndentation:=True;
      FTabBeforeToken:=False;
      end
    else
      Break;
    end;
end;


procedure TYAMLScanner.CheckFlowIndent;
// Inside a flow collection, lines must be indented deeper than the surrounding block.

begin
  if (FFlowLevel>0) and (FCurrIndent>=0) and not FLineHasContent
     and (LeadingSpaces<=FCurrIndent) then
    Error(CurrPos,SErrBadIndentation);
end;


function TYAMLScanner.FetchNextToken: Boolean;

var
  lDone,lAdjacent : Boolean;
  C,C2 : AnsiChar;

begin
  Result:=True;
  if FInputError<>'' then
    Error(FInputErrorPos,FInputError);
  ScanToNextToken;
  CheckPossibleKeys;
  Undent(FCol);
  if AtEOF then
    begin
    HandleStreamEnd;
    exit(False);
    end;
  lAdjacent:=FAdjacentValue;
  FAdjacentValue:=False;
  C:=FSrc[FPos];
  C2:=GetNextChar;
  lDone:=FCol=0;
  if lDone then
    begin
    Case C of
    '%' : HandleDirective;
    '-' : begin
          lDone:=IsDocumentStart;
          if lDone then
            HandleDocumentIndicator(ytDocumentStart)
          end;
    '.' : begin
          lDone:=IsDocumentEnd;
          if lDone then
            HandleDocumentIndicator(ytDocumentEnd);
          end;
    else
      lDone:=False;
    end;
    end;
  if not lDone then
    begin
    CheckFlowIndent;
    lDone:=True;
    Case C of
    '[': HandleFlowCollectionStart(ytFlowSequenceStart);
    '{': HandleFlowCollectionStart(ytFlowMappingStart);
    ']': HandleFlowCollectionEnd(ytFlowSequenceEnd);
    '}': HandleFlowCollectionEnd(ytFlowMappingEnd);
    ',': HandleFlowEntry;
    '*': HandleAnchorOrAlias(ytAlias);
    '&': HandleAnchorOrAlias(ytAnchor);
    '!': HandleTag;
    '''': HandleFlowScalar(True);
    '"' : HandleFlowScalar(False);
    '-': if IsNextBlank then
           HandleBlockEntry
         else
           lDone:=False;
    '?': if IsNextBlank then
           HandleKey
         else
           lDone:=False;
    ':': if IsNextBlank or ((FFlowLevel>0) and (lAdjacent or (C2 in FlowIndicatorChars))) then
           HandleValue
         else
           lDone:=False;
    '|','>':
         begin
         lDone:=(FFlowLevel=0);
         if lDone then
           begin
           HandleBlockScalar(C='>');
           // We are on a new line, possibly after some indentation: nothing was seen on this line yet.
           FLineHasContent:=False;
           Exit;
           end;
         end;
    else
      lDone:=False;
    end;
    end;
  if not lDone then
    begin
    // Plain scalar: cannot start with an indicator, except - ? : when followed by a 'safe' character.
    if not (C in NotScalarStartChars)
       or ((C in ['-','?',':']) and not IsNextBlank and ((FFlowLevel=0) or not (C2 in FlowIndicatorChars))) then
      HandlePlainScalar
    else
      Error(CurrPos, SErrUnexpectedCharacter,[C]);
    end;
  FLineHasContent:=(FCol>0);
end;


procedure TYAMLScanner.MaybeGrowTokens;

Var
  lLen,I: Integer;

begin
  lLen:=Length(FTokens);
  if (FTokenHead+FTokenCount<lLen) then
    exit;
  if (FTokenHead>0) and (FTokenHead>=lLen div 2) then
    begin
    // Move the queue to the start of the array
    For I:=0 to FTokenCount-1 do
      begin
      FTokens[I]:=FTokens[FTokenHead+I];
      FTokens[FTokenHead+I]:=Default(TYAMLTokenData);
      end;
    FTokenHead:=0;
    end
  else
    SetLength(FTokens,lLen+(lLen div 2)+10);
end;


procedure TYAMLScanner.QueueToken(aToken : TYAMLTokenData);

begin
  MaybeGrowTokens;
  FTokens[FTokenHead+FTokenCount]:=aToken;
  Inc(FTokenCount);
end;


procedure TYAMLScanner.InsertToken(aAtPos: Integer; aToken: TYAMLTokenData);

var
  I : Integer;

begin
  MaybeGrowTokens;
  For I:=FTokenHead+FTokenCount downto FTokenHead+aAtpos+1 do
    FTokens[i]:=FTokens[i-1];
  FTokens[FTokenHead+aAtPos]:=aToken;
  Inc(FTokenCount);
end;


procedure TYAMLScanner.Undent(AColumn: Integer);
// aColumn is zero based.

begin
  if (FFlowLevel > 0) then
    Exit;
  while (FCurrIndent > AColumn) do
    begin
    QueueToken(TYAMLTokenData.Create(ytBlockEnd,CurrPos));
    FCurrIndent:=PopIndent;
    end;
end;


function TYAMLScanner.PopIndent: Integer;

begin
  if FIndentCount=0 then
    Result:=-1
  else
    begin
    Dec(FIndentCount);
    Result:=FIndents[FIndentCount];
    end;
end;

procedure TYAMLScanner.PushIndent(aIndent : Integer);

var
  lLen : Integer;

begin
  lLen:=Length(FIndents);
  if (FIndentCount=lLen) then
    SetLength(FIndents,lLen+(lLen div 2)+10);
  FIndents[FIndentCount]:=aIndent;
  Inc(FIndentCount);
end;


procedure TYAMLScanner.Indent(AColumn: Integer; ANumber: Integer; ATokenType: TYAMLToken; aPos: TYAMLPos);
// aColumn is zero based.

var
  lToken: TYAMLTokenData;

begin
  if (FFlowLevel > 0) then
    Exit;
  if (FCurrIndent>=AColumn) then
    Exit;
  PushIndent(FCurrIndent);
  FCurrIndent:=aColumn;
  //* Create a token and insert it into the queue. */
  Case ATokenType of
  ytBlockMappingStart,
  ytBlockSequenceStart:
     lToken:=TYAMLTokenData.Create(aTokenType, aPos);
  else
    raise EYAMLScanner.Create(aPos,'Unexpected token for indent');
  end;
  if (ANumber=-1) then
    QueueToken(lToken)
  else
    InsertToken(ANumber-FConsumedTokens,lToken);
end;


function TYAMLScanner.PeekKey: PYAMLKey;

begin
  if FKeyCount>0 then
    Result:=@FKeys[FKeyCount-1]
  else
    raise EYAMLScanner.Create(CurrPos,SErrNoSimpleKeyAvailable);
end;


procedure TYAMLScanner.RemoveSimpleKey;

var
  lKey: PYAMLKey;

begin
  lKey:=PeekKey;
  if (lKey^.Possible) and (lKey^.Required) then
    Error(lKey^.Position,SErrMissingColonInKey);
  lKey^.Possible:= False;
end;


procedure TYAMLScanner.SaveSimpleKey;

var
  lKey: PYAMLKey;
  lIsRequired: Boolean;

begin
  // in blockcontext, a key is required if the curr column is the indent level.
  lIsRequired:=(FFlowLevel=0) and (FCurrIndent=FCol);
  if (FAllowKey) then
    begin
    RemoveSimpleKey;
    lKey:=PeekKey;
    lKey^.Possible:=True;
    lKey^.Required:=lIsRequired;
    lKey^.TabIndent:=FTabBeforeToken;
    lKey^.TokenNumber:=FConsumedTokens + FTokenCount;
    lKey^.Position:=CurrPos;
    lKey^.Offset:=FPos;
    if FKeyCount-1<FFirstPossibleKey then
      FFirstPossibleKey:=FKeyCount-1;
    if FKeyCount-1<FFirstExpiringKey then
      FFirstExpiringKey:=FKeyCount-1;
    end;
end;


procedure TYAMLScanner.PushKey(aKey : TYAMLKey);

var
  lLen : Integer;

begin
  lLen:=Length(FKeys);
  if FKeyCount=lLen then
    begin
    SetLength(FKeys,lLen+10);
    SetLength(FFlowIsMap,lLen+10);
    end;
  FKeys[FKeyCount]:=aKey;
  FFlowIsMap[FKeyCount]:=False;
  Inc(FKeyCount);
end;


procedure TYAMLScanner.PopKey;

begin
  If FKeyCount>0 then
    Dec(FKeyCount);
  if FFirstPossibleKey>FKeyCount then
    FFirstPossibleKey:=FKeyCount;
  if FFirstExpiringKey>FKeyCount then
    FFirstExpiringKey:=FKeyCount;
end;


procedure TYAMLScanner.HandleStreamStart;

var
  lKey: TYAMLKey;

begin
  lKey:=Default(TYAMLKey);
  FCurrIndent:=-1;
  PushKey(lKey);
  FAllowKey:=True;
end;


procedure TYAMLScanner.HandleStreamEnd;

begin
  if FDone then
    exit;
  Undent(-1);
  RemoveSimpleKey;
  FAllowKey:=False;
  QueueToken(TYAMLTokenData.Create(ytEOF,CurrPos));
  FDone:=True;
end;


procedure TYAMLScanner.HandleDirective;

begin
  Undent(-1);
  RemoveSimpleKey;
  FAllowKey:=False;
  FAfterBlockIndicator:=False;
  QueueToken(ScanDirective);
end;


procedure TYAMLScanner.HandleDocumentIndicator(ATokenType: TYAMLToken);

var
  lPos1,lPos2: TYAMLPos;

begin
  Undent(-1);
  RemoveSimpleKey;
  FAllowKey:=False;
  FAfterBlockIndicator:=False;
  lPos1:=CurrPos;
  Forward(3);
  lPos2:=CurrPos;
  if aTokenType=ytDocumentEnd then
    begin
    // Only a comment can follow.
    While IsCurrBlank(False) do
      Forward;
    if not (IsCurrBlankOrBreak or ((GetCurrChar='#') and (FSrc[FPos-1] in WhiteSpace))) then
      Error(CurrPos,SErrTrailingAfterDocEnd);
    end;
  QueueToken(TYAMLtokenData.Create(aTokenType,lPos1,lPos2));
end;


procedure TYAMLScanner.HandleFlowCollectionStart(ATokenType: TYAMLToken);

var
  lPos1,lPos2: TYAMLPos;

begin
  SaveSimpleKey;
  IncreaseFlowLevel(aTokenType=ytFlowMappingStart);
  FAllowKey:=True;
  FAfterBlockIndicator:=False;
  lPos1:=CurrPos;
  Forward;
  lPos2:=CurrPos;
  QueueToken(TYAMLTokenData.Create(aTokenType,lPos1,lPos2))
end;


procedure TYAMLScanner.HandleFlowCollectionEnd(ATokenType: TYAMLToken);

var
  lPos1,lPos2: TYAMLPos;

begin
  RemoveSimpleKey;
  DecreaseFlowLevel;
  FAllowKey:=False;
  FAfterBlockIndicator:=False;
  FAdjacentValue:=True;
  lPos1:=CurrPos;
  Forward;
  lPos2:=CurrPos;
  QueueToken(TYAMLTokenData.Create(aTokenType,lPos1,lPos2));
end;


procedure TYAMLScanner.HandleFlowEntry;

var
  lPos1,lPos2: TYAMLPos;

begin
  RemoveSimpleKey;
  FAllowKey:=True;
  FAfterBlockIndicator:=False;
  lPos1:=CurrPos;
  Forward;
  lPos2:=CurrPos;
  QueueToken(TYAMLTokenData.Create(ytFlowEntry,lPos1,lPos2));
end;


procedure TYAMLScanner.HandleBlockEntry;

var
  lPos1,lPos2 : TYAMLPos;

begin
  if (FFlowLevel > 0) then
    Error(CurrPos,SErrUnexpectedBlockEntry);
  if (not FAllowKey) then
    Error(CurrPos,SErrUnexpectedBlockEntry);
  if FTabBeforeToken then
    Error(CurrPos,SErrUnexpectedTab);
  Indent(FCol,-1,ytBlockSequenceStart,CurrPos);
  RemoveSimpleKey;
  FAllowKey:=True;
  FAfterBlockIndicator:=True;
  lPos1:=CurrPos;
  Forward;
  lPos2:=CurrPos;
  QueueToken(TYAMLTokenData.Create(ytBlockEntry,lPos1,lpos2));
end;


procedure TYAMLScanner.HandleKey;

var
  lPos1,lPos2: TYAMLPos;

begin
  if (FFlowLevel=0) then
    begin
    //* Check if we are allowed to start a new key (not necessary simple). */
    if (not FAllowKey) then
      Error(CurrPos, SErrMappingKeysAreNotAllowedInBlockContext);
    if FTabBeforeToken then
      Error(CurrPos,SErrUnexpectedTab);
    Indent(FCol, -1, ytBlockMappingStart, CurrPos);
    end;
  RemoveSimpleKey;
  FAllowKey:=(FFlowLevel=0);
  FAfterBlockIndicator:=(FFlowLevel=0);
  lPos1:=CurrPos;
  Forward;
  lPos2:=CurrPos;
  QueueToken(TYAMLTokenData.Create(ytKey,lPos1,lPos2));
end;


procedure TYAMLScanner.HandleValue;

var
  lPos1,lPos2 : TYAMLPos;
  lKey: PYAMLKey;

begin
  lKey:=PeekKey;
  if (lKey^.Possible) then
    begin
    With lKey^ do
      begin
      if (FFlowLevel=0) and TabIndent then
        Error(Position,SErrUnexpectedTab);
      InsertToken(TokenNumber - FConsumedTokens, TYAMLTokenData.Create(ytKey,Position));
      Indent(Position.Column-1, TokenNumber,ytBlockMappingStart, Position);
      end;
    lKey^.Possible:=False;
    // A simple key cannot follow another simple key
    FAllowKey:=False;
    end
  else
    begin
    if (FFlowLevel=0) then
      begin
      if (not FAllowKey) then
        Error(CurrPos, SErrMappingValuesNotAllowedInThisContext);
      if FTabBeforeToken then
        Error(CurrPos,SErrUnexpectedTab);
      Indent(FCol, -1, ytBlockMappingStart,CurrPos);
      end;
    FAllowKey:=(FFlowLevel=0);
    end;
  FAfterBlockIndicator:=(FFlowLevel=0);
  lPos1:=CurrPos;
  Forward;
  lPos2:=CurrPos;
  QueueToken(TYAMLTokenData.Create(ytValue,lPos1,lPos2));
end;


procedure TYAMLScanner.HandleAnchorOrAlias(ATokenType: TYAMLToken);

begin
  SaveSimpleKey;
  FAllowKey:=False;
  FAfterBlockIndicator:=False;
  QueueToken(ScanAnchorOrAlias(ATokenType));
end;


procedure TYAMLScanner.HandleTag;

begin
  SaveSimpleKey;
  FAllowKey:=False;
  FAfterBlockIndicator:=False;
  QueueToken(ScanTag);
end;


procedure TYAMLScanner.HandleBlockScalar(aFolded: Boolean);

begin
  RemoveSimpleKey;
  FAllowKey:=True;
  FAfterBlockIndicator:=False;
  QueueToken(ScanBlockScalar(aFolded));
end;


procedure TYAMLScanner.HandleFlowScalar(aSingle: Boolean);

begin
  SaveSimpleKey;
  FAllowKey:=False;
  FAfterBlockIndicator:=False;
  FAdjacentValue:=True;
  QueueToken(ScanFlowScalar(aSingle));
end;


procedure TYAMLScanner.HandlePlainScalar;

begin
  SaveSimpleKey;
  FAllowKey:=False;
  FAfterBlockIndicator:=False;
  QueueToken(ScanPlainScalar);
end;


function TYAMLScanner.IsCurrAlpha: Boolean;

begin
  Result:=(FPos<=FLen) and (FSrc[FPos] in AlphaChars);
end;


function TYAMLScanner.IsCurrDigit: Boolean;

begin
  Result:=(FPos<=FLen) and (FSrc[FPos] in DigitChars);
end;


function TYAMLScanner.ScanDirective: TYAMLTokenData;

  Function ScanNumber : TYAMLString;

  var
    lStart: Integer;

  begin
    lStart:=FPos;
    while IsCurrDigit do
      Forward;
    if (FPos-lStart>MaxVersionDigitLength) then
      Error(CurrPos, SErrVersionNumberTooLong);
    Result:=Copy(FSrc,lStart,FPos-lStart);
    if (Result='') then
      Error(CurrPos, SErrInvalidVersionNumber, [GetCurrChar]);
  end;

  Procedure SkipBlanks(aRequired : Boolean);

  begin
    if aRequired and not IsCurrBlank(False) then
      Error(CurrPos, SErrUnexpectedCharInDirectiveValue);
    While IsCurrBlank(False) do
      Forward;
  end;

var
  lPos1 : TYAMLPos;
  lStart : Integer;
  lName,lValue,lValue2 : TYAMLString;

begin
  lPos1:=CurrPos;
  Forward;
  lStart:=FPos;
  while not IsCurrBlankOrBreak do
    Forward;
  lName:=Copy(FSrc,lStart,FPos-lStart);
  if (lName='') then
    Error(lPos1, SErrMissingDirectiveName);
  Case lName of
  'YAML':
    begin
    SkipBlanks(True);
    lValue:=ScanNumber;
    if (GetCurrChar<>'.') then
      Error(CurrPos, SErrInvalidCharacterInVersion, [GetCurrChar]);
    Forward;
    lValue2:=ScanNumber;
    if not IsCurrBlankOrBreak then
      Error(CurrPos, SErrInvalidCharacterInVersion, [GetCurrChar]);
    Result:=TYAMLTokenData.Create(ytVersionDirective,lPos1,CurrPos,lValue,lValue2);
    end;
  'TAG':
    begin
    SkipBlanks(True);
    // Handle : ! or !! or !name!
    lStart:=FPos;
    if GetCurrChar<>'!' then
      Error(CurrPos, SErrUnexpectedCharacterInTag, ['directive', GetCurrChar]);
    Forward;
    While IsCurrAlpha do
      Forward;
    if (GetCurrChar='!') then
      Forward
    else if (FPos-lStart>1) then
      Error(CurrPos, SErrUnexpectedCharacterInTag, ['directive', GetCurrChar]);
    lValue:=Copy(FSrc,lStart,FPos-lStart);
    SkipBlanks(True);
    lValue2:=ScanTagUri(True);
    if lValue2='' then
      Error(CurrPos, SErrMissingTagURI);
    if not IsCurrBlankOrBreak then
      Error(CurrPos, SErrNoWhiteSpaceAtDirectiveEnd);
    Result:=TYAMLTokenData.Create(ytTagDirective, lPos1,CurrPos, lValue, lValue2);
    end
  else
    // Reserved directive: ignore, parameters are skipped below.
    lStart:=FPos;
    While not (IsCurrBreak or AtEOF or ((GetCurrChar='#') and (FSrc[FPos-1] in WhiteSpace))) do
      Forward;
    Result:=TYAMLTokenData.Create(ytReservedDirective,lPos1,CurrPos,lName,Trim(Copy(FSrc,lStart,FPos-lStart)));
  end;
  while IsCurrBlank(False) do
    Forward;
  if not (IsCurrBreak or AtEOF or ((GetCurrChar='#') and (FSrc[FPos-1] in WhiteSpace))) then
    Error(CurrPos, SErrUnexpectedTrailingData);
end;


function TYAMLScanner.ScanTagUri(aVerbatim: Boolean): TYAMLString;
// Scan URI characters, decode %XX escapes.
// When not verbatim, we are scanning a tag shorthand: ! and flow indicators are not allowed.

var
  C : AnsiChar;
  C1,C2 : AnsiChar;

begin
  Result:='';
  C:=GetCurrChar;
  while (C in URIChars) and (aVerbatim or not (C in FlowIndicatorChars+['!'])) do
    begin
    if (C='%') then
      begin
      C1:=PeekChar(1);
      C2:=PeekChar(2);
      if Not ((C1 in HexChars) and (C2 in HexChars)) then
        Error(CurrPos, SErrInvalidURIEscapeChar, ['tag']);
      Result:=Result+AnsiChar(StrToInt('$'+C1+C2));
      Forward(3);
      end
    else
      begin
      Result:=Result + C;
      Forward;
      end;
    C:=GetCurrChar;
    end;
end;


function TYAMLScanner.ScanAnchorOrAlias(ATokenType: TYAMLToken): TYAMLTokenData;

const
  AnchorAliasNames : Array[Boolean] of string = ('alias','anchor');

var
  lPos1,lPos2: TYAMLPos;
  lStart : Integer;

begin
  Forward;
  lPos1:=CurrPos;
  lStart:=FPos;
  // Anchor name: any non-space character, except flow indicators
  while not (IsCurrBlankOrBreak or (GetCurrChar in FlowIndicatorChars)) do
    Forward;
  lPos2:=CurrPos;
  // A byte order mark is not a character that can be used in a name
  if (FPos=lStart) or (Pos(#$EF#$BB#$BF,Copy(FSrc,lStart,FPos-lStart))>0) then
    Error(CurrPos, SErrInvalidAnchorAliasName,[AnchorAliasNames[aTokenType=ytAnchor]]);
  Result:=TYAMLTokenData.Create(aTokenType,lPos1,lPos2,Copy(FSrc,lStart,FPos-lStart));
end;


function TYAMLScanner.ScanTag: TYAMLTokenData;
{ Result:
   verbatim     !<uri> : value='',     value2=uri
   non-specific !      : value='!',    value2=''
   primary      !foo   : value='!',    value2='foo'
   secondary    !!foo  : value='!!',   value2='foo'
   named        !e!foo : value='!e!',  value2='foo'
}
var
  lPos1: TYAMLPos;
  lSuffix,lHandle: TYAMLString;
  P : Integer;

begin
  lHandle:='';
  lSuffix:='';
  lPos1:=CurrPos;
  if (GetNextChar='<') then
    begin
    Forward(2);
    lSuffix:=ScanTagUri(True);
    if (GetCurrChar <> '>') then
      Error(CurrPos, SErrInvalidTagEnd);
    if lSuffix='' then
      Error(CurrPos, SErrMissingTagURI);
    // A verbatim tag is a local tag (! followed by at least one character) or a URI with a scheme.
    if lSuffix[1]='!' then
      begin
      if Length(lSuffix)=1 then
        Error(lPos1, SErrInvalidVerbatimTag, [lSuffix]);
      end
    else
      begin
      P:=1;
      While (P<=Length(lSuffix)) and (lSuffix[P] in ['a'..'z','A'..'Z','0'..'9','+','-','.']) do
        Inc(P);
      if (P=1) or (P>Length(lSuffix)) or (lSuffix[P]<>':') or not (lSuffix[1] in ['a'..'z','A'..'Z']) then
        Error(lPos1, SErrInvalidVerbatimTag, [lSuffix]);
      end;
    Forward;
    end
  else
    begin
    // Check for a handle: ! word-chars !
    P:=FPos+1;
    While (P<=FLen) and (FSrc[P] in AlphaChars) do
      Inc(P);
    if (P<=FLen) and (FSrc[P]='!') then
      begin
      lHandle:=Copy(FSrc,FPos,P-FPos+1);
      Forward(P-FPos+1);
      lSuffix:=ScanTagUri(False);
      if lSuffix='' then
        Error(CurrPos, SErrMissingTagURI);
      end
    else
      begin
      lHandle:='!';
      Forward;
      lSuffix:=ScanTagUri(False);
      end;
    end;
  if not (IsCurrBlankOrBreak or ((FFlowLevel>0) and (GetCurrChar in FlowIndicatorChars))) then
    Error(CurrPos, SErrInvalidTagChar, [GetCurrChar]);
  Result:=TYAMLTokenData.Create(ytTag,lPos1,CurrPos,lHandle,lSuffix);
end;


function TYAMLScanner.ScanBlockScalar(aFolded: Boolean): TYAMLTokenData;

Type
  TChomping=(cClip,cKeep,cStrip);

Const
  Scalars : array[Boolean] of TYAMLToken=(ytScalarLiteral,ytScalarFolded);

var
  lPos1,lPos2: TYAMLPos;
  lChomp : TChomping;
  lIncrement,lIndent,lMinIndent,lMaxBlank,lBreakCount,I,lStart,lHeaderLine : Integer;
  lValue,lBreaks,lLineBreak,lSource : TYAMLString;
  lLeadingNonSpace,lSawBlank : Boolean;
  C : AnsiChar;

  procedure ScanBreaks;
  // Skip indentation and empty lines. Collect the line breaks.
  begin
    lBreaks:='';
    lBreakCount:=0;
    While True do
      begin
      While (FCol<lIndent) and (GetCurrChar=' ') do
        Forward;
      if not (IsCurrBreak or (AtEOF and (FCol>0) and (FLine>lHeaderLine))) then
        Break;
      // The end of the stream ends the last line
      if AtEOF then
        FCol:=0
      else
        SkipBreak;
      lBreaks:=lBreaks+#10;
      Inc(lBreakCount);
      end;
  end;

  procedure DetectIndent;
  // Skip leading empty lines, determine indentation from first non-empty line.
  begin
    lBreaks:='';
    lBreakCount:=0;
    lMaxBlank:=0;
    While True do
      begin
      While (GetCurrChar=' ') do
        Forward;
      if not (IsCurrBreak or (AtEOF and (FCol>0) and (FLine>lHeaderLine))) then
        Break;
      if FCol>lMaxBlank then
        lMaxBlank:=FCol;
      lBreaks:=lBreaks+#10;
      Inc(lBreakCount);
      if AtEOF then
        begin
        FCol:=0;
        Break;
        end;
      SkipBreak;
      end;
    lIndent:=FCol;
    if lIndent<lMinIndent then
      lIndent:=lMinIndent
    else if (not AtEOF) and (lMaxBlank>lIndent) then
      Error(CurrPos,SErrLeadingBlankTooLong);
    if (GetCurrChar=TabChar) and (FCol<lMinIndent) and (LeadingSpaces=FCol) then
      Error(CurrPos, SErrInvalidIndentChar);
  end;

begin
  lChomp:=cClip;
  lIncrement:=0;
  lValue:='';
  lSource:='';
  lPos1:=CurrPos;
  Forward;
  // Header: indentation and chomping indicator, in any order
  C:=GetCurrChar;
  if (C in ['+', '-']) then
    begin
    if C='+' then lChomp:=cKeep else lChomp:=cStrip;
    Forward;
    if (IsCurrDigit) then
      begin
      if (GetCurrChar='0') then
        Error(CurrPos, SErrInvalidIndentationChar);
      lIncrement:=Ord(GetCurrChar)- Ord('0');
      Forward;
      end;
    end
  else if (C in DigitChars) then
    begin
    if (C='0') then
      Error(CurrPos,SErrInvalidIndentationChar);
    lIncrement:=Ord(C)- Ord('0');
    Forward;
    C:=GetCurrChar;
    if (C in ['+', '-']) then
      begin
      if C='+' then lChomp:=cKeep else lChomp:=cStrip;
      Forward;
      end;
    end;
  lSawBlank:=False;
  while IsCurrBlank(False) do
    begin
    lSawBlank:=True;
    Forward;
    end;
  if GetCurrChar='#' then
    begin
    if not lSawBlank then
      Error(CurrPos, SErrCommentNeedsSpace);
    ScanComment;
    end;
  if not (IsCurrBreak or AtEOF) then
    Error(CurrPos, SErrUnexpectedEndOfLine);
  lPos2:=CurrPos;
  lHeaderLine:=FLine;
  SkipBreak;
  // Indentation
  lMinIndent:=FCurrIndent+1;
  if (lIncrement>0) then
    begin
    if FCurrIndent>=0 then
      lIndent:=FCurrIndent+lIncrement
    else
      lIndent:=lIncrement;
    ScanBreaks;
    end
  else
    DetectIndent;
  lLineBreak:='';
  // Content
  while (FCol=lIndent) and not AtEOF and not (IsDocumentStart or IsDocumentEnd) do
    begin
    lValue:=lValue+lBreaks;
    For I:=1 to lBreakCount do
      lSource:=lSource+#10;
    lLeadingNonSpace:=not (GetCurrChar in WhiteSpace);
    lStart:=FPos;
    While not (IsCurrBreak or AtEOF) do
      Forward;
    lValue:=lValue+Copy(FSrc,lStart,FPos-lStart);
    lSource:=lSource+Copy(FSrc,lStart,FPos-lStart);
    lPos2:=CurrPos;
    // The end of the stream ends the last line
    lLineBreak:=#10;
    SkipBreak;
    ScanBreaks;
    if (FCol=lIndent) and not AtEOF and not (IsDocumentStart or IsDocumentEnd) then
      begin
      lSource:=lSource+#10;
      if aFolded and lLeadingNonSpace and not (GetCurrChar in WhiteSpace) then
        begin
        if lBreaks='' then
          lValue:=lValue+' ';
        end
      else
        lValue:=lValue+lLineBreak;
      end
    else
      Break;
    end;
  // Chomping
  if lChomp<>cStrip then
    lValue:=lValue+lLineBreak;
  if lChomp=cKeep then
    begin
    lValue:=lValue+lBreaks;
    lSource:=lSource+lLineBreak+lBreaks;
    end
  else
    begin
    // Trailing empty lines are not part of the scalar. Register them, so they can be preserved.
    For I:=lBreakCount downto 1 do
      AddComment(TYAMLPos.Create(FLine-I,1),False,'');
    end;
  // We are at the start of a new line
  FLineHasContent:=False;
  Result:=TYAMLTokenData.Create(Scalars[aFolded],lPos1,lPos2,lValue);
  // Indentation of the content, relative to the parent block.
  if FCurrIndent>0 then
    Result.value2:=IntToStr(lIndent-FCurrIndent)
  else
    Result.value2:=IntToStr(lIndent);
  if aFolded then
    Result.source:=lSource;
end;


function TYAMLScanner.GetEscapeChar : TYAMLString;
// On entry, we are on the character after the backslash. On exit, on the last character of the escape.

var
  lSuff : TYAMLString;
  i,lLen : Integer;
  lPoint,lLow : Cardinal;
  C : AnsiChar;

begin
  Result:='';
  lLen:=0;
  lSuff:='';
  C:=GetCurrChar;
  //* Check the escape character. */
  case C of
    '0': lSuff:=#00;
    'a': lSuff:=#07;
    'b': lSuff:=#08;
    't',#9: lSuff:=#09;
    'n': lSuff:=#10;
    'v': lSuff:=#11;
    'f': lSuff:=#12;
    'r': lSuff:=#13;
    'e': lSuff:=#$1B;
    ' ': lSuff:=#32;
    '"': lSuff:='"';
    '/': lSuff:='/';
    '\': lSuff:='\';
    'N': lSuff:=#$C2#$85;
    '_': lSuff:=#$C2#$A0;
    'L': lSuff:=#$E2#$80#$A8;
    'P': lSuff:=#$E2#$80#$A9;
    'x': lLen:=2;
    'u': lLen:=4;
    'U': lLen:=8;
  else
     Error(CurrPos, SErrInvalidEscapeChar,[C]);
  end;
  if (lLen=0) then
    Exit(lSuff);
  lPoint:=0;
  for i:=1 to lLen do
    begin
    Forward;
    C:=GetCurrChar;
    if not (C in HexChars) then
      Error(CurrPos, SErrInvalidHexChar, [C]);
    lPoint:=(lPoint shl 4) + Cardinal(StrToInt('$'+C));
    end;
  // JSON writes characters outside the BMP as a UTF-16 surrogate pair (two \u escapes). Combine them.
  if (lLen=4) and (lPoint>=$D800) and (lPoint<=$DBFF) and (PeekChar(1)='\') and (PeekChar(2)='u') then
    begin
    lLow:=0;
    for i:=3 to 6 do
      begin
      C:=PeekChar(i);
      if not (C in HexChars) then
        begin
        lLow:=0;
        Break;
        end;
      lLow:=(lLow shl 4) + Cardinal(StrToInt('$'+C));
      end;
    if (lLow>=$DC00) and (lLow<=$DFFF) then
      begin
      lPoint:=$10000 + ((lPoint-$D800) shl 10) + (lLow-$DC00);
      Forward(6);
      end;
    end;
  if (((lPoint >= $D800) and (lPoint <= $DFFF)) or (lPoint > $10FFFF)) then
    Error(CurrPos, SErrInvalidUnicodePoint);
  if (lPoint <= $7F) then
    Result:=AnsiChar(lPoint)
  else if (lPoint <= $07FF) then
    Result:=AnsiChar($C0 + (lPoint shr 6)) + AnsiChar($80 + (lpoint and $3F))
  else if (lPoint <= $FFFF) then
    Result:=AnsiChar($E0 + (lPoint shr 12))
            + AnsiChar($80 + ((lPoint shr 6) and $3F))
            + AnsiChar($80 + (lPoint and $3F))
  else
    Result:=AnsiChar($F0 + (lPoint shr 18))
            + AnsiChar($80 + ((lPoint shr 12) and $3F))
            + AnsiChar($80 + ((lPoint shr 6) and $3F))
            + AnsiChar($80 + (lPoint and $3F));
end;


function TYAMLScanner.ScanFlowScalarBreaks: TYAMLString;
// On entry, we are at the start of a continuation line of a quoted scalar.
// Skip empty lines, return their line breaks. Check indentation of the first non-empty line.

begin
  Result:='';
  While True do
    begin
    if IsDocumentStart or IsDocumentEnd then
      Error(CurrPos, SErrInvalidDocumentIndicator);
    While IsCurrBlank(False) do
      Forward;
    if IsCurrBreak then
      begin
      SkipBreak;
      Result:=Result+#10;
      end
    else
      begin
      if AtEOF then
        Error(CurrPos, SErrUnexpectedEOS);
      if (FCurrIndent>=0) and (LeadingSpaces<=FCurrIndent) then
        Error(CurrPos, SErrBadIndentation);
      Exit;
      end;
    end;
end;


function TYAMLScanner.ScanFlowScalar(AIsSingle: Boolean): TYAMLTokenData;

const
  Scalars : array[Boolean] of TYAMLToken=(ytScalarDouble,ytScalarSingle);

var
  lPos1: TYAMLPos;
  lValue,lSpaces,lBreaks: TYAMLString;
  lStart,lStartPos : Integer;
  lDone : Boolean;
  c : ansichar;

begin
  lValue:='';
  lPos1:=CurrPos;
  lStartPos:=FPos;
  Forward;
  lDone:=False;
  while not lDone do
    begin
    // Non-space characters
    lStart:=FPos;
    While (FPos<=FLen) and not (FSrc[FPos] in ['''','"','\',' ',#9,#10,#13]) do
      Forward;
    if FPos>lStart then
      lValue:=lValue+Copy(FSrc,lStart,FPos-lStart);
    if AtEOF then
      Error(CurrPos, SErrUnexpectedEOS);
    C:=FSrc[FPos];
    if aIsSingle then
      Case C of
      '''':
        if (GetNextChar='''') then
          begin
          lValue:=lValue+'''';
          Forward(2);
          end
        else
          lDone:=True;
      '"','\':
        begin
        lValue:=lValue+C;
        Forward;
        end;
      end
    else
      Case C of
      '"':
        lDone:=True;
      '''':
        begin
        lValue:=lValue+C;
        Forward;
        end;
      '\':
        begin
        Forward;
        if AtEOF then
          Error(CurrPos, SErrUnexpectedEOS);
        if IsCurrBreak then
          begin
          // Escaped line break: line continuation
          SkipBreak;
          lValue:=lValue+ScanFlowScalarBreaks;
          end
        else
          begin
          lValue:=lValue+GetEscapeChar;
          Forward;
          end;
        end;
      end;
    if lDone then
      Break;
    // Whitespace and line breaks
    if IsCurrBlankOrBreak then
      begin
      lStart:=FPos;
      While IsCurrBlank(False) do
        Forward;
      lSpaces:=Copy(FSrc,lStart,FPos-lStart);
      if AtEOF then
        Error(CurrPos, SErrUnexpectedEOS);
      if IsCurrBreak then
        begin
        // Line folding
        SkipBreak;
        lBreaks:=ScanFlowScalarBreaks;
        if lBreaks='' then
          lValue:=lValue+' '
        else
          lValue:=lValue+lBreaks;
        end
      else
        lValue:=lValue+lSpaces;
      end;
    end;
  Forward;
  Result:=TYAMLTokenData.Create(Scalars[aIsSingle],lPos1,CurrPos,lValue);
  if Result.beginpos.Line=Result.endpos.Line then
    Result.source:=Copy(FSrc,lStartPos,FPos-lStartPos);
end;


function TYAMLScanner.ScanPlainScalar: TYAMLTokenData;

var
  lPos1, lPos2: TYAMLPos;
  lValue,lSpaces,lBreaks : TYAMLString;
  lStart,lEndPos,lEndLine,lEndCol,lEndLineStart : Integer;
  lEndHasContent,lDone : Boolean;
  C,C2 : AnsiChar;

begin
  lValue:='';
  lSpaces:='';
  lPos1:=CurrPos;
  lPos2:=lPos1;
  lEndPos:=FPos;
  lEndLine:=FLine;
  lEndCol:=FCol;
  lEndLineStart:=FLineStart;
  lEndHasContent:=True;
  lDone:=False;
  while not lDone do
    begin
    if (GetCurrChar='#') and (lValue<>'') then
      Break;
    // Scan a chunk of non-space characters.
    lStart:=FPos;
    While (FPos<=FLen) do
      begin
      C:=FSrc[FPos];
      if C in [' ',#9,#10,#13] then
        Break;
      if (C=':') then
        begin
        C2:=GetNextChar;
        if (FPos=FLen) or (C2 in [' ',#9,#10,#13]) or ((FFlowLevel>0) and (C2 in FlowIndicatorChars)) then
          Break;
        end
      else if (FFlowLevel>0) and (C in FlowIndicatorChars) then
        Break;
      Forward;
      end;
    if FPos=lStart then
      Break;
    lValue:=lValue+lSpaces+Copy(FSrc,lStart,FPos-lStart);
    // Remember the end of the scalar: we return here if the scalar does not continue.
    lPos2:=CurrPos;
    lEndPos:=FPos;
    lEndLine:=FLine;
    lEndCol:=FCol;
    lEndLineStart:=FLineStart;
    // Scan whitespace and line breaks
    lStart:=FPos;
    While IsCurrBlank(False) do
      Forward;
    lSpaces:=Copy(FSrc,lStart,FPos-lStart);
    if AtEOF then
      Break;
    if IsCurrBreak then
      begin
      // Possible multi-line scalar: fold lines
      SkipBreak;
      lBreaks:='';
      While not lDone do
        begin
        if IsDocumentStart or IsDocumentEnd then
          lDone:=True
        else
          begin
          While IsCurrBlank(False) do
            Forward;
          if IsCurrBreak then
            begin
            SkipBreak;
            lBreaks:=lBreaks+#10;
            end
          else
            Break;
          end;
        end;
      if lDone or AtEOF then
        Break;
      // Continuation lines must be indented deeper than the parent block.
      if (LeadingSpaces<=FCurrIndent) then
        begin
        if (FFlowLevel>0) then
          Error(CurrPos,SErrBadIndentation);
        Break;
        end;
      if lBreaks='' then
        lSpaces:=' '
      else
        lSpaces:=lBreaks;
      end;
    end;
  // Return to the end of the scalar: whitespace and comments are handled when scanning for the next token.
  FPos:=lEndPos;
  FLine:=lEndLine;
  FCol:=lEndCol;
  FLineStart:=lEndLineStart;
  FLineHasContent:=lEndHasContent;
  Result:=TYAMLTokenData.Create(ytScalarPlain, lPos1, lPos2,lValue);
end;


end.
