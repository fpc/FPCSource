{
    This file is part of the Free Component Library
    Copyright (c) 2026 by the Free Pascal development team

    JSONPath (RFC 9535) queries on a YAML data tree.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit fpyaml.path;

{$mode objfpc}{$H+}

{ JSONPath as standardised in RFC 9535, applied to the YAML data tree.

  The data is seen as JSON would see it (the core schema decides what is a number, a boolean, null or a string),
  as YamlToJSON does:
  - the root is the single value of a stream or document;
  - a mapping key is matched by its text (a null key by 'null'): $['1'] finds the key 1;
  - the << pair of a merge key (ypoMergeKeys) is not a member, the merged pairs are;
  - a scalar with another tag (timestamp, custom) is a string.
  A mapping key that is not a scalar can not be selected by name, but its value is visited by * and ..
  The nodes in a result are the nodes of the tree, not copies: the result does not own them. }

interface

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Classes, System.SysUtils,
{$ELSE}
  Classes, SysUtils,
{$ENDIF}
  fpyaml.types, fpyaml.data;

type
  // Raised for a query that is not valid JSONPath.
  EYAMLPath = class(EYAML);

  { TYAMLPathResult }

  // The nodes that a query selected, in order. The nodes belong to the tree that was queried.
  TYAMLPathResult = class
  private
    FNodes : TFPList;
    FPaths : TStringList;
    function GetCount: Integer;
    function GetNode(aIndex: Integer): TYAMLData;
    function GetPath(aIndex: Integer): String;
  public
    constructor Create(aWithPaths : Boolean);
    destructor Destroy; override;
    procedure Add(aNode : TYAMLData; const aPath : String);
    property Count : Integer Read GetCount;
    property Nodes[aIndex : Integer] : TYAMLData Read GetNode; default;
    // Normalized path of the node, like $['a'][0]. Only if the query was executed with paths, else empty.
    property Paths[aIndex : Integer] : String Read GetPath;
  end;

  { TYAMLPathQuery }

  // A parsed JSONPath query. Create raises EYAMLPath if the query is not valid.
  TYAMLPathQuery = class
  private
    FQuery : String;
    FRoot : TObject;
  public
    constructor Create(const aQuery : String);
    destructor Destroy; override;
    // Select the nodes. aRoot can be a stream or document with a single value. The caller frees the result.
    function Select(aRoot : TYAMLData; aWithPaths : Boolean = False) : TYAMLPathResult;
    property Query : String Read FQuery;
  end;

// Parse and execute a query. The caller frees the result.
function YAMLPathSelect(aRoot : TYAMLData; const aQuery : String; aWithPaths : Boolean = False) : TYAMLPathResult;
// The first node of a query, Nil if there is none.
function YAMLPathFirst(aRoot : TYAMLData; const aQuery : String) : TYAMLData;

implementation

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Math,
{$ELSE}
  Math,
{$ENDIF}
  fpyaml.strings, fpyaml.iregexp;

resourcestring
  SErrPathSyntax = 'Invalid JSONPath at position %d: %s';
  SErrPathOnlySingleDocument = 'A JSONPath query needs a stream with a single document';
  SErrPathOnlySingleValue = 'A JSONPath query needs a document with a single value';

const
  MaxSafeInt = 9007199254740991; // 2^53-1

type
  TSelectorKind = (skName,skWildcard,skIndex,skSlice,skFilter);
  TExprKind = (ekOr,ekAnd,ekNot,ekCompare,ekQuery,ekFunc,ekLiteral);
  TCompareOp = (coEq,coNe,coLt,coLe,coGt,coGe);
  TFuncKind = (fkLength,fkCount,fkMatch,fkSearch,fkValue);
  TPType = (ptValue,ptLogical,ptNodes);
  TValueKind = (vkNothing,vkNull,vkBool,vkNumber,vkString,vkNode);

  TPValue = record
    Kind : TValueKind;
    B : Boolean;
    N : Double;
    S : String;
    Node : TYAMLData;
  end;

  TExpr = class;

  { TPathSelector }

  TPathSelector = class
    Kind : TSelectorKind;
    Name : String;
    Index : Int64;
    Start,Stop,Step : Int64;
    HasStart,HasStop,HasStep : Boolean;
    Filter : TExpr;
    destructor Destroy; override;
  end;

  { TPathSegment }

  TPathSegment = class
    Descendant : Boolean;
    Spaced : Boolean;     // white space inside the brackets: not a singular segment
    Selectors : TList;
    constructor Create;
    destructor Destroy; override;
  end;

  { TPathQ }

  TPathQ = class
    FromRoot : Boolean;  // $ or @
    Segments : TList;
    constructor Create;
    destructor Destroy; override;
    function Singular : Boolean;
  end;

  { TExpr }

  TExpr = class
    Kind : TExprKind;
    Op : TCompareOp;
    Func : TFuncKind;
    Left,Right : TExpr;
    Query : TPathQ;
    Args : TList;
    Lit : TPValue;
    constructor Create(aKind : TExprKind);
    destructor Destroy; override;
  end;

{ Helpers: UTF-8 }

function CodePointLen(const S : String; I : Integer) : Integer;

var
  C : Byte;

begin
  C:=Ord(S[I]);
  if C<$80 then
    Result:=1
  else if (C and $E0)=$C0 then
    Result:=2
  else if (C and $F0)=$E0 then
    Result:=3
  else if (C and $F8)=$F0 then
    Result:=4
  else
    Result:=1;
  if I+Result-1>Length(S) then
    Result:=Length(S)-I+1;
end;

function CodePointCount(const S : String) : Integer;

var
  I : Integer;

begin
  Result:=0;
  I:=1;
  while I<=Length(S) do
    begin
    Inc(I,CodePointLen(S,I));
    Inc(Result);
    end;
end;

function UTF8Append(const S : String; aCode : Cardinal) : String;

begin
  Result:=S;
  if aCode<$80 then
    Result:=Result+Chr(aCode)
  else if aCode<$800 then
    Result:=Result+Chr($C0 or (aCode shr 6))+Chr($80 or (aCode and $3F))
  else if aCode<$10000 then
    Result:=Result+Chr($E0 or (aCode shr 12))+Chr($80 or ((aCode shr 6) and $3F))+Chr($80 or (aCode and $3F))
  else
    Result:=Result+Chr($F0 or (aCode shr 18))+Chr($80 or ((aCode shr 12) and $3F))
            +Chr($80 or ((aCode shr 6) and $3F))+Chr($80 or (aCode and $3F));
end;

{ TPathSelector }

destructor TPathSelector.Destroy;
begin
  Filter.Free;
  inherited Destroy;
end;

{ TPathSegment }

constructor TPathSegment.Create;
begin
  Selectors:=TList.Create;
end;

destructor TPathSegment.Destroy;

var
  I : Integer;

begin
  for I:=0 to Selectors.Count-1 do
    TObject(Selectors[I]).Free;
  Selectors.Free;
  inherited Destroy;
end;

{ TPathQ }

constructor TPathQ.Create;
begin
  Segments:=TList.Create;
end;

destructor TPathQ.Destroy;

var
  I : Integer;

begin
  for I:=0 to Segments.Count-1 do
    TObject(Segments[I]).Free;
  Segments.Free;
  inherited Destroy;
end;

function TPathQ.Singular: Boolean;

var
  I : Integer;
  lSeg : TPathSegment;

begin
  Result:=True;
  for I:=0 to Segments.Count-1 do
    begin
    lSeg:=TPathSegment(Segments[I]);
    if lSeg.Descendant or lSeg.Spaced or (lSeg.Selectors.Count<>1) or
       not (TPathSelector(lSeg.Selectors[0]).Kind in [skName,skIndex]) then
      Exit(False);
    end;
end;

{ TExpr }

constructor TExpr.Create(aKind: TExprKind);
begin
  Kind:=aKind;
  Args:=TList.Create;
end;

destructor TExpr.Destroy;

var
  I : Integer;

begin
  Left.Free;
  Right.Free;
  Query.Free;
  for I:=0 to Args.Count-1 do
    TObject(Args[I]).Free;
  Args.Free;
  inherited Destroy;
end;

{ Parser }

type

  { TPathParser }

  TPathParser = class
  private
    FText : String;
    FPos : Integer;
    procedure Fail(const aMsg : String);
    function Peek : Char;
    function AtEnd : Boolean;
    procedure SkipSpace;
    function IsSpace(C : Char) : Boolean;
    procedure Expect(C : Char);
    function IsNameFirst(C : Char) : Boolean;
    function IsNameChar(C : Char) : Boolean;
    function ParseName : String;
    function ParseStringLiteral : String;
    function ParseHex4 : Cardinal;
    function ParseInt(out aValue : Int64) : Boolean;
    function ParseNumber : Double;
    procedure ParseSegments(aQuery : TPathQ);
    function ParseSegment(aQuery : TPathQ) : Boolean;
    procedure SkipSegSpace(aSeg : TPathSegment);
    procedure ParseBracketed(aSeg : TPathSegment);
    function ParseSelector : TPathSelector;
    function ParseIndexOrSlice : TPathSelector;
    function ParseOr : TExpr;
    function ParseAnd : TExpr;
    function ParseBasic : TExpr;
    function ParseTerm : TExpr;
    function ParseFunction(const aName : String) : TExpr;
    function ParseArgument : TExpr;
    function ParseQueryAt : TPathQ;
    function ParseCompareOp(out aOp : TCompareOp) : Boolean;
    function LooksLikeFunction(out aName : String) : Boolean;
    function IsKeywordAhead(const aWord : String) : Boolean;
    procedure CheckComparable(aExpr : TExpr);
  public
    function Parse(const aText : String) : TPathQ;
  end;

procedure TPathParser.Fail(const aMsg: String);
begin
  raise EYAMLPath.CreateFmt(SErrPathSyntax,[FPos,aMsg]);
end;

function TPathParser.Peek: Char;
begin
  if FPos<=Length(FText) then
    Result:=FText[FPos]
  else
    Result:=#0;
end;

function TPathParser.AtEnd: Boolean;
begin
  Result:=FPos>Length(FText);
end;

function TPathParser.IsSpace(C: Char): Boolean;
begin
  Result:=C in [' ',#9,#10,#13];
end;

procedure TPathParser.SkipSpace;
begin
  while (FPos<=Length(FText)) and IsSpace(FText[FPos]) do
    Inc(FPos);
end;

procedure TPathParser.SkipSegSpace(aSeg: TPathSegment);

var
  lStart : Integer;

begin
  lStart:=FPos;
  SkipSpace;
  if FPos>lStart then
    aSeg.Spaced:=True;
end;

procedure TPathParser.Expect(C: Char);
begin
  if (AtEnd) or (FText[FPos]<>C) then
    Fail('"'+C+'" expected');
  Inc(FPos);
end;

function TPathParser.IsNameFirst(C: Char): Boolean;
begin
  Result:=(C in ['a'..'z','A'..'Z','_']) or (Ord(C)>=$80);
end;

function TPathParser.IsNameChar(C: Char): Boolean;
begin
  Result:=IsNameFirst(C) or (C in ['0'..'9']);
end;

function TPathParser.ParseName: String;

var
  lStart : Integer;

begin
  if AtEnd or not IsNameFirst(FText[FPos]) then
    Fail('name expected');
  lStart:=FPos;
  while (FPos<=Length(FText)) and IsNameChar(FText[FPos]) do
    Inc(FPos);
  Result:=Copy(FText,lStart,FPos-lStart);
end;

function TPathParser.ParseHex4: Cardinal;

var
  I : Integer;
  C : Char;

begin
  Result:=0;
  for I:=1 to 4 do
    begin
    C:=Peek;
    if C in ['0'..'9'] then
      Result:=Result*16+Cardinal(Ord(C)-Ord('0'))
    else if C in ['a'..'f'] then
      Result:=Result*16+Cardinal(Ord(C)-Ord('a')+10)
    else if C in ['A'..'F'] then
      Result:=Result*16+Cardinal(Ord(C)-Ord('A')+10)
    else
      Fail('hexadecimal digit expected');
    Inc(FPos);
    end;
end;

function TPathParser.ParseStringLiteral: String;

var
  lQuote,C : Char;
  lCode,lLow : Cardinal;
  L : Integer;

begin
  Result:='';
  lQuote:=Peek;
  Inc(FPos);
  while True do
    begin
    if AtEnd then
      Fail('unterminated string');
    C:=FText[FPos];
    if C=lQuote then
      begin
      Inc(FPos);
      Exit;
      end;
    if C=#0 then
      Fail('invalid character in string');
    if Ord(C)<$20 then
      Fail('control character in string');
    if C='\' then
      begin
      Inc(FPos);
      C:=Peek;
      Inc(FPos);
      case C of
        'b' : Result:=Result+#8;
        'f' : Result:=Result+#12;
        'n' : Result:=Result+#10;
        'r' : Result:=Result+#13;
        't' : Result:=Result+#9;
        '/' : Result:=Result+'/';
        '\' : Result:=Result+'\';
        '"','''' :
          if C=lQuote then
            Result:=Result+C
          else
            begin
            Dec(FPos);
            Fail('invalid escape');
            end;
        'u' :
          begin
          lCode:=ParseHex4;
          if (lCode>=$D800) and (lCode<=$DBFF) then
            begin
            // High surrogate: must be followed by a low surrogate
            if (Peek<>'\') or (FPos+1>Length(FText)) or (FText[FPos+1]<>'u') then
              Fail('lone surrogate');
            Inc(FPos,2);
            lLow:=ParseHex4;
            if (lLow<$DC00) or (lLow>$DFFF) then
              Fail('invalid surrogate pair');
            lCode:=$10000+((lCode-$D800) shl 10)+(lLow-$DC00);
            end
          else if (lCode>=$DC00) and (lCode<=$DFFF) then
            Fail('lone surrogate');
          Result:=UTF8Append(Result,lCode);
          end;
      else
        Dec(FPos);
        Fail('invalid escape');
      end;
      end
    else
      begin
      L:=CodePointLen(FText,FPos);
      Result:=Result+Copy(FText,FPos,L);
      Inc(FPos,L);
      end;
    end;
end;

function TPathParser.ParseInt(out aValue: Int64): Boolean;
// An integer as in an index or slice: 0, or an optional minus and digits without leading 0. No -0.

var
  lStart : Integer;
  lNeg : Boolean;
  lDigits : String;
  I : Integer;

begin
  Result:=False;
  lStart:=FPos;
  lNeg:=Peek='-';
  if lNeg then
    Inc(FPos);
  I:=FPos;
  while (I<=Length(FText)) and (FText[I] in ['0'..'9']) do
    Inc(I);
  if I=FPos then
    begin
    FPos:=lStart;
    Exit;
    end;
  lDigits:=Copy(FText,FPos,I-FPos);
  if (lDigits[1]='0') and ((Length(lDigits)>1) or lNeg) then
    begin
    FPos:=I;
    Fail('leading zero or -0 in integer');
    end;
  if Length(lDigits)>16 then
    begin
    FPos:=I;
    Fail('integer out of range');
    end;
  aValue:=StrToInt64(lDigits);
  if aValue>MaxSafeInt then
    begin
    FPos:=I;
    Fail('integer out of range');
    end;
  if lNeg then
    aValue:=-aValue;
  FPos:=I;
  Result:=True;
end;

function TPathParser.ParseNumber: Double;
// number = (int / "-0") [frac] [exp]

var
  lStart,I : Integer;
  S : String;
  lFS : TFormatSettings;

begin
  lStart:=FPos;
  I:=FPos;
  if Peek='-' then
    Inc(I);
  if (I>Length(FText)) or not (FText[I] in ['0'..'9']) then
    Fail('number expected');
  if FText[I]='0' then
    Inc(I)
  else
    while (I<=Length(FText)) and (FText[I] in ['0'..'9']) do
      Inc(I);
  if (I<=Length(FText)) and (FText[I]='.') then
    begin
    Inc(I);
    if (I>Length(FText)) or not (FText[I] in ['0'..'9']) then
      begin
      FPos:=I;
      Fail('digit expected after "."');
      end;
    while (I<=Length(FText)) and (FText[I] in ['0'..'9']) do
      Inc(I);
    end;
  if (I<=Length(FText)) and (FText[I] in ['e','E']) then
    begin
    Inc(I);
    if (I<=Length(FText)) and (FText[I] in ['+','-']) then
      Inc(I);
    if (I>Length(FText)) or not (FText[I] in ['0'..'9']) then
      begin
      FPos:=I;
      Fail('digit expected in exponent');
      end;
    while (I<=Length(FText)) and (FText[I] in ['0'..'9']) do
      Inc(I);
    end;
  S:=Copy(FText,lStart,I-lStart);
  FPos:=I;
  lFS:=DefaultFormatSettings;
  lFS.DecimalSeparator:='.';
  if not TryStrToFloat(S,Result,lFS) then
    Fail('number out of range');
end;

function TPathParser.Parse(const aText: String): TPathQ;
begin
  FText:=aText;
  FPos:=1;
  if Peek<>'$' then
    Fail('"$" expected');
  Inc(FPos);
  Result:=TPathQ.Create;
  try
    Result.FromRoot:=True;
    ParseSegments(Result);
    if not AtEnd then
      Fail('unexpected character');
  except
    Result.Free;
    raise;
  end;
end;

procedure TPathParser.ParseSegments(aQuery: TPathQ);

var
  lSave : Integer;

begin
  while True do
    begin
    lSave:=FPos;
    SkipSpace;
    if not (Peek in ['.','[']) then
      begin
      FPos:=lSave;
      Break;
      end;
    ParseSegment(aQuery);
    end;
end;

function TPathParser.ParseSegment(aQuery: TPathQ): Boolean;

var
  lSeg : TPathSegment;
  lSel : TPathSelector;

begin
  Result:=True;
  lSeg:=TPathSegment.Create;
  aQuery.Segments.Add(lSeg);
  if Peek='[' then
    ParseBracketed(lSeg)
  else
    begin
    Inc(FPos); // .
    if Peek='.' then
      begin
      Inc(FPos);
      lSeg.Descendant:=True;
      if Peek='[' then
        begin
        ParseBracketed(lSeg);
        Exit;
        end;
      end;
    lSel:=TPathSelector.Create;
    lSeg.Selectors.Add(lSel);
    if Peek='*' then
      begin
      Inc(FPos);
      lSel.Kind:=skWildcard;
      end
    else
      begin
      lSel.Kind:=skName;
      lSel.Name:=ParseName;
      end;
    end;
end;

procedure TPathParser.ParseBracketed(aSeg: TPathSegment);

begin
  Expect('[');
  SkipSegSpace(aSeg);
  aSeg.Selectors.Add(ParseSelector);
  SkipSegSpace(aSeg);
  while Peek=',' do
    begin
    Inc(FPos);
    SkipSegSpace(aSeg);
    aSeg.Selectors.Add(ParseSelector);
    SkipSegSpace(aSeg);
    end;
  Expect(']');
end;

function TPathParser.ParseSelector: TPathSelector;

begin
  Result:=TPathSelector.Create;
  try
    case Peek of
      '''','"' :
        begin
        Result.Kind:=skName;
        Result.Name:=ParseStringLiteral;
        end;
      '*' :
        begin
        Inc(FPos);
        Result.Kind:=skWildcard;
        end;
      '?' :
        begin
        Inc(FPos);
        SkipSpace;
        Result.Kind:=skFilter;
        Result.Filter:=ParseOr;
        if Result.Filter.Kind=ekLiteral then
          Fail('literal is not a test');
        end;
      '0'..'9','-',':' :
        begin
        Result.Free;
        Result:=Nil;
        Result:=ParseIndexOrSlice;
        end;
    else
      Fail('selector expected');
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TPathParser.ParseIndexOrSlice: TPathSelector;

var
  lVal : Int64;
  lHas : Boolean;

begin
  Result:=TPathSelector.Create;
  try
    lHas:=ParseInt(lVal);
    SkipSpace;
    if Peek<>':' then
      begin
      if not lHas then
        Fail('integer expected');
      Result.Kind:=skIndex;
      Result.Index:=lVal;
      Exit;
      end;
    Result.Kind:=skSlice;
    Result.HasStart:=lHas;
    Result.Start:=lVal;
    Inc(FPos);
    SkipSpace;
    Result.HasStop:=ParseInt(lVal);
    Result.Stop:=lVal;
    SkipSpace;
    if Peek=':' then
      begin
      Inc(FPos);
      SkipSpace;
      Result.HasStep:=ParseInt(lVal);
      Result.Step:=lVal;
      end;
  except
    Result.Free;
    raise;
  end;
end;

function TPathParser.ParseCompareOp(out aOp: TCompareOp): Boolean;

var
  C,D : Char;

begin
  Result:=True;
  C:=Peek;
  if FPos<Length(FText) then
    D:=FText[FPos+1]
  else
    D:=#0;
  if (C='=') and (D='=') then
    begin
    aOp:=coEq;
    Inc(FPos,2);
    end
  else if (C='!') and (D='=') then
    begin
    aOp:=coNe;
    Inc(FPos,2);
    end
  else if (C='<') and (D='=') then
    begin
    aOp:=coLe;
    Inc(FPos,2);
    end
  else if (C='>') and (D='=') then
    begin
    aOp:=coGe;
    Inc(FPos,2);
    end
  else if C='<' then
    begin
    aOp:=coLt;
    Inc(FPos);
    end
  else if C='>' then
    begin
    aOp:=coGt;
    Inc(FPos);
    end
  else
    Result:=False;
end;

function TPathParser.IsKeywordAhead(const aWord: String): Boolean;

var
  N : Integer;

begin
  N:=Length(aWord);
  Result:=(Copy(FText,FPos,N)=aWord) and
          ((FPos+N>Length(FText)) or not (IsNameChar(FText[FPos+N]) ));
end;

function TPathParser.LooksLikeFunction(out aName: String): Boolean;

var
  I : Integer;

begin
  Result:=False;
  if not (Peek in ['a'..'z']) then
    Exit;
  I:=FPos;
  while (I<=Length(FText)) and (FText[I] in ['a'..'z','0'..'9','_']) do
    Inc(I);
  if (I<=Length(FText)) and (FText[I]='(') then
    begin
    aName:=Copy(FText,FPos,I-FPos);
    Result:=True;
    end;
end;

function TPathParser.ParseOr: TExpr;

var
  lRight : TExpr;
  lOr : TExpr;

begin
  Result:=Nil;
  try
    Result:=ParseAnd;
    while True do
      begin
      SkipSpace;
      if Copy(FText,FPos,2)<>'||' then
        Break;
      Inc(FPos,2);
      SkipSpace;
      lRight:=ParseAnd;
      lOr:=TExpr.Create(ekOr);
      lOr.Left:=Result;
      Result:=lOr;
      lOr.Right:=lRight;
      end;
  except
    Result.Free;
    raise;
  end;
end;

function TPathParser.ParseAnd: TExpr;

var
  lRight : TExpr;
  lAnd : TExpr;

begin
  Result:=Nil;
  try
    Result:=ParseBasic;
    while True do
      begin
      SkipSpace;
      if Copy(FText,FPos,2)<>'&&' then
        Break;
      Inc(FPos,2);
      SkipSpace;
      lRight:=ParseBasic;
      lAnd:=TExpr.Create(ekAnd);
      lAnd.Left:=Result;
      Result:=lAnd;
      lAnd.Right:=lRight;
      end;
  except
    Result.Free;
    raise;
  end;
end;

procedure TPathParser.CheckComparable(aExpr: TExpr);
// An operand of a comparison: a literal, a singular query or a function that gives a value.
begin
  case aExpr.Kind of
    ekLiteral : ;
    ekQuery :
      if not aExpr.Query.Singular then
        Fail('query in a comparison must be singular');
    ekFunc :
      if aExpr.Func in [fkMatch,fkSearch] then
        Fail('function result is not comparable');
  else
    Fail('invalid comparison');
  end;
end;

function TPathParser.ParseBasic: TExpr;

var
  lNot : Boolean;
  lOp : TCompareOp;
  lRight,lCmp,lInner : TExpr;

begin
  Result:=Nil;
  try
    lNot:=False;
    if Peek='!' then
      begin
      lNot:=True;
      Inc(FPos);
      SkipSpace;
      end;
    if Peek='(' then
      begin
      Inc(FPos);
      SkipSpace;
      Result:=ParseOr;
      if Result.Kind=ekLiteral then
        Fail('literal is not a test');
      SkipSpace;
      Expect(')');
      end
    else
      begin
      Result:=ParseTerm;
      SkipSpace;
      if (not lNot) and ParseCompareOp(lOp) then
        begin
        CheckComparable(Result);
        SkipSpace;
        lRight:=ParseTerm;
        lCmp:=TExpr.Create(ekCompare);
        lCmp.Left:=Result;
        Result:=lCmp;
        lCmp.Right:=lRight;
        lCmp.Op:=lOp;
        CheckComparable(lRight);
        end
      else
        begin
        // A test: a query, or a function that gives a logical value
        case Result.Kind of
          ekLiteral : Fail('literal is not a test');
          ekFunc :
            if not (Result.Func in [fkMatch,fkSearch]) then
              Fail('function result is not a test');
        else
          ;
        end;
        end;
      end;
    if lNot then
      begin
      lInner:=Result;
      Result:=TExpr.Create(ekNot);
      Result.Left:=lInner;
      end;
  except
    Result.Free;
    raise;
  end;
end;

function TPathParser.ParseQueryAt: TPathQ;
// At $ or @

begin
  Result:=TPathQ.Create;
  try
    Result.FromRoot:=Peek='$';
    Inc(FPos);
    ParseSegments(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TPathParser.ParseTerm: TExpr;
// A literal, a query or a function call

var
  lName : String;

begin
  Result:=Nil;
  try
    case Peek of
      '$','@' :
        begin
        Result:=TExpr.Create(ekQuery);
        Result.Query:=ParseQueryAt;
        end;
      '''','"' :
        begin
        Result:=TExpr.Create(ekLiteral);
        Result.Lit.Kind:=vkString;
        Result.Lit.S:=ParseStringLiteral;
        end;
      '0'..'9','-' :
        begin
        Result:=TExpr.Create(ekLiteral);
        Result.Lit.Kind:=vkNumber;
        Result.Lit.N:=ParseNumber;
        end;
    else
      if LooksLikeFunction(lName) then
        Result:=ParseFunction(lName)
      else if IsKeywordAhead('true') then
        begin
        Result:=TExpr.Create(ekLiteral);
        Result.Lit.Kind:=vkBool;
        Result.Lit.B:=True;
        Inc(FPos,4);
        end
      else if IsKeywordAhead('false') then
        begin
        Result:=TExpr.Create(ekLiteral);
        Result.Lit.Kind:=vkBool;
        Inc(FPos,5);
        end
      else if IsKeywordAhead('null') then
        begin
        Result:=TExpr.Create(ekLiteral);
        Result.Lit.Kind:=vkNull;
        Inc(FPos,4);
        end
      else
        Fail('expression expected');
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TPathParser.ParseArgument: TExpr;
// A function argument: a literal, a query or a function call.
// (A logical expression is also valid syntax, but none of the functions takes one.)

begin
  Result:=ParseTerm;
  SkipSpace;
  if not (Peek in [',',')']) then
    begin
    Result.Free;
    Result:=Nil;
    Fail('invalid function argument');
    end;
end;

function TPathParser.ParseFunction(const aName: String): TExpr;

const
  Names : array[TFuncKind] of String = ('length','count','match','search','value');
  ArgCount : array[TFuncKind] of Integer = (1,1,2,2,1);
  // Type of the parameters
  ParamType : array[TFuncKind,0..1] of TPType = ((ptValue,ptValue),(ptNodes,ptValue),
                                                 (ptValue,ptValue),(ptValue,ptValue),(ptNodes,ptValue));

var
  K,lKind : TFuncKind;
  lFound : Boolean;
  lArg : TExpr;
  I : Integer;

begin
  Result:=Nil;
  try
    lFound:=False;
    lKind:=fkLength;
    for K:=Low(TFuncKind) to High(TFuncKind) do
      if Names[K]=aName then
        begin
        lKind:=K;
        lFound:=True;
        end;
    if not lFound then
      Fail('unknown function '+aName);
    Inc(FPos,Length(aName)+1);
    Result:=TExpr.Create(ekFunc);
    Result.Func:=lKind;
    SkipSpace;
    if Peek<>')' then
      begin
      Result.Args.Add(ParseArgument);
      SkipSpace;
      while Peek=',' do
        begin
        Inc(FPos);
        SkipSpace;
        Result.Args.Add(ParseArgument);
        SkipSpace;
        end;
      end;
    Expect(')');
    if Result.Args.Count<>ArgCount[lKind] then
      Fail('wrong number of arguments for '+aName);
    for I:=0 to Result.Args.Count-1 do
      begin
      lArg:=TExpr(Result.Args[I]);
      case ParamType[lKind,I] of
        ptValue :
          case lArg.Kind of
            ekLiteral : ;
            ekQuery : if not lArg.Query.Singular then Fail('argument of '+aName+' must be a single value');
            ekFunc : if lArg.Func in [fkMatch,fkSearch] then Fail('argument of '+aName+' must be a value');
          else
            ;
          end;
        ptNodes :
          if lArg.Kind<>ekQuery then
            Fail('argument of '+aName+' must be a query');
      else
        ;
      end;
      end;
  except
    Result.Free;
    raise;
  end;
end;

{ Evaluation }

type

  { TNodeList }

  TNodeList = class
    Nodes : TFPList;
    Paths : TStringList;
    constructor Create(aTrack : Boolean);
    destructor Destroy; override;
    procedure Add(aNode : TYAMLData; const aPath : String);
    function Count : Integer;
  end;

constructor TNodeList.Create(aTrack: Boolean);
begin
  Nodes:=TFPList.Create;
  if aTrack then
    Paths:=TStringList.Create;
end;

destructor TNodeList.Destroy;
begin
  Nodes.Free;
  Paths.Free;
  inherited Destroy;
end;

procedure TNodeList.Add(aNode: TYAMLData; const aPath: String);
begin
  Nodes.Add(aNode);
  if Paths<>Nil then
    Paths.Add(aPath);
end;

function TNodeList.Count: Integer;
begin
  Result:=Nodes.Count;
end;

type

  { TEvaluator }

  TEvaluator = class
  private
    FRoot : TYAMLData;
    FTrack : Boolean;
    function KeyText(aKey : TYAMLData; out aText : String) : Boolean;
    function ChildPath(const aPath,aName : String) : String;
    function EscapeName(const aName : String) : String;
    procedure ApplySelector(aSel : TPathSelector; aNode : TYAMLData; const aPath : String; aOut : TNodeList);
    procedure AddAll(aNode : TYAMLData; const aPath : String; aOut : TNodeList);
    procedure ApplySlice(aSel : TPathSelector; aNode : TYAMLData; const aPath : String; aOut : TNodeList);
    procedure Descend(aNode : TYAMLData; const aPath : String; aSeg : TPathSegment; aOut : TNodeList);
    procedure ApplySegment(aSeg : TPathSegment; aIn,aOut : TNodeList);
    function EvalLogical(aExpr : TExpr; aCurrent : TYAMLData) : Boolean;
    function EvalValue(aExpr : TExpr; aCurrent : TYAMLData) : TPValue;
    function EvalCompare(aExpr : TExpr; aCurrent : TYAMLData) : Boolean;
    function EvalFunctionValue(aExpr : TExpr; aCurrent : TYAMLData) : TPValue;
    function EvalFunctionLogical(aExpr : TExpr; aCurrent : TYAMLData) : Boolean;
  public
    function NodeToValue(aNode : TYAMLData) : TPValue;
    function Run(aQuery : TPathQ; aStart,aCurrent : TYAMLData; aTrack : Boolean) : TNodeList;
    property Root : TYAMLData Read FRoot Write FRoot;
  end;

function IsMap(aNode : TYAMLData) : Boolean; inline;
begin
  Result:=aNode is TYAMLMapping;
end;

function IsSeq(aNode : TYAMLData) : Boolean; inline;
begin
  Result:=aNode is TYAMLSequence;
end;

function TEvaluator.KeyText(aKey: TYAMLData; out aText: String): Boolean;
begin
  Result:=aKey is TYAMLScalar;
  if Result then
    begin
    if aKey.Tag=YAMLTagNames[yttNull] then
      aText:='null'
    else
      aText:=TYAMLScalar(aKey).Value;
    end
  else
    aText:='';
end;

function TEvaluator.EscapeName(const aName: String): String;

var
  I : Integer;
  C : Char;

begin
  Result:='';
  for I:=1 to Length(aName) do
    begin
    C:=aName[I];
    case C of
      '''' : Result:=Result+'\''';
      '\' : Result:=Result+'\\';
      #8 : Result:=Result+'\b';
      #12 : Result:=Result+'\f';
      #10 : Result:=Result+'\n';
      #13 : Result:=Result+'\r';
      #9 : Result:=Result+'\t';
    else
      if Ord(C)<$20 then
        Result:=Result+'\u00'+LowerCase(IntToHex(Ord(C),2))
      else
        Result:=Result+C;
    end;
    end;
end;

function TEvaluator.ChildPath(const aPath, aName: String): String;
begin
  if FTrack then
    Result:=aPath+'['''+EscapeName(aName)+''']'
  else
    Result:='';
end;

procedure TEvaluator.AddAll(aNode: TYAMLData; const aPath: String; aOut: TNodeList);

var
  I : Integer;
  lText : String;
  lMap : TYAMLMapping;

begin
  if IsMap(aNode) then
    begin
    lMap:=TYAMLMapping(aNode);
    for I:=0 to lMap.Count-1 do
      if not lMap.IsMergeKey[I] then
        begin
        if FTrack and not KeyText(lMap.Key[I],lText) then
          lText:='?';
        aOut.Add(lMap[I],ChildPath(aPath,lText));
        end;
    end
  else if IsSeq(aNode) then
    for I:=0 to aNode.Count-1 do
      if FTrack then
        aOut.Add(aNode[I],aPath+'['+IntToStr(I)+']')
      else
        aOut.Add(aNode[I],'');
end;

procedure TEvaluator.ApplySlice(aSel: TPathSelector; aNode: TYAMLData; const aPath: String; aOut: TNodeList);

var
  lLen,lStart,lEnd,lStep,lLower,lUpper,I : Int64;

  function Norm(aIndex : Int64) : Int64;
  begin
    if aIndex>=0 then
      Result:=aIndex
    else
      Result:=lLen+aIndex;
  end;

begin
  if not IsSeq(aNode) then
    Exit;
  lLen:=aNode.Count;
  if aSel.HasStep then
    lStep:=aSel.Step
  else
    lStep:=1;
  if lStep=0 then
    Exit;
  if aSel.HasStart then
    lStart:=aSel.Start
  else if lStep>0 then
    lStart:=0
  else
    lStart:=lLen-1;
  if aSel.HasStop then
    lEnd:=aSel.Stop
  else if lStep>0 then
    lEnd:=lLen
  else
    lEnd:=-lLen-1;
  lStart:=Norm(lStart);
  lEnd:=Norm(lEnd);
  if lStep>0 then
    begin
    lLower:=Min(Max(lStart,0),lLen);
    lUpper:=Min(Max(lEnd,0),lLen);
    I:=lLower;
    while I<lUpper do
      begin
      aOut.Add(aNode[I],aPath+'['+IntToStr(I)+']');
      Inc(I,lStep);
      end;
    end
  else
    begin
    lUpper:=Min(Max(lStart,-1),lLen-1);
    lLower:=Min(Max(lEnd,-1),lLen-1);
    I:=lUpper;
    while lLower<I do
      begin
      aOut.Add(aNode[I],aPath+'['+IntToStr(I)+']');
      Inc(I,lStep);
      end;
    end;
end;

procedure TEvaluator.ApplySelector(aSel: TPathSelector; aNode: TYAMLData; const aPath: String; aOut: TNodeList);

var
  I : Integer;
  lIdx : Int64;
  lText : String;
  lMap : TYAMLMapping;
  lChild : TYAMLData;

begin
  case aSel.Kind of
    skName :
      if IsMap(aNode) then
        begin
        lMap:=TYAMLMapping(aNode);
        for I:=0 to lMap.Count-1 do
          if (not lMap.IsMergeKey[I]) and KeyText(lMap.Key[I],lText) and (lText=aSel.Name) then
            begin
            aOut.Add(lMap[I],ChildPath(aPath,aSel.Name));
            Break;
            end;
        end;
    skWildcard :
      AddAll(aNode,aPath,aOut);
    skIndex :
      if IsSeq(aNode) then
        begin
        lIdx:=aSel.Index;
        if lIdx<0 then
          lIdx:=lIdx+aNode.Count;
        if (lIdx>=0) and (lIdx<aNode.Count) then
          aOut.Add(aNode[lIdx],aPath+'['+IntToStr(lIdx)+']');
        end;
    skSlice :
      ApplySlice(aSel,aNode,aPath,aOut);
    skFilter :
      if IsMap(aNode) or IsSeq(aNode) then
        begin
        // The children, then keep those for which the filter is true
        lMap:=Nil;
        if IsMap(aNode) then
          lMap:=TYAMLMapping(aNode);
        for I:=0 to aNode.Count-1 do
          if (lMap=Nil) or not lMap.IsMergeKey[I] then
            begin
            lChild:=aNode[I];
            if EvalLogical(aSel.Filter,lChild) then
              begin
              if not FTrack then
                aOut.Add(lChild,'')
              else if lMap=Nil then
                aOut.Add(lChild,aPath+'['+IntToStr(I)+']')
              else
                begin
                if not KeyText(lMap.Key[I],lText) then
                  lText:='?';
                aOut.Add(lChild,ChildPath(aPath,lText));
                end;
              end;
            end;
        end;
  end;
end;

procedure TEvaluator.Descend(aNode: TYAMLData; const aPath: String; aSeg: TPathSegment; aOut: TNodeList);
// The node, then its descendants (a node comes before its descendants): apply the selectors to each.

var
  I : Integer;
  lText : String;
  lMap : TYAMLMapping;

begin
  for I:=0 to aSeg.Selectors.Count-1 do
    ApplySelector(TPathSelector(aSeg.Selectors[I]),aNode,aPath,aOut);
  if IsMap(aNode) then
    begin
    lMap:=TYAMLMapping(aNode);
    for I:=0 to lMap.Count-1 do
      if not lMap.IsMergeKey[I] then
        begin
        if FTrack and not KeyText(lMap.Key[I],lText) then
          lText:='?';
        Descend(lMap[I],ChildPath(aPath,lText),aSeg,aOut);
        end;
    end
  else if IsSeq(aNode) then
    for I:=0 to aNode.Count-1 do
      if FTrack then
        Descend(aNode[I],aPath+'['+IntToStr(I)+']',aSeg,aOut)
      else
        Descend(aNode[I],'',aSeg,aOut);
end;

procedure TEvaluator.ApplySegment(aSeg: TPathSegment; aIn, aOut: TNodeList);

var
  I,J : Integer;
  lPath : String;

begin
  for I:=0 to aIn.Count-1 do
    begin
    if FTrack then
      lPath:=aIn.Paths[I]
    else
      lPath:='';
    if aSeg.Descendant then
      Descend(TYAMLData(aIn.Nodes[I]),lPath,aSeg,aOut)
    else
      for J:=0 to aSeg.Selectors.Count-1 do
        ApplySelector(TPathSelector(aSeg.Selectors[J]),TYAMLData(aIn.Nodes[I]),lPath,aOut);
    end;
end;

function TEvaluator.Run(aQuery: TPathQ; aStart, aCurrent: TYAMLData; aTrack: Boolean): TNodeList;

var
  I : Integer;
  lNext : TNodeList;
  lSave : Boolean;

begin
  lSave:=FTrack;
  FTrack:=aTrack;
  try
    Result:=TNodeList.Create(aTrack);
    try
      if aQuery.FromRoot then
        Result.Add(FRoot,'$')
      else
        Result.Add(aCurrent,'@');
      for I:=0 to aQuery.Segments.Count-1 do
        begin
        lNext:=TNodeList.Create(aTrack);
        try
          ApplySegment(TPathSegment(aQuery.Segments[I]),Result,lNext);
        except
          lNext.Free;
          raise;
        end;
        Result.Free;
        Result:=lNext;
        end;
    except
      Result.Free;
      raise;
    end;
  finally
    FTrack:=lSave;
  end;
end;

function TEvaluator.NodeToValue(aNode: TYAMLData): TPValue;

var
  lScalar : TYAMLScalar;
  lType : TYAMLTagType;
  lCore : String;
  I : Int64;
  B : Boolean;

begin
  Result.Kind:=vkNothing;
  Result.B:=False;
  Result.N:=0;
  Result.S:='';
  Result.Node:=Nil;
  if aNode is TYAMLScalar then
    begin
    lScalar:=TYAMLScalar(aNode);
    lType:=TYAMLTagType.FromString(lScalar.Tag);
    lCore:=lScalar.CoreValue;
    case lType of
      yttNull : Result.Kind:=vkNull;
      yttBoolean :
        if TryYAMLStrToBool(lCore,B) then
          begin
          Result.Kind:=vkBool;
          Result.B:=B;
          end
        else
          begin
          Result.Kind:=vkString;
          Result.S:=lScalar.Value;
          end;
      yttInteger,yttFloat :
        begin
        Result.Kind:=vkNumber;
        if TryYAMLStrToInt64(lCore,I) then
          Result.N:=I
        else if not TryYAMLStrToFloat(lCore,Result.N) then
          begin
          Result.Kind:=vkString;
          Result.S:=lScalar.Value;
          end;
        end;
    else
      Result.Kind:=vkString;
      Result.S:=lScalar.Value;
    end;
    end
  else if IsMap(aNode) or IsSeq(aNode) then
    begin
    Result.Kind:=vkNode;
    Result.Node:=aNode;
    end;
end;

function DeepEqual(aEval : TEvaluator; A,B : TYAMLData) : Boolean; forward;

function ValuesEqual(aEval : TEvaluator; const A,B : TPValue) : Boolean;

begin
  if (A.Kind=vkNothing) or (B.Kind=vkNothing) then
    Exit((A.Kind=vkNothing) and (B.Kind=vkNothing));
  if A.Kind<>B.Kind then
    Exit(False);
  case A.Kind of
    vkNull : Result:=True;
    vkBool : Result:=A.B=B.B;
    vkNumber : Result:=A.N=B.N;
    vkString : Result:=A.S=B.S;
    vkNode : Result:=DeepEqual(aEval,A.Node,B.Node);
  else
    Result:=False;
  end;
end;

function KeyOf(aMap : TYAMLMapping; aIndex : Integer; out aText : String) : Boolean;

begin
  Result:=aMap.Key[aIndex] is TYAMLScalar;
  if Result then
    begin
    if aMap.Key[aIndex].Tag=YAMLTagNames[yttNull] then
      aText:='null'
    else
      aText:=TYAMLScalar(aMap.Key[aIndex]).Value;
    end
  else
    aText:='';
end;

function DeepEqual(aEval : TEvaluator; A,B : TYAMLData) : Boolean;

var
  I,J,lCountA,lCountB : Integer;
  MA,MB : TYAMLMapping;
  lKey,lKeyB : String;
  lFound : Boolean;

begin
  if IsSeq(A) and IsSeq(B) then
    begin
    if A.Count<>B.Count then
      Exit(False);
    for I:=0 to A.Count-1 do
      if not ValuesEqual(aEval,aEval.NodeToValue(A[I]),aEval.NodeToValue(B[I])) then
        Exit(False);
    Exit(True);
    end;
  if IsMap(A) and IsMap(B) then
    begin
    MA:=TYAMLMapping(A);
    MB:=TYAMLMapping(B);
    lCountA:=0;
    lCountB:=0;
    for I:=0 to MB.Count-1 do
      if not MB.IsMergeKey[I] then
        Inc(lCountB);
    for I:=0 to MA.Count-1 do
      if not MA.IsMergeKey[I] then
        begin
        Inc(lCountA);
        lFound:=False;
        if KeyOf(MA,I,lKey) then
          begin
          for J:=0 to MB.Count-1 do
            if (not MB.IsMergeKey[J]) and KeyOf(MB,J,lKeyB) and (lKeyB=lKey) then
              begin
              lFound:=ValuesEqual(aEval,aEval.NodeToValue(MA[I]),aEval.NodeToValue(MB[J]));
              Break;
              end;
          end
        else
          for J:=0 to MB.Count-1 do
            if (not MB.IsMergeKey[J]) and MA.Key[I].Equals(MB.Key[J]) then
              begin
              lFound:=ValuesEqual(aEval,aEval.NodeToValue(MA[I]),aEval.NodeToValue(MB[J]));
              Break;
              end;
        if not lFound then
          Exit(False);
        end;
    Exit(lCountA=lCountB);
    end;
  Result:=False;
end;

function ValueLess(const A,B : TPValue) : Boolean;

begin
  Result:=False;
  if (A.Kind=vkNumber) and (B.Kind=vkNumber) then
    Result:=A.N<B.N
  else if (A.Kind=vkString) and (B.Kind=vkString) then
    // UTF-8 byte order is the order of the code points
    Result:=CompareStr(A.S,B.S)<0;
end;

function TEvaluator.EvalCompare(aExpr: TExpr; aCurrent: TYAMLData): Boolean;

var
  A,B : TPValue;

begin
  A:=EvalValue(aExpr.Left,aCurrent);
  B:=EvalValue(aExpr.Right,aCurrent);
  case aExpr.Op of
    coEq : Result:=ValuesEqual(Self,A,B);
    coNe : Result:=not ValuesEqual(Self,A,B);
    coLt : Result:=ValueLess(A,B);
    coLe : Result:=ValueLess(A,B) or ValuesEqual(Self,A,B);
    coGt : Result:=ValueLess(B,A);
    coGe : Result:=ValueLess(B,A) or ValuesEqual(Self,A,B);
  end;
end;

function TEvaluator.EvalValue(aExpr: TExpr; aCurrent: TYAMLData): TPValue;

var
  lList : TNodeList;

begin
  case aExpr.Kind of
    ekLiteral :
      Result:=aExpr.Lit;
    ekQuery :
      begin
      // Singular: at most one node
      lList:=Run(aExpr.Query,FRoot,aCurrent,False);
      try
        if lList.Count=1 then
          Result:=NodeToValue(TYAMLData(lList.Nodes[0]))
        else
          begin
          Result:=Default(TPValue);
          Result.Kind:=vkNothing;
          end;
      finally
        lList.Free;
      end;
      end;
    ekFunc :
      Result:=EvalFunctionValue(aExpr,aCurrent);
  else
    Result:=Default(TPValue);
  end;
end;

function TEvaluator.EvalFunctionValue(aExpr: TExpr; aCurrent: TYAMLData): TPValue;

var
  V : TPValue;
  lList : TNodeList;
  I,N : Integer;

begin
  Result:=Default(TPValue);
  Result.Kind:=vkNothing;
  case aExpr.Func of
    fkLength :
      begin
      V:=EvalValue(TExpr(aExpr.Args[0]),aCurrent);
      case V.Kind of
        vkString :
          begin
          Result.Kind:=vkNumber;
          Result.N:=CodePointCount(V.S);
          end;
        vkNode :
          begin
          Result.Kind:=vkNumber;
          if IsSeq(V.Node) then
            Result.N:=V.Node.Count
          else
            begin
            N:=0;
            for I:=0 to V.Node.Count-1 do
              if not TYAMLMapping(V.Node).IsMergeKey[I] then
                Inc(N);
            Result.N:=N;
            end;
          end;
      else
        ;
      end;
      end;
    fkCount :
      begin
      lList:=Run(TExpr(aExpr.Args[0]).Query,FRoot,aCurrent,False);
      try
        Result.Kind:=vkNumber;
        Result.N:=lList.Count;
      finally
        lList.Free;
      end;
      end;
    fkValue :
      begin
      lList:=Run(TExpr(aExpr.Args[0]).Query,FRoot,aCurrent,False);
      try
        if lList.Count=1 then
          Result:=NodeToValue(TYAMLData(lList.Nodes[0]));
      finally
        lList.Free;
      end;
      end;
  else
    ;
  end;
end;

function TEvaluator.EvalFunctionLogical(aExpr: TExpr; aCurrent: TYAMLData): Boolean;

var
  S,P : TPValue;

begin
  Result:=False;
  S:=EvalValue(TExpr(aExpr.Args[0]),aCurrent);
  P:=EvalValue(TExpr(aExpr.Args[1]),aCurrent);
  if (S.Kind<>vkString) or (P.Kind<>vkString) then
    Exit;
  Result:=IRegexpMatch(P.S,S.S,aExpr.Func=fkMatch);
end;

function TEvaluator.EvalLogical(aExpr: TExpr; aCurrent: TYAMLData): Boolean;

var
  lList : TNodeList;

begin
  case aExpr.Kind of
    ekOr : Result:=EvalLogical(aExpr.Left,aCurrent) or EvalLogical(aExpr.Right,aCurrent);
    ekAnd : Result:=EvalLogical(aExpr.Left,aCurrent) and EvalLogical(aExpr.Right,aCurrent);
    ekNot : Result:=not EvalLogical(aExpr.Left,aCurrent);
    ekCompare : Result:=EvalCompare(aExpr,aCurrent);
    ekQuery :
      begin
      lList:=Run(aExpr.Query,FRoot,aCurrent,False);
      try
        Result:=lList.Count>0;
      finally
        lList.Free;
      end;
      end;
    ekFunc : Result:=EvalFunctionLogical(aExpr,aCurrent);
  else
    Result:=False;
  end;
end;

{ TYAMLPathResult }

constructor TYAMLPathResult.Create(aWithPaths: Boolean);
begin
  FNodes:=TFPList.Create;
  if aWithPaths then
    FPaths:=TStringList.Create;
end;

destructor TYAMLPathResult.Destroy;
begin
  FNodes.Free;
  FPaths.Free;
  inherited Destroy;
end;

procedure TYAMLPathResult.Add(aNode: TYAMLData; const aPath: String);
begin
  FNodes.Add(aNode);
  if FPaths<>Nil then
    FPaths.Add(aPath);
end;

function TYAMLPathResult.GetCount: Integer;
begin
  Result:=FNodes.Count;
end;

function TYAMLPathResult.GetNode(aIndex: Integer): TYAMLData;
begin
  Result:=TYAMLData(FNodes[aIndex]);
end;

function TYAMLPathResult.GetPath(aIndex: Integer): String;
begin
  if FPaths=Nil then
    Result:=''
  else
    Result:=FPaths[aIndex];
end;

{ TYAMLPathQuery }

constructor TYAMLPathQuery.Create(const aQuery: String);

var
  P : TPathParser;

begin
  FQuery:=aQuery;
  P:=TPathParser.Create;
  try
    FRoot:=P.Parse(aQuery);
  finally
    P.Free;
  end;
end;

destructor TYAMLPathQuery.Destroy;
begin
  FRoot.Free;
  inherited Destroy;
end;

function TYAMLPathQuery.Select(aRoot: TYAMLData; aWithPaths: Boolean): TYAMLPathResult;

var
  lEval : TEvaluator;
  lList : TNodeList;
  I : Integer;

begin
  if aRoot is TYAMLStream then
    begin
    if TYAMLStream(aRoot).DocumentCount<>1 then
      raise EYAMLPath.Create(SErrPathOnlySingleDocument);
    aRoot:=TYAMLStream(aRoot).Documents[0];
    end;
  if aRoot is TYAMLDocument then
    begin
    if TYAMLDocument(aRoot).Count<>1 then
      raise EYAMLPath.Create(SErrPathOnlySingleValue);
    aRoot:=TYAMLDocument(aRoot).Items[0];
    end;
  Result:=TYAMLPathResult.Create(aWithPaths);
  try
    lEval:=TEvaluator.Create;
    try
      lEval.Root:=aRoot;
      lList:=lEval.Run(TPathQ(FRoot),aRoot,aRoot,aWithPaths);
      try
        for I:=0 to lList.Count-1 do
          if aWithPaths then
            Result.Add(TYAMLData(lList.Nodes[I]),lList.Paths[I])
          else
            Result.Add(TYAMLData(lList.Nodes[I]),'');
      finally
        lList.Free;
      end;
    finally
      lEval.Free;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function YAMLPathSelect(aRoot: TYAMLData; const aQuery: String; aWithPaths: Boolean): TYAMLPathResult;

var
  Q : TYAMLPathQuery;

begin
  Q:=TYAMLPathQuery.Create(aQuery);
  try
    Result:=Q.Select(aRoot,aWithPaths);
  finally
    Q.Free;
  end;
end;

function YAMLPathFirst(aRoot: TYAMLData; const aQuery: String): TYAMLData;

var
  R : TYAMLPathResult;

begin
  R:=YAMLPathSelect(aRoot,aQuery);
  try
    if R.Count>0 then
      Result:=R[0]
    else
      Result:=Nil;
  finally
    R.Free;
  end;
end;

end.
