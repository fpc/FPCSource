{
    This file is part of the Free Component Library
    Copyright (c) 2026 by the Free Pascal development team

    I-Regexp (RFC 9485): the regular expressions of the JSONPath match and search functions.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit fpyaml.iregexp;

{$mode objfpc}{$H+}

// I-Regexp is a small interoperable subset of regular expressions:
// alternation |, groups (), quantifiers * + ? {n} {n,} {n,m}, the any-character dot (not \n and \r),
// character classes [a-z] [^...], the escapes \( \) \* \+ \- \. \? \[ \\ \] \^ \{ \| \} \n \r \t and the
// Unicode categories \p{L} \P{Nd} ... ^ and $ are ordinary characters, there are no anchors.
// The text and the pattern are UTF-8. The expression is run as a state machine, so there is no exponential
// backtracking. A pattern that is not valid I-Regexp never matches.

interface

type
  TCodePoints = array of Cardinal;

// aFull: the whole text must match (JSONPath match); else the pattern may match anywhere (search).
// False if the pattern is not a valid I-Regexp.
function IRegexpMatch(const aPattern,aValue : String; aFull : Boolean) : Boolean;
// True if aPattern is a valid I-Regexp.
function IRegexpIsValid(const aPattern : String) : Boolean;

implementation

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.SysUtils, System.Character;
{$ELSE}
  SysUtils, Character;
{$ENDIF}

const
  MaxStates = 20000;
  MaxRepeat = 1000;

type
  EIRegexp = class(Exception);

  TStateKind = (skChar,skAny,skClass,skSplit,skMatch);

  TCharRange = record
    Lo,Hi : Cardinal;
  end;

  TCategorySet = set of TUnicodeCategory;

  TClassItem = class
    Ranges : array of TCharRange;
    Cats : TCategorySet;      // positive \p{..}
    NotCats : TCategorySet;   // \P{..}
    Negated : Boolean;
  end;

  TState = record
    Kind : TStateKind;
    Code : Cardinal;
    Cls : TClassItem;
    A,B : Integer;
  end;

  // Syntax tree
  TNodeKind = (nkChar,nkAny,nkClass,nkSeq,nkAlt,nkRepeat);

  TNode = class
    Kind : TNodeKind;
    Code : Cardinal;
    Cls : TClassItem;
    Items : array of TNode;
    Min,Max : Integer;  // nkRepeat, Max=-1: unbounded
    destructor Destroy; override;
  end;

  { TNFA }

  TNFA = class
  private
    FStates : array of TState;
    FCount : Integer;
    FClasses : array of TClassItem;
    FStart : Integer;
    function NewState(aKind : TStateKind; A,B : Integer) : Integer;
    function Build(aNode : TNode; aNext : Integer) : Integer;
  public
    destructor Destroy; override;
    procedure Compile(aRoot : TNode);
    function Run(const aText : TCodePoints; aFull : Boolean) : Boolean;
    function AddClass(aClass : TClassItem) : TClassItem;
  end;

destructor TNode.Destroy;

var
  I : Integer;

begin
  for I:=0 to High(Items) do
    Items[I].Free;
  inherited Destroy;
end;

function Decode(const S : String) : TCodePoints;

var
  I,N,L,K : Integer;
  C,V : Cardinal;

begin
  Result:=Nil;
  SetLength(Result,Length(S));
  N:=0;
  I:=1;
  while I<=Length(S) do
    begin
    C:=Ord(S[I]);
    if C<$80 then
      begin
      V:=C;
      L:=1;
      end
    else if (C and $E0)=$C0 then
      begin
      V:=C and $1F;
      L:=2;
      end
    else if (C and $F0)=$E0 then
      begin
      V:=C and $0F;
      L:=3;
      end
    else if (C and $F8)=$F0 then
      begin
      V:=C and $07;
      L:=4;
      end
    else
      begin
      V:=C;
      L:=1;
      end;
    for K:=1 to L-1 do
      if I+K<=Length(S) then
        V:=(V shl 6) or (Ord(S[I+K]) and $3F);
    Result[N]:=V;
    Inc(N);
    Inc(I,L);
    end;
  SetLength(Result,N);
end;

{ Parser }

type

  { TParser }

  TParser = class
  private
    FText : TCodePoints;
    FPos : Integer;
    FNFA : TNFA;
    procedure Fail;
    function More : Boolean;
    function Cur : Cardinal;
    function ParseAlt : TNode;
    function ParseBranch : TNode;
    function ParsePiece : TNode;
    function ParseAtom : TNode;
    function ParseInt : Integer;
    function ParseClass : TClassItem;
    procedure ParseCategory(aItem : TClassItem; aNegated : Boolean);
    function ParseEscapeChar : Cardinal;
    procedure AddRange(aItem : TClassItem; aLo,aHi : Cardinal);
  public
    constructor Create(aNFA : TNFA);
    function Parse(const aPattern : String) : TNode;
  end;

constructor TParser.Create(aNFA: TNFA);
begin
  FNFA:=aNFA;
end;

procedure TParser.Fail;
begin
  raise EIRegexp.Create('invalid I-Regexp');
end;

function TParser.More: Boolean;
begin
  Result:=FPos<Length(FText);
end;

function TParser.Cur: Cardinal;
begin
  if More then
    Result:=FText[FPos]
  else
    Result:=0;
end;

function TParser.Parse(const aPattern: String): TNode;
begin
  FText:=Decode(aPattern);
  FPos:=0;
  Result:=ParseAlt;
  if More then
    begin
    Result.Free;
    Fail;
    end;
end;

function TParser.ParseAlt: TNode;

var
  lAlt : TNode;
  N : Integer;

begin
  Result:=ParseBranch;
  try
    if More and (Cur=Ord('|')) then
      begin
      lAlt:=TNode.Create;
      lAlt.Kind:=nkAlt;
      SetLength(lAlt.Items,1);
      lAlt.Items[0]:=Result;
      Result:=lAlt;
      while More and (Cur=Ord('|')) do
        begin
        Inc(FPos);
        N:=Length(lAlt.Items);
        SetLength(lAlt.Items,N+1);
        lAlt.Items[N]:=Nil;
        lAlt.Items[N]:=ParseBranch;
        end;
      end;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseBranch: TNode;

var
  N : Integer;

begin
  Result:=TNode.Create;
  Result.Kind:=nkSeq;
  try
    while More and (Cur<>Ord('|')) and (Cur<>Ord(')')) do
      begin
      N:=Length(Result.Items);
      SetLength(Result.Items,N+1);
      Result.Items[N]:=Nil;
      Result.Items[N]:=ParsePiece;
      end;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseInt: Integer;

var
  lStart : Integer;
  V : Int64;

begin
  lStart:=FPos;
  V:=0;
  while More and (Cur>=Ord('0')) and (Cur<=Ord('9')) do
    begin
    V:=V*10+Int64(Cur-Ord('0'));
    if V>100000 then
      Fail;
    Inc(FPos);
    end;
  if FPos=lStart then
    Fail;
  Result:=V;
end;

function TParser.ParsePiece: TNode;

var
  lRep : TNode;
  lMin,lMax : Integer;
  lQuant : Boolean;

begin
  Result:=ParseAtom;
  try
    lQuant:=True;
    lMin:=0;
    lMax:=-1;
    if More then
      case Cur of
        Ord('*') : Inc(FPos);
        Ord('+') :
          begin
          lMin:=1;
          Inc(FPos);
          end;
        Ord('?') :
          begin
          lMax:=1;
          Inc(FPos);
          end;
        Ord('{') :
          begin
          Inc(FPos);
          lMin:=ParseInt;
          lMax:=lMin;
          if More and (Cur=Ord(',')) then
            begin
            Inc(FPos);
            if More and (Cur=Ord('}')) then
              lMax:=-1
            else
              lMax:=ParseInt;
            end;
          if not (More and (Cur=Ord('}'))) then
            Fail;
          Inc(FPos);
          if (lMax>=0) and (lMax<lMin) then
            Fail;
          if (lMin>MaxRepeat) or (lMax>MaxRepeat) then
            Fail;
          end;
      else
        lQuant:=False;
      end
    else
      lQuant:=False;
    if lQuant then
      begin
      lRep:=TNode.Create;
      lRep.Kind:=nkRepeat;
      SetLength(lRep.Items,1);
      lRep.Items[0]:=Result;
      Result:=lRep;
      lRep.Min:=lMin;
      lRep.Max:=lMax;
      end;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseEscapeChar: Cardinal;
// After the backslash: a single character escape

begin
  case Cur of
    Ord('('),Ord(')'),Ord('*'),Ord('+'),Ord('-'),Ord('.'),Ord('?'),Ord('['),Ord('\'),Ord(']'),Ord('^'),
    Ord('{'),Ord('|'),Ord('}') : Result:=Cur;
    Ord('n') : Result:=10;
    Ord('r') : Result:=13;
    Ord('t') : Result:=9;
  else
    Fail;
    Result:=0;
  end;
  Inc(FPos);
end;

procedure TParser.AddRange(aItem: TClassItem; aLo, aHi: Cardinal);

var
  N : Integer;

begin
  if aHi<aLo then
    Fail;
  N:=Length(aItem.Ranges);
  SetLength(aItem.Ranges,N+1);
  aItem.Ranges[N].Lo:=aLo;
  aItem.Ranges[N].Hi:=aHi;
end;

procedure TParser.ParseCategory(aItem: TClassItem; aNegated: Boolean);
// After \p or \P: {Name}

var
  lName : String;
  lCats : TCategorySet;

begin
  if Cur<>Ord('{') then
    Fail;
  Inc(FPos);
  lName:='';
  while More and (Cur<>Ord('}')) do
    begin
    if Cur>127 then
      Fail;
    lName:=lName+Chr(Cur);
    Inc(FPos);
    end;
  if not More then
    Fail;
  Inc(FPos);
  case lName of
    'L' : lCats:=[TUnicodeCategory.ucUppercaseLetter,TUnicodeCategory.ucLowercaseLetter,TUnicodeCategory.ucTitlecaseLetter,
                  TUnicodeCategory.ucModifierLetter,TUnicodeCategory.ucOtherLetter];
    'Lu' : lCats:=[TUnicodeCategory.ucUppercaseLetter];
    'Ll' : lCats:=[TUnicodeCategory.ucLowercaseLetter];
    'Lt' : lCats:=[TUnicodeCategory.ucTitlecaseLetter];
    'Lm' : lCats:=[TUnicodeCategory.ucModifierLetter];
    'Lo' : lCats:=[TUnicodeCategory.ucOtherLetter];
    'M' : lCats:=[TUnicodeCategory.ucNonSpacingMark,TUnicodeCategory.ucCombiningMark,TUnicodeCategory.ucEnclosingMark];
    'Mn' : lCats:=[TUnicodeCategory.ucNonSpacingMark];
    'Mc' : lCats:=[TUnicodeCategory.ucCombiningMark];
    'Me' : lCats:=[TUnicodeCategory.ucEnclosingMark];
    'N' : lCats:=[TUnicodeCategory.ucDecimalNumber,TUnicodeCategory.ucLetterNumber,TUnicodeCategory.ucOtherNumber];
    'Nd' : lCats:=[TUnicodeCategory.ucDecimalNumber];
    'Nl' : lCats:=[TUnicodeCategory.ucLetterNumber];
    'No' : lCats:=[TUnicodeCategory.ucOtherNumber];
    'P' : lCats:=[TUnicodeCategory.ucConnectPunctuation,TUnicodeCategory.ucDashPunctuation,TUnicodeCategory.ucOpenPunctuation,
                  TUnicodeCategory.ucClosePunctuation,TUnicodeCategory.ucInitialPunctuation,TUnicodeCategory.ucFinalPunctuation,
                  TUnicodeCategory.ucOtherPunctuation];
    'Pc' : lCats:=[TUnicodeCategory.ucConnectPunctuation];
    'Pd' : lCats:=[TUnicodeCategory.ucDashPunctuation];
    'Ps' : lCats:=[TUnicodeCategory.ucOpenPunctuation];
    'Pe' : lCats:=[TUnicodeCategory.ucClosePunctuation];
    'Pi' : lCats:=[TUnicodeCategory.ucInitialPunctuation];
    'Pf' : lCats:=[TUnicodeCategory.ucFinalPunctuation];
    'Po' : lCats:=[TUnicodeCategory.ucOtherPunctuation];
    'S' : lCats:=[TUnicodeCategory.ucMathSymbol,TUnicodeCategory.ucCurrencySymbol,TUnicodeCategory.ucModifierSymbol,
                  TUnicodeCategory.ucOtherSymbol];
    'Sm' : lCats:=[TUnicodeCategory.ucMathSymbol];
    'Sc' : lCats:=[TUnicodeCategory.ucCurrencySymbol];
    'Sk' : lCats:=[TUnicodeCategory.ucModifierSymbol];
    'So' : lCats:=[TUnicodeCategory.ucOtherSymbol];
    'Z' : lCats:=[TUnicodeCategory.ucSpaceSeparator,TUnicodeCategory.ucLineSeparator,TUnicodeCategory.ucParagraphSeparator];
    'Zs' : lCats:=[TUnicodeCategory.ucSpaceSeparator];
    'Zl' : lCats:=[TUnicodeCategory.ucLineSeparator];
    'Zp' : lCats:=[TUnicodeCategory.ucParagraphSeparator];
    'C' : lCats:=[TUnicodeCategory.ucControl,TUnicodeCategory.ucFormat,TUnicodeCategory.ucSurrogate,TUnicodeCategory.ucPrivateUse,
                  TUnicodeCategory.ucUnassigned];
    'Cc' : lCats:=[TUnicodeCategory.ucControl];
    'Cf' : lCats:=[TUnicodeCategory.ucFormat];
    'Cs' : lCats:=[TUnicodeCategory.ucSurrogate];
    'Co' : lCats:=[TUnicodeCategory.ucPrivateUse];
    'Cn' : lCats:=[TUnicodeCategory.ucUnassigned];
  else
    Fail;
    lCats:=[];
  end;
  if aNegated then
    aItem.NotCats:=aItem.NotCats+lCats
  else
    aItem.Cats:=aItem.Cats+lCats;
end;

function TParser.ParseClass: TClassItem;
// After [

var
  lLo,lHi : Cardinal;
  lFirst : Boolean;

  function ClassChar : Cardinal;
  begin
    if not More then
      Fail;
    if Cur=Ord('\') then
      begin
      Inc(FPos);
      Result:=ParseEscapeChar;
      end
    else
      begin
      Result:=Cur;
      // Not allowed unescaped: [ \ ] and a dash that is not at the start or end
      if (Result=Ord('[')) then
        Fail;
      Inc(FPos);
      end;
  end;

begin
  Result:=FNFA.AddClass(TClassItem.Create);
  if More and (Cur=Ord('^')) then
    begin
    Result.Negated:=True;
    Inc(FPos);
    end;
  lFirst:=True;
  while True do
    begin
    if not More then
      Fail;
    if Cur=Ord(']') then
      begin
      if lFirst then
        Fail;
      Inc(FPos);
      Break;
      end;
    if (Cur=Ord('\')) and (FPos+1<Length(FText)) and ((FText[FPos+1]=Ord('p')) or (FText[FPos+1]=Ord('P'))) then
      begin
      lHi:=FText[FPos+1];
      Inc(FPos,2);
      ParseCategory(Result,lHi=Ord('P'));
      end
    else if (Cur=Ord('-')) then
      begin
      // A dash is a character at the start or the end of the class
      if lFirst or ((FPos+1<Length(FText)) and (FText[FPos+1]=Ord(']'))) then
        begin
        AddRange(Result,Ord('-'),Ord('-'));
        Inc(FPos);
        end
      else
        Fail;
      end
    else
      begin
      lLo:=ClassChar;
      if More and (Cur=Ord('-')) and (FPos+1<Length(FText)) and (FText[FPos+1]<>Ord(']')) then
        begin
        Inc(FPos);
        lHi:=ClassChar;
        AddRange(Result,lLo,lHi);
        end
      else
        AddRange(Result,lLo,lLo);
      end;
    lFirst:=False;
    end;
end;

function TParser.ParseAtom: TNode;

var
  lCls : TClassItem;
  lNeg : Boolean;

begin
  Result:=TNode.Create;
  try
    if not More then
      Fail;
    case Cur of
      Ord('*'),Ord('+'),Ord('?'),Ord('{'),Ord('}'),Ord(']'),Ord(')') : Fail;
      Ord('('):
        begin
        Inc(FPos);
        Result.Free;
        Result:=Nil;
        Result:=ParseAlt;
        if not (More and (Cur=Ord(')'))) then
          Fail;
        Inc(FPos);
        end;
      Ord('.'):
        begin
        Result.Kind:=nkAny;
        Inc(FPos);
        end;
      Ord('['):
        begin
        Inc(FPos);
        Result.Kind:=nkClass;
        Result.Cls:=ParseClass;
        end;
      Ord('\'):
        begin
        Inc(FPos);
        if More and ((Cur=Ord('p')) or (Cur=Ord('P'))) then
          begin
          lCls:=FNFA.AddClass(TClassItem.Create);
          lNeg:=Cur=Ord('P');
          Inc(FPos);
          ParseCategory(lCls,lNeg);
          Result.Kind:=nkClass;
          Result.Cls:=lCls;
          end
        else
          begin
          Result.Kind:=nkChar;
          Result.Code:=ParseEscapeChar;
          end;
        end;
      Ord('|'): Fail;
    else
      Result.Kind:=nkChar;
      Result.Code:=Cur;
      Inc(FPos);
    end;
  except
    Result.Free;
    raise;
  end;
end;

{ NFA }

destructor TNFA.Destroy;

var
  I : Integer;

begin
  for I:=0 to High(FClasses) do
    FClasses[I].Free;
  inherited Destroy;
end;

function TNFA.AddClass(aClass: TClassItem): TClassItem;

var
  N : Integer;

begin
  N:=Length(FClasses);
  SetLength(FClasses,N+1);
  FClasses[N]:=aClass;
  Result:=aClass;
end;

function TNFA.NewState(aKind: TStateKind; A, B: Integer): Integer;
begin
  if FCount>=MaxStates then
    raise EIRegexp.Create('I-Regexp too large');
  if FCount>=Length(FStates) then
    SetLength(FStates,FCount*2+16);
  FStates[FCount].Kind:=aKind;
  FStates[FCount].Code:=0;
  FStates[FCount].Cls:=Nil;
  FStates[FCount].A:=A;
  FStates[FCount].B:=B;
  Result:=FCount;
  Inc(FCount);
end;

function TNFA.Build(aNode: TNode; aNext: Integer): Integer;
// Returns the entry state of the machine for aNode that continues at aNext

var
  I,J,lLoop,lEntry : Integer;

begin
  case aNode.Kind of
    nkChar :
      begin
      Result:=NewState(skChar,aNext,-1);
      FStates[Result].Code:=aNode.Code;
      end;
    nkAny :
      Result:=NewState(skAny,aNext,-1);
    nkClass :
      begin
      Result:=NewState(skClass,aNext,-1);
      FStates[Result].Cls:=aNode.Cls;
      end;
    nkSeq :
      begin
      Result:=aNext;
      for I:=High(aNode.Items) downto 0 do
        Result:=Build(aNode.Items[I],Result);
      end;
    nkAlt :
      begin
      Result:=Build(aNode.Items[High(aNode.Items)],aNext);
      for I:=High(aNode.Items)-1 downto 0 do
        Result:=NewState(skSplit,Build(aNode.Items[I],aNext),Result);
      end;
    nkRepeat :
      begin
      if aNode.Max<0 then
        begin
        // Min copies, then a loop
        lLoop:=NewState(skSplit,-1,aNext);
        FStates[lLoop].A:=Build(aNode.Items[0],lLoop);
        Result:=lLoop;
        for J:=1 to aNode.Min do
          Result:=Build(aNode.Items[0],Result);
        end
      else
        begin
        // Max-Min optional copies, after Min copies
        Result:=aNext;
        for J:=1 to aNode.Max-aNode.Min do
          begin
          lEntry:=Build(aNode.Items[0],Result);
          Result:=NewState(skSplit,lEntry,aNext);
          end;
        for J:=1 to aNode.Min do
          Result:=Build(aNode.Items[0],Result);
        end;
      end;
  end;
end;

procedure TNFA.Compile(aRoot: TNode);

var
  lMatch : Integer;

begin
  FCount:=0;
  SetLength(FStates,32);
  lMatch:=NewState(skMatch,-1,-1);
  FStart:=Build(aRoot,lMatch);
end;

function ClassMatches(aCls : TClassItem; aCode : Cardinal) : Boolean;

var
  I : Integer;
  lCat : TUnicodeCategory;

begin
  Result:=False;
  for I:=0 to High(aCls.Ranges) do
    if (aCode>=aCls.Ranges[I].Lo) and (aCode<=aCls.Ranges[I].Hi) then
      begin
      Result:=True;
      Break;
      end;
  if (not Result) and ((aCls.Cats<>[]) or (aCls.NotCats<>[])) then
    begin
    if aCode<=$10FFFF then
      lCat:=TCharacter.GetUnicodeCategory(TCharacter.ConvertFromUtf32(UCS4Char(aCode)),1)
    else
      lCat:=TUnicodeCategory.ucUnassigned;
    if lCat in aCls.Cats then
      Result:=True
    else if (aCls.NotCats<>[]) and not (lCat in aCls.NotCats) then
      Result:=True;
    end;
  if aCls.Negated then
    Result:=not Result;
end;

function TNFA.Run(const aText: TCodePoints; aFull: Boolean): Boolean;

var
  lCur,lNext : array of Integer;
  lCurN,lNextN : Integer;
  lMark : array of Integer;
  lGen,lPos : Integer;
  I : Integer;
  lMatched : Boolean;

  procedure AddState(var aList : array of Integer; var aN : Integer; aState : Integer);
  // With epsilon closure
  begin
    if (aState<0) or (lMark[aState]=lGen) then
      Exit;
    lMark[aState]:=lGen;
    if FStates[aState].Kind=skSplit then
      begin
      AddState(aList,aN,FStates[aState].A);
      AddState(aList,aN,FStates[aState].B);
      end
    else
      begin
      if FStates[aState].Kind=skMatch then
        lMatched:=True;
      aList[aN]:=aState;
      Inc(aN);
      end;
  end;

  function Step(const aCode : Cardinal; aState : Integer) : Boolean;
  begin
    case FStates[aState].Kind of
      skChar : Result:=aCode=FStates[aState].Code;
      skAny : Result:=(aCode<>10) and (aCode<>13);
      skClass : Result:=ClassMatches(FStates[aState].Cls,aCode);
    else
      Result:=False;
    end;
  end;

var
  J : Integer;
  lTmp : array of Integer;

begin
  SetLength(lCur,FCount+1);
  SetLength(lNext,FCount+1);
  SetLength(lMark,FCount+1);
  for I:=0 to FCount do
    lMark[I]:=-1;
  lGen:=0;
  lCurN:=0;
  lPos:=0;
  lMatched:=False;
  AddState(lCur,lCurN,FStart);
  for I:=0 to High(aText) do
    begin
    if (not aFull) and lMatched then
      Exit(True);
    Inc(lGen);
    lPos:=I+1;
    lNextN:=0;
    lMatched:=False;
    for J:=0 to lCurN-1 do
      if (FStates[lCur[J]].Kind<>skMatch) and Step(aText[I],lCur[J]) then
        AddState(lNext,lNextN,FStates[lCur[J]].A);
    if not aFull then
      AddState(lNext,lNextN,FStart);  // a match can start at the next position
    lTmp:=lCur;
    lCur:=lNext;
    lNext:=lTmp;
    lCurN:=lNextN;
    end;
  Result:=lMatched;
end;

function CompilePattern(const aPattern : String; out aNFA : TNFA) : Boolean;

var
  lParser : TParser;
  lRoot : TNode;

begin
  Result:=False;
  aNFA:=TNFA.Create;
  lParser:=TParser.Create(aNFA);
  try
    try
      lRoot:=lParser.Parse(aPattern);
      try
        aNFA.Compile(lRoot);
        Result:=True;
      finally
        lRoot.Free;
      end;
    except
      on EIRegexp do
        Result:=False;
    end;
  finally
    lParser.Free;
    if not Result then
      FreeAndNil(aNFA);
  end;
end;

function IRegexpIsValid(const aPattern: String): Boolean;

var
  lNFA : TNFA;

begin
  Result:=CompilePattern(aPattern,lNFA);
  lNFA.Free;
end;

function IRegexpMatch(const aPattern, aValue: String; aFull: Boolean): Boolean;

var
  lNFA : TNFA;

begin
  Result:=False;
  if not CompilePattern(aPattern,lNFA) then
    Exit;
  try
    Result:=lNFA.Run(Decode(aValue),aFull);
  finally
    lNFA.Free;
  end;
end;

end.
