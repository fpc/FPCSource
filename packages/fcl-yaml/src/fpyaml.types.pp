{
    This file is part of the Free Component Library
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    YAML basic types

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit fpyaml.types;

{$mode ObjFPC}
{$H+}
{$modeswitch advancedrecords}
{$modeswitch typehelpers}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses System.SysUtils, fpyaml.strings;
{$ELSE}
uses SysUtils, fpyaml.strings;
{$ENDIF}

Type
  EYAML = class(Exception);

  TYAMLString = AnsiString;

  { TYAMLVersion }

  TYAMLVersion = record
    Major: Integer;
    Minor: Integer;
    Constructor Create(const aMajor, aMinor : Integer);
    function ToString : String;
    function IsEmpty : Boolean;
  end;

  { TYAMLTag }

  TYAMLTag = record
    Handle: TYAMLString;
    Prefix: TYAMLString;
    constructor Create(const aHandle, aPrefix: TYAMLString);
  end;
  TYAMLTagArray = Array of TYamlTag;
  TYAMLStringArray = Array of TYAMLString;

  TYAMLTagType = (yttCustom,yttNull,yttBoolean,yttString,yttInteger,yttFloat,yttTimeStamp,yttSequence,yttMap);

  { TYAMLTagTypeHelper }

  TYAMLTagTypeHelper = Type helper for TYAMLTagType
  private
    procedure SetAsString(const AValue: String);
  public
    class function FromString(const aString : String) : TYAMLTagType; static;
    function ToString: String;
    Property AsString : String Read ToString Write SetAsString;
  end;

  TYAMLScalarKind = (
    yskPlain,
    yskSingle,
    yskDouble,
    yskLiteral,
    yskFolded);

  TYAMLCollectionKind = (
    yckBlock,
    yckFlow);

Const
  YAMLTagNames : Array[TYAMLTagType] of string = (
  '',
  'tag:yaml.org,2002:null',
  'tag:yaml.org,2002:bool',
  'tag:yaml.org,2002:str',
  'tag:yaml.org,2002:int',
  'tag:yaml.org,2002:float',
  'tag:yaml.org,2002:timestamp',
  'tag:yaml.org,2002:seq',
  'tag:yaml.org,2002:map');

  // The YAML 1.1 merge key type (not part of YAML 1.2): <<
  YAMLMergeTag = 'tag:yaml.org,2002:merge';

Function IsYAMLFileName(const aFileName : string) : Boolean;

{ YAML 1.2.2 core schema (chapter 10.3): determine the type of a plain scalar. }
Function YAMLCoreScalarType(const aValue : TYAMLString) : TYAMLTagType;
{ Conversions following the core schema notations (0x1F, 0o17, .inf, .nan, True ...) }
Function TryYAMLStrToInt64(const aValue : TYAMLString; out aResult : Int64) : Boolean;
Function TryYAMLStrToFloat(const aValue : TYAMLString; out aResult : Double) : Boolean;
Function TryYAMLStrToBool(const aValue : TYAMLString; out aResult : Boolean) : Boolean;
Function IsYAMLNullStr(const aValue : TYAMLString) : Boolean;
{ YAML 1.1 notations (not YAML 1.2): yes/no/on/off, 0b1010, 0777 (octal), 1_000 and 1_000.5.
  Returns the type of a plain scalar under YAML 1.1 rules (null and the other core notations as in 1.2).
  aCore is the value in a core schema notation (true, 511, 1000), to be converted with the functions above.
  Not supported: y/n (ambiguous), sexagesimal numbers (1:30), 0o17 stays an integer. }
Function YAML11ScalarType(const aValue : TYAMLString; out aCore : TYAMLString) : TYAMLTagType;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.Math;
{$ELSE}
uses Math;
{$ENDIF}


{ TYAMLVersion }

constructor TYAMLVersion.Create(const aMajor, aMinor: Integer);
begin
  Major:=aMajor;
  Minor:=aMinor;
end;

function TYAMLVersion.ToString: String;
begin
  Result:=Format('%d.%d',[Major,Minor]);
end;

function TYAMLVersion.IsEmpty: Boolean;
begin
  Result:=(Major=0) and (Minor=0);
end;

{ TYAMLTag }

constructor TYAMLTag.Create(const aHandle, aPrefix: TYAMLString);
begin
  Handle:=aHandle;
  Prefix:=aPrefix;
end;

{ TYAMLTagTypeHelper }

procedure TYAMLTagTypeHelper.SetAsString(const AValue: String);
var
  T : TYAMLTagType;

begin
  Self:=yttCustom;
  for T in TYAMLTagType do
    if T.ToString=aValue then
      begin
      Self:=T;
      exit;
      end;
end;

class function TYAMLTagTypeHelper.FromString(const aString: String): TYAMLTagType;
begin
  Result:=Default(TYAMLTagType);
  Result.AsString:=aString;
end;

function TYAMLTagTypeHelper.ToString: String;
begin
  Result:=YAMLTagNames[Self];
end;

Function IsYAMLFileName(const aFileName : string) : Boolean;

var
  Ext : string;

begin
  Ext:=ExtractFileExt(aFileName);
  Result:=SameText(YamlExt1,Ext) or SameText(YamlExt2,Ext);
end;


Function IsYAMLNullStr(const aValue : TYAMLString) : Boolean;

begin
  Result:=(aValue='') or (aValue='~') or (aValue='null') or (aValue='Null') or (aValue='NULL');
end;


Function TryYAMLStrToBool(const aValue : TYAMLString; out aResult : Boolean) : Boolean;

begin
  Result:=True;
  if (aValue='true') or (aValue='True') or (aValue='TRUE') then
    aResult:=True
  else if (aValue='false') or (aValue='False') or (aValue='FALSE') then
    aResult:=False
  else
    Result:=False;
end;


Function AllCharsIn(const S : TYAMLString; aFrom : Integer; const aSet : TSysCharSet) : Boolean;

var
  I : Integer;

begin
  Result:=aFrom<=Length(S);
  I:=aFrom;
  While Result and (I<=Length(S)) do
    begin
    Result:=S[I] in aSet;
    Inc(I);
    end;
end;


Function TryYAMLStrToInt64(const aValue : TYAMLString; out aResult : Int64) : Boolean;

var
  S : TYAMLString;
  I,lCode : Integer;
  Q : QWord;

begin
  Result:=False;
  aResult:=0;
  S:=aValue;
  if Length(S)=0 then
    exit;
  if (Length(S)>2) and (S[1]='0') and (S[2]='x') then
    begin
    if not AllCharsIn(S,3,['0'..'9','a'..'f','A'..'F']) then
      exit;
    Val('$'+Copy(S,3,Length(S)-2),Q,lCode);
    Result:=(lCode=0) and (Q<=QWord(High(Int64)));
    if Result then
      aResult:=Int64(Q);
    end
  else if (Length(S)>2) and (S[1]='0') and (S[2]='o') then
    begin
    if not AllCharsIn(S,3,['0'..'7']) or (Length(S)>23) then
      exit;
    Q:=0;
    For I:=3 to Length(S) do
      Q:=(Q shl 3) or QWord(Ord(S[I])-Ord('0'));
    Result:=(Q<=QWord(High(Int64)));
    if Result then
      aResult:=Int64(Q);
    end
  else
    begin
    I:=1;
    if S[1] in ['-','+'] then
      I:=2;
    if not AllCharsIn(S,I,['0'..'9']) then
      exit;
    if S[1]='+' then
      Delete(S,1,1);
    Val(S,aResult,lCode);
    Result:=(lCode=0);
    end;
end;


Function IsYAMLFloatStr(const S : TYAMLString) : Boolean;
// [-+]? ( \. [0-9]+ | [0-9]+ ( \. [0-9]* )? ) ( [eE] [-+]? [0-9]+ )?

var
  I,L,lDigits : Integer;

begin
  Result:=False;
  L:=Length(S);
  I:=1;
  if (I<=L) and (S[I] in ['-','+']) then
    Inc(I);
  lDigits:=0;
  While (I<=L) and (S[I] in ['0'..'9']) do
    begin
    Inc(I);
    Inc(lDigits);
    end;
  if (I<=L) and (S[I]='.') then
    begin
    Inc(I);
    While (I<=L) and (S[I] in ['0'..'9']) do
      begin
      Inc(I);
      Inc(lDigits);
      end;
    end;
  if lDigits=0 then
    exit;
  if (I<=L) and (S[I] in ['e','E']) then
    begin
    Inc(I);
    if (I<=L) and (S[I] in ['-','+']) then
      Inc(I);
    if not ((I<=L) and (S[I] in ['0'..'9'])) then
      exit;
    While (I<=L) and (S[I] in ['0'..'9']) do
      Inc(I);
    end;
  Result:=I>L;
end;


Function TryYAMLStrToFloat(const aValue : TYAMLString; out aResult : Double) : Boolean;

var
  S : TYAMLString;
  lCode,P : Integer;
  lNeg : Boolean;

begin
  Result:=True;
  aResult:=0;
  S:=aValue;
  if (S='.nan') or (S='.NaN') or (S='.NAN') then
    begin
    aResult:=NaN;
    exit;
    end;
  lNeg:=(S<>'') and (S[1]='-');
  if (S<>'') and (S[1] in ['-','+']) then
    Delete(S,1,1);
  if (S='.inf') or (S='.Inf') or (S='.INF') then
    begin
    if lNeg then
      aResult:=NegInfinity
    else
      aResult:=Infinity;
    exit;
    end;
  Result:=IsYAMLFloatStr(aValue);
  if not Result then
    exit;
  // Normalize the notations Val() does not understand: ".5", "5.", "5.e3"
  if S[1]='.' then
    S:='0'+S;
  P:=Pos('.',S);
  if (P>0) and ((P=Length(S)) or not (S[P+1] in ['0'..'9'])) then
    Insert('0',S,P+1);
  Val(S,aResult,lCode);
  Result:=(lCode=0);
  if Result and lNeg then
    aResult:=-aResult;
end;


Function YAMLCoreScalarType(const aValue : TYAMLString) : TYAMLTagType;

var
  B : Boolean;
  I : Integer;
  D : Double;

begin
  if IsYAMLNullStr(aValue) then
    Exit(yttNull);
  // Quick exit: everything else starts with a digit, sign, dot or t/f
  if not (aValue[1] in ['0'..'9','-','+','.','t','T','f','F']) then
    Exit(yttString);
  if TryYAMLStrToBool(aValue,B) then
    Exit(yttBoolean);
  if (Length(aValue)>2) and (aValue[1]='0') and (aValue[2]='x') then
    begin
    if AllCharsIn(aValue,3,['0'..'9','a'..'f','A'..'F']) then
      Exit(yttInteger);
    Exit(yttString);
    end;
  if (Length(aValue)>2) and (aValue[1]='0') and (aValue[2]='o') then
    begin
    if AllCharsIn(aValue,3,['0'..'7']) then
      Exit(yttInteger);
    Exit(yttString);
    end;
  I:=1;
  if aValue[1] in ['-','+'] then
    I:=2;
  if AllCharsIn(aValue,I,['0'..'9']) then
    Exit(yttInteger);
  if TryYAMLStrToFloat(aValue,D) then
    Exit(yttFloat);
  Result:=yttString;
end;


Function YAML11ScalarType(const aValue : TYAMLString; out aCore : TYAMLString) : TYAMLTagType;

var
  S,lDigits : TYAMLString;
  I,lStart : Integer;
  lNeg : Boolean;
  Q : QWord;
  lBits,lMax : Integer;
  lBase : Byte;
  lDig : Integer;
  lOK : Boolean;

begin
  aCore:=aValue;
  if aValue='' then
    Exit(YAMLCoreScalarType(aValue));
  // Booleans
  if (aValue='yes') or (aValue='Yes') or (aValue='YES') or (aValue='on') or (aValue='On') or (aValue='ON') then
    begin
    aCore:='true';
    Exit(yttBoolean);
    end;
  if (aValue='no') or (aValue='No') or (aValue='NO') or (aValue='off') or (aValue='Off') or (aValue='OFF') then
    begin
    aCore:='false';
    Exit(yttBoolean);
    end;
  if not (aValue[1] in ['0'..'9','-','+','.']) then
    Exit(YAMLCoreScalarType(aValue));
  // Integers and floats with underscores, binary and octal integers.
  S:=aValue;
  lNeg:=S[1]='-';
  lStart:=1;
  if S[1] in ['-','+'] then
    lStart:=2;
  if (Length(S)>lStart) and (S[lStart]='0') and (S[lStart+1] in ['b','x','0'..'9','_']) then
    begin
    // 0b101, 0777, -0xFF: base 2, 8 or 16 (a sign is allowed for all of them), '_' are ignored
    if S[lStart+1]='b' then
      begin
      lBase:=2;
      lDigits:=Copy(S,lStart+2,Length(S));
      lMax:=1;
      end
    else if S[lStart+1]='x' then
      begin
      lBase:=16;
      lDigits:=Copy(S,lStart+2,Length(S));
      lMax:=15;
      end
    else
      begin
      lBase:=8;
      lDigits:=Copy(S,lStart+1,Length(S));
      lMax:=7;
      end;
    lOK:=lDigits<>'';
    Q:=0;
    lBits:=0;
    for I:=1 to Length(lDigits) do
      if lDigits[I]<>'_' then
        begin
        lDig:=-1;
        case lDigits[I] of
          '0'..'9' : lDig:=Ord(lDigits[I])-Ord('0');
          'a'..'f' : lDig:=Ord(lDigits[I])-Ord('a')+10;
          'A'..'F' : lDig:=Ord(lDigits[I])-Ord('A')+10;
        end;
        if (lDig>=0) and (lDig<=lMax) then
          begin
          if Q>(High(QWord) div lBase) then
            lBits:=1;  // too big for 64 bits: leave the text
          Q:=Q*lBase+QWord(lDig);
          end
        else
          lOK:=False;
        end;
    if not lOK then
      Exit(yttString);
    if lBits=0 then
      begin
      if Q>QWord(High(Int64)) then
        aCore:=S  // out of range for Int64: reported when converted
      else
        begin
        aCore:=IntToStr(Int64(Q));
        if lNeg then
          aCore:='-'+aCore;
        end;
      end;
    Exit(yttInteger);
    end;
  if Pos('_',S)>0 then
    begin
    // 1_000, 0x_FF, 1_000.5: all other characters must belong to a number
    if not (S[lStart] in ['0'..'9']) or not AllCharsIn(S,lStart,['0'..'9','a'..'f','A'..'F','x','_','.','+','-']) then
      Exit(yttString);
    S:=StringReplace(S,'_','',[rfReplaceAll]);
    Result:=YAMLCoreScalarType(S);
    if Result in [yttInteger,yttFloat] then
      aCore:=S
    else
      Result:=yttString;
    Exit;
  end;
  Result:=YAMLCoreScalarType(aValue);
end;


end.
