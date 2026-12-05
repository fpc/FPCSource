{
    This file is part of the Free Pascal Run time library.
    Copyright (c) 2022 by Michael Van Canneyt (michael@freepascal.org)

    This file contains the tests for the CSS parser

    See the File COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit tcCSSParser;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, FpcUnit.Test, FpcUnit.Registry,
  FpCss.Parser, FpCss.Tree, FpCss.Scanner;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, fpcunit, testregistry, fpcssparser, fpcsstree,
  fpCSSScanner;
{$ENDIF FPC_DOTTEDUNITS}

type

  { TTestBaseCSSParser }

  TTestBaseCSSParser = class(TTestCase)
  Private
    FParseResult: TCSSElement;
    FSkipInvalid: boolean;
    FSource : TStringStream;
    FParser : TCSSParser;
    FToFree: TCSSElement;
    procedure Clear;
    function GetFirstRule: TCSSRuleElement;
    function GetFirstInlineDeclaration: TCSSDeclarationElement;
    function OnScannerWarn(Sender: TObject; Msg: string; aRow, aCol: integer): boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    Procedure CreateParser(Const ASource : string);
    procedure Parse;
    procedure ParseInline;
    procedure Parse(Const aSource : String);
    procedure ParseInline(Const aSource : String);
    function ParseRule(Const aSource : String) : TCSSRuleElement;
    procedure AssertEquals(AMessage: String; AExpected, AActual: TCSSUnit);   overload;
    procedure AssertEquals(AMessage: String; AExpected, AActual: TCSSBinaryOperation);   overload;
    Function CheckClass(Const aMsg : String; aExpectedClass : TCSSElementClass; aActual : TCSSElement) : TCSSElement;
    Function CheckDeclaration(aRule : TCSSRuleElement; aIndex : Integer) : TCSSDeclarationElement;
    Function CheckDeclaration(aRule : TCSSRuleElement; aIndex : Integer; const AKey : String) : TCSSDeclarationElement;
    Function CheckSelector(aRule : TCSSRuleElement; aIndex : Integer) : TCSSElement;
    Function CheckSelector(aRule : TCSSRuleElement; aIndex : Integer; const aName : String) : TCSSElement;
    function CheckList(aList: TCSSListElement; aIndex: Integer): TCSSElement;
    function CheckList(aList: TCSSListElement; aIndex: Integer; const aName: String): TCSSElement;
    function CheckLiteral(Msg: String; aEl: TCSSelement; aValue: String) : TCSSStringElement; overload;
    function CheckLiteral(Msg: String; aEl: TCSSelement; aValue: Integer) : TCSSIntegerElement;  overload;
    function CheckLiteral(Msg: String; aEl: TCSSelement; aValue: Integer; AUnits : TCSSUnit) : TCSSIntegerElement;  overload;
    Function GetCalArg(aCall : TCSSCallElement; aIndex : Integer) : TCSSElement;
    function GetSecondRule: TCSSRuleElement;
  Public
    Property ParseResult : TCSSElement read FParseResult;
    Property FirstRule : TCSSRuleElement Read GetFirstRule;
    Property FirstInlineDeclaration : TCSSDeclarationElement Read GetFirstInlineDeclaration;
    Property ToFree : TCSSElement Read FToFree Write FToFree;
    Property SkipInvalid: boolean read FSkipInvalid write FSkipInvalid;
  end;

  { TTestCSSParser }

  TTestCSSParser = class(TTestBaseCSSParser)
  private
  Published
    Procedure TestEmpty;
    Procedure TestEmptyRule;
    Procedure TestPrefixedEmptyRule;
    Procedure TestClassPrefixedEmptyRule;
    Procedure TestHashPrefixedEmptyRule;
    procedure TestDescendantPrefixedEmptyRule;
    procedure TestDescendantMixedPrefixedEmptyRule;
    procedure TestAttributePrefixedEmptyRule;
    procedure TestAttributeSquaredEqualRule;
    procedure TestAttributePipeEqualRule;
    procedure TestAttributeStarEqualRule;
    procedure TestAttributeDollarEqualRule;
    procedure TestAttributeTildeEqualRule;
    procedure TestPseudoPrefixedEmptyRule;
    procedure TestPseudoFunctionEmptyRule;
    procedure TestFuncPrefixedEmptyRule;
    procedure TestQueryPrefixedEmptyRule;
    Procedure TestCommaPrefixedEmptyRule;
    Procedure TestOneDeclarationIDValue;
    Procedure TestOneDeclarationIDValueAndEmpty;
    Procedure TestOneDeclarationIntValue;
    Procedure TestOneDeclarationStringValue;
    Procedure TestOneDeclarationHashValue;
    Procedure TestOneDeclarationURLValue;
    Procedure TestOneDeclarationFloatValue;
    Procedure TestOneDeclarationMultiValue;
    Procedure TestOneDeclarationMultiListValue;
    Procedure TestOneDeclarationExprValue;
    Procedure TestOneDeclarationUnicodeRangeValue;
    Procedure TestOneDeclarationNoColon;
    Procedure TestTwoDeclarationNoColon;
    Procedure TestOneEmptyDeclaration;
    Procedure TestImportAtKeyWord;
    Procedure TestMediaBoolean;
    Procedure TestMediaNotBoolean;
    Procedure TestMediaCommaBoolean;
    Procedure TestMediaCommaNotBoolean;
    Procedure TestMediaPlain;
    Procedure TestMediaPlainNoSpace;
    Procedure TestMediaNotPlain;
    Procedure TestMediaNotIdentifier;
    Procedure TestMediaOnlyIdentifier;
    Procedure TestMediaRangeNameValue;
    Procedure TestMediaRangeValueName;
    Procedure TestMediaRangeValueLtNameLtValue;
    Procedure TestMediaRangeValueGtNameGtValue;
    Procedure TestMediaPlainAndPlain;
    Procedure TestMediaPlainAndPlainBrackets;
    Procedure TestMediaPlainOrPlain;
    Procedure TestMediaPlainOrPlainBrackets;
    Procedure TestMediaPlainCommaPlain;
    Procedure TestMediaRatio;
    Procedure TestMediaNestedBracket;
    Procedure TestMediaSkipDeclaration;
    Procedure TestMediaInRule;
    Procedure TestSupportsFunction;
    Procedure TestSupportsInRule;
    Procedure TestSupportsSkipDeclaration;
    Procedure TestUnknownAtRuleSkipDeclaration;
    Procedure TestStartingStyleAtKeyWord;
    Procedure TestStartingStyleInRule;
    Procedure TestRuleInStartingStyle;
    Procedure TestStartingStyleSkipDeclaration;
    Procedure TestStartingStyleInMediaSkipDeclaration;
    Procedure TestKeyframesEmpty;
    Procedure TestKeyframesFromTo;
    Procedure TestKeyframesPercentage;
    Procedure TestKeyframesPercentageList;
    Procedure TestKeyframesFloatPercentage;
    Procedure TestKeyframesMultipleDeclarations;
    Procedure TestKeyframesVendorPrefixed;
    Procedure TestKeyframesNameString;
    Procedure TestKeyframesInMedia;
    Procedure TestKeyframesAsString;
    Procedure TestSkipUnknownFunction;
    Procedure TestNestedRule;
    Procedure TestNestedAndSpaceRule;
    Procedure TestNestedAndNoSpaceRule;
    Procedure TestNestedPlusRule;
    Procedure TestNestedAndPlusRule;
    Procedure TestNestedRule_AppendedAndOperator;
    Procedure TestNestedRule_NestedDeclarations;
    Procedure TestNestedTypeRule;
    Procedure TestNestedTypeSpaceTypeRule;
    Procedure TestNestedTypeMultiLineRule;
    Procedure TestNestedTypeCommaTypeRule;
    Procedure TestNestedTypeAttributeRule;
    Procedure TestNestedTypeStringRule;
    Procedure TestNestedTypePseudoRule;
    Procedure TestNestedTypePseudoElementRule;
    Procedure TestNestedStarRule;
    Procedure TestPseudoElement_TrailingSelectorDropsRule;
    Procedure TestPseudoElement_TrailingSelectorInSelectorList;
    Procedure TestPseudoElement_TrailingSelectorInNestedRule;
    Procedure TestPseudoElement_TrailingSelectorInIs;
    Procedure TestPseudoElement_TrailingSelectorInNot;
    Procedure TestPseudoElement_DescendantIsValid;
    Procedure TestPseudoElement_PseudoClassAfter;
    Procedure TestPseudoElement_PseudoClassAfterUnary;
    Procedure TestNestedRule_DeclarationNoSpace;
    Procedure TestNestedRule_CustomProperty;
    Procedure TestDeclarationSourcePosition;
    Procedure TestDeclarationValueSourcePosition;
    Procedure TestDeclarationValueSourceStreamPos;
    Procedure TestDeclarationValueClassSourcePosition;
    Procedure TestDeclarationValueStartLocation;
    Procedure TestDeclarationValueEndLocation;
    Procedure TestDeclarationValueEndLocationExact;
    Procedure TestDeclarationParenthesisValue;
  end;

  { TTestCSSFilesParser }

  TTestCSSFilesParser = class(TTestBaseCSSParser)
  private
    FTestDir: String;
    procedure SetTestDir(AValue: String);
  Public
    Procedure SetUp;override;
    Procedure RunFileTest(aFile : String='');
    Property TestDir : String Read FTestDir Write SetTestDir;
  Published
    // lowercase name must match 'test'+filename
    Procedure Testabsolute;
    Procedure Testanimation;
    Procedure Testanon;
    Procedure Testbigbig;
    Procedure Testclass;
    Procedure Testcolor;
    Procedure Testfont_face;
    Procedure Testfont_face2;
    Procedure Testfont;
    Procedure Testhello;
    Procedure Testid;
    Procedure Testinput_type;
    Procedure Testmargin;
    Procedure Testmedia_query;
    Procedure Testmystyle;
    Procedure Testnews;
    Procedure Testpadding;
    Procedure Teststyle;
    Procedure Teststyle2;
    Procedure Teststyle_big;
    Procedure TesTwildcard;
  end;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.IniFiles, System.TypInfo;
{$ELSE FPC_DOTTEDUNITS}
uses inifiles, typinfo;
{$ENDIF FPC_DOTTEDUNITS}

{ TTestCSSFilesParser }

procedure TTestCSSFilesParser.SetTestDir(AValue: String);
begin
  if FTestDir=AValue then Exit;
  FTestDir:=AValue;
end;

procedure TTestCSSFilesParser.SetUp;
begin
  inherited SetUp;
  With TMemIniFile.Create(ChangeFileExt(Paramstr(0),TCSSString('.ini'))) do
    try
      TestDir:=ReadString('CSS','SourceDir','css');
    finally
      Free
    end;
end;

procedure TTestCSSFilesParser.RunFileTest(aFile: String);

var
  fn : string;
  OK : Boolean;

begin
  if Afile='' then
    begin
    aFile:=LowerCase(TestName);
    if Copy(aFile,1,4)='test' then
      Delete(aFile,1,4);
    end;
  OK:=False;
  With TStringList.Create do
    try
      fn:=IncludeTrailingPathDelimiter(TestDir)+aFile+'.css';
      fn:=ExpandFileName(FN);
      // Writeln('Analysing file ',FN);
      LoadFromFile(fn);
      Parse(Text);
      OK:=True;
    finally
      if not OK then
        begin
        Writeln('Source generating error: ',FN);
        Writeln(Text);
        end;
      Free;
    end;
end;

procedure TTestCSSFilesParser.Testabsolute;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testanimation;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testanon;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testbigbig;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testclass;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testcolor;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testfont_face;
begin
  RunFileTest('font-face');
end;

procedure TTestCSSFilesParser.Testfont_face2;
begin
  RunFileTest('font-face2');
end;

procedure TTestCSSFilesParser.Testfont;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testhello;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testid;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testinput_type;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testmargin;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testmedia_query;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testmystyle;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testnews;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Testpadding;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Teststyle;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Teststyle2;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.Teststyle_big;
begin
  RunFileTest;
end;

procedure TTestCSSFilesParser.TesTwildcard;
begin
  RunFileTest;
end;

{ TTestCSSParser }

procedure TTestCSSParser.TestEmpty;
var
  L : TCSSCompoundElement;
begin
  Parse('');
  L:=TCSSCompoundElement(CheckClass('list',TCSSCompoundElement,ParseResult));
  AssertEquals('No children',0,L.ChildCount);
end;

procedure TTestCSSParser.TestEmptyRule;

var
  R : TCSSRuleElement;
begin
  R:=ParseRule('{}');
  AssertEquals('No rule children',0,R.ChildCount);
end;

procedure TTestCSSParser.TestPrefixedEmptyRule;

var
  R : TCSSRuleElement;
  sel: TCSSIdentifierElement;

begin
  ParseRule('a { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSIdentifierElement(CheckClass('Selector', TCSSIdentifierElement,R.Selectors[0]));
  AssertEquals('Sel name','a',Sel.Value);
end;

procedure TTestCSSParser.TestClassPrefixedEmptyRule;

var
  R : TCSSRuleElement;
  sel: TCSSClassNameElement;

begin
  ParseRule('.a { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSClassNameElement(CheckClass('Selector', TCSSClassNameElement,R.Selectors[0]));
  AssertEquals('Sel name','a',Sel.Value);
end;

procedure TTestCSSParser.TestHashPrefixedEmptyRule;
var
  R : TCSSRuleElement;
  sel: TCSSHashIdentifierElement;

begin
  ParseRule('#a { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSHashIdentifierElement(CheckClass('Selector', TCSSHashIdentifierElement,R.Selectors[0]));
  AssertEquals('Sel name','a',Sel.Value);
end;

procedure TTestCSSParser.TestDescendantPrefixedEmptyRule;

var
  R : TCSSRuleElement;
  sel: TCSSIdentifierElement;
  Bin: TCSSBinaryElement;

begin
  ParseRule('a b { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  Bin:=TCSSBinaryElement(CheckClass('Selector', TCSSBinaryElement,R.Selectors[0]));
  sel:=TCSSIdentifierElement(CheckClass('Selector', TCSSIdentifierElement,Bin.Left));
  AssertEquals('Sel 1 name','a',Sel.Value);
  sel:=TCSSIdentifierElement(CheckClass('Selector', TCSSIdentifierElement,Bin.Right));
  AssertEquals('Sel 2 name','b',Sel.Value);
end;

procedure TTestCSSParser.TestDescendantMixedPrefixedEmptyRule;

var
  R : TCSSRuleElement;
  sel: TCSSIdentifierElement;
  Bin: TCSSBinaryElement;

begin
  ParseRule('a .b { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  Bin:=TCSSBinaryElement(CheckClass('Selector', TCSSBinaryElement,R.Selectors[0]));
  sel:=TCSSIdentifierElement(CheckClass('Selector', TCSSIdentifierElement,Bin.Left));
  AssertEquals('Sel 1 name','a',Sel.Value);
  sel:=TCSSClassNameElement(CheckClass('Selector', TCSSClassNameElement,Bin.Right));
  AssertEquals('Sel 2 name','b',Sel.Value);
end;

procedure TTestCSSParser.TestAttributePrefixedEmptyRule;
var
  R : TCSSRuleElement;
  sel: TCSSArrayElement;
  id : TCSSIdentifierElement;
  bin : TCSSBinaryElement;
  List: TCSSListElement;

begin
  ParseRule('a[b="c"] { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  List:=TCSSListElement(CheckClass('Selector', TCSSListElement,R.Selectors[0]));
  AssertEquals('list selector count',2,List.ChildCount);
  Id:=TCSSIdentifierElement(CheckClass('prefix',TCSSIdentifierElement,List[0]));
  sel:=TCSSArrayElement(CheckClass('Attribute Selector', TCSSArrayElement,List[1]));
  AssertEquals('Prefix name','a',Id.Value);
  AssertEquals('Array count',1,Sel.ChildCount);
  Bin:=TCSSBinaryElement(CheckClass('Bin',TCSSBinaryElement,sel.children[0]));
  AssertEquals('Binary op',boEquals,Bin.Operation);
end;

procedure TTestCSSParser.TestAttributeSquaredEqualRule;
var
  R : TCSSRuleElement;
  sel: TCSSArrayElement;
  bin : TCSSBinaryElement;
  Left: TCSSIdentifierElement;

begin
  ParseRule('[b^="c"] { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSArrayElement(CheckClass('Selector', TCSSArrayElement,R.Selectors[0]));
  if Sel.Prefix<>nil then
    Fail('no prefix');
  AssertEquals('Array count',1,Sel.ChildCount);
  Bin:=TCSSBinaryElement(CheckClass('Bin',TCSSBinaryElement,sel.children[0]));
  AssertEquals('Binary op',boSquaredEqual,Bin.Operation);
  Left:=TCSSIdentifierElement(CheckClass('Bin.Left',TCSSIdentifierElement,Bin.Left));
  AssertEquals('left=b','b',Left.Value);
  CheckClass('Bin.Right',TCSSStringElement,Bin.Right);
end;

procedure TTestCSSParser.TestAttributePipeEqualRule;
var
  R : TCSSRuleElement;
  sel: TCSSArrayElement;
  bin : TCSSBinaryElement;
  Left: TCSSIdentifierElement;

begin
  ParseRule('[b|="c"] { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSArrayElement(CheckClass('Selector', TCSSArrayElement,R.Selectors[0]));
  if Sel.Prefix<>nil then
    Fail('no prefix');
  AssertEquals('Array count',1,Sel.ChildCount);
  Bin:=TCSSBinaryElement(CheckClass('Bin',TCSSBinaryElement,sel.children[0]));
  AssertEquals('Binary op',boPipeEqual,Bin.Operation);
  Left:=TCSSIdentifierElement(CheckClass('Bin.Left',TCSSIdentifierElement,Bin.Left));
  AssertEquals('left=b','b',Left.Value);
  CheckClass('Bin.Right',TCSSStringElement,Bin.Right);
end;

procedure TTestCSSParser.TestAttributeStarEqualRule;
var
  R : TCSSRuleElement;
  sel: TCSSArrayElement;
  bin : TCSSBinaryElement;
  Left: TCSSIdentifierElement;

begin
  ParseRule('[b*="c"] { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSArrayElement(CheckClass('Selector', TCSSArrayElement,R.Selectors[0]));
  if Sel.Prefix<>nil then
    Fail('no prefix');
  AssertEquals('Array count',1,Sel.ChildCount);
  Bin:=TCSSBinaryElement(CheckClass('Bin',TCSSBinaryElement,sel.children[0]));
  AssertEquals('Binary op',boStarEqual,Bin.Operation);
  Left:=TCSSIdentifierElement(CheckClass('Bin.Left',TCSSIdentifierElement,Bin.Left));
  AssertEquals('left=b','b',Left.Value);
  CheckClass('Bin.Right',TCSSStringElement,Bin.Right);
end;

procedure TTestCSSParser.TestAttributeDollarEqualRule;
var
  R : TCSSRuleElement;
  sel: TCSSArrayElement;
  bin : TCSSBinaryElement;
  Left: TCSSIdentifierElement;

begin
  ParseRule('[b$="c"] { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSArrayElement(CheckClass('Selector', TCSSArrayElement,R.Selectors[0]));
  if Sel.Prefix<>nil then
    Fail('no prefix');
  AssertEquals('Array count',1,Sel.ChildCount);
  Bin:=TCSSBinaryElement(CheckClass('Bin',TCSSBinaryElement,sel.children[0]));
  AssertEquals('Binary op',boDollarEqual,Bin.Operation);
  Left:=TCSSIdentifierElement(CheckClass('Bin.Left',TCSSIdentifierElement,Bin.Left));
  AssertEquals('left=b','b',Left.Value);
  CheckClass('Bin.Right',TCSSStringElement,Bin.Right);
end;

procedure TTestCSSParser.TestAttributeTildeEqualRule;
var
  R : TCSSRuleElement;
  sel: TCSSArrayElement;
  bin : TCSSBinaryElement;
  Left: TCSSIdentifierElement;

begin
  ParseRule('[b~="c"] { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSArrayElement(CheckClass('Selector', TCSSArrayElement,R.Selectors[0]));
  if Sel.Prefix<>nil then
    Fail('no prefix');
  AssertEquals('Array count',1,Sel.ChildCount);
  Bin:=TCSSBinaryElement(CheckClass('Bin',TCSSBinaryElement,sel.children[0]));
  AssertEquals('Binary op',boTildeEqual,Bin.Operation);
  Left:=TCSSIdentifierElement(CheckClass('Bin.Left',TCSSIdentifierElement,Bin.Left));
  AssertEquals('left=b','b',Left.Value);
  CheckClass('Bin.Right',TCSSStringElement,Bin.Right);
end;

procedure TTestCSSParser.TestPseudoPrefixedEmptyRule;
var
  R : TCSSRuleElement;
  Sel : TCSSPseudoClassElement;

begin
  ParseRule(':a { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSPseudoClassElement(CheckClass('Selector', TCSSPseudoClassElement,R.Selectors[0]));
  AssertEquals('Pseudo name',':a',sel.Value);
end;

procedure TTestCSSParser.TestPseudoFunctionEmptyRule;
var
  R : TCSSRuleElement;
  Sel : TCSSCallElement;
  Id : TCSSIdentifierElement;

begin
  ParseRule(':a(b) { }');
  R:=TCSSRuleElement(CheckClass('Rule',TCSSRuleElement,FirstRule));
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  sel:=TCSSCallElement(CheckClass('Selector', TCSSCallElement,R.Selectors[0]));
  AssertEquals('Pseudo name',':a',sel.Name);
  AssertEquals('argument count',1,Sel.ChildCount);
  Id:=TCSSIdentifierElement(CheckClass('Argument 1',TCSSIdentifierElement,Sel[0]));
  AssertEquals('Argument name','b',id.Name);
end;

procedure TTestCSSParser.TestFuncPrefixedEmptyRule;

var
  R : TCSSRuleElement;
  List : TCSSListElement;

begin
  R:=ParseRule('input:enabled:read-write:-webkit-any(:focus,:hover) {  }');
  AssertEquals('No rule children',0,R.ChildCount);
  AssertEquals('selector count',1,R.SelectorCount);
  List:=TCSSListElement(CheckClass('List',TCSSListElement,R.Selectors[0]));
  CheckList(List,0,'input');
  CheckList(List,1,':enabled');
  CheckList(List,2,':read-write');
end;

procedure TTestCSSParser.TestQueryPrefixedEmptyRule;
begin
  ParseRule('@media only screen and (-webkit-min-device-pixel-ratio: 2), only screen and (min-device-pixel-ratio: 3) { }');
end;

procedure TTestCSSParser.TestCommaPrefixedEmptyRule;
begin
  ParseRule('#facebox .tl,#facebox .tl { }');
end;

procedure TTestCSSParser.TestOneDeclarationIDValue;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  Id : TCSSIdentifierElement;

begin
  R:=ParseRule('{ a : b; }');
  AssertEquals('selector count',0,R.SelectorCount);
  D:=CheckDeclaration(R,0,'a');
  AssertEquals('Value count', 1, D.ChildCount);
  ID:=TCSSIdentifierElement(CheckClass('Value', TCSSIdentifierElement,D.Children[0]));
  AssertEquals('Value','b',id.Value);
end;

procedure TTestCSSParser.TestOneDeclarationIDValueAndEmpty;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  Id : TCSSIdentifierElement;

begin
  R:=ParseRule('{ a : b;; }');
  AssertEquals('selector count',0,R.SelectorCount);
  D:=CheckDeclaration(R,0,'a');
  AssertEquals('Value count', 1, D.ChildCount);
  ID:=TCSSIdentifierElement(CheckClass('Value', TCSSIdentifierElement,D.Children[0]));
  AssertEquals('Value','b',id.Value);
end;

procedure TTestCSSParser.TestOneDeclarationIntValue;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  U : TCSSUnit;

begin
  For U in TCSSUnit do
    begin
    R:=ParseRule('{ a : 1'+CSSUnitNames[U]+'; }');
    AssertEquals('selector count',0,R.SelectorCount);
    D:=CheckDeclaration(R,0,'a');
    AssertEquals('Value count', 1, D.ChildCount);
    CheckLiteral('Value for '+CSSUnitNames[U],D.Children[0],1,U);
    end;
end;

procedure TTestCSSParser.TestOneDeclarationStringValue;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;

begin
  R:=ParseRule('{ a : "b"; }');
  AssertEquals('selector count',0,R.SelectorCount);
  D:=CheckDeclaration(R,0,'a');
  AssertEquals('Value count', 1, D.ChildCount);
  CheckLiteral('Value',D.Children[0],'b');
end;

procedure TTestCSSParser.TestOneDeclarationHashValue;

var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  S : TCSSStringElement;

begin
  R:=ParseRule('{ a : #ABABAB; }');
  AssertEquals('selector count',0,R.SelectorCount);
  D:=CheckDeclaration(R,0,'a');
  AssertEquals('Value count', 1, D.ChildCount);
  S:=TCSSStringElement(CheckClass('Value', TCSSHashValueElement,D.Children[0]));
  AssertEquals('Value ','ABABAB',S.Value);
end;

procedure TTestCSSParser.TestOneDeclarationURLValue;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  U : TCSSURLElement;

begin
  R:=ParseRule('{ a : url("b.c"); }');
  AssertEquals('selector count',0,R.SelectorCount);
  D:=CheckDeclaration(R,0,'a');
  AssertEquals('Value count', 1, D.ChildCount);
  U:=TCSSURLElement(CheckClass('Value', TCSSURLElement,D.Children[0]));
  AssertEquals('Value ','b.c',U.Value);
end;

procedure TTestCSSParser.TestOneDeclarationFloatValue;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  F : TCSSFloatElement;

begin
  R:=ParseRule('{ a : -.5em; }');
  AssertEquals('selector count',0,R.SelectorCount);
  D:=CheckDeclaration(R,0,'a');
  AssertEquals('Value count', 1, D.ChildCount);
  F:=TCSSFloatElement(CheckClass('Value', TCSSFloatElement,D.Children[0]));
  AssertEquals('Value ',-0.5,F.Value);
  if F.Units<>cu_em then
    Fail('Units expected unit em, but found '+IntToStr(ord(F.Units)));
end;

procedure TTestCSSParser.TestOneDeclarationMultiValue;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  L : TCSSListElement;

begin
  R:=ParseRule('{ a : 1px 2px 3px 4px; }');
  AssertEquals('selector count',0,R.SelectorCount);
  D:=CheckDeclaration(R,0,'a');
  AssertEquals('Value count', 1, D.ChildCount);
  L:=TCSSListElement(CheckClass('List',TCSSListElement,D.Children[0]));
  AssertEquals('List element count', 4, L.ChildCount);
  CheckLiteral('Value 1 ',L.Children[0],1,cu_px);
  CheckLiteral('Value 2 ',L.Children[1],2,cu_px);
  CheckLiteral('Value 3 ',L.Children[2],3,cu_px);
  CheckLiteral('Value 4 ',L.Children[3],4,cu_px);
end;

procedure TTestCSSParser.TestOneDeclarationMultiListValue;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  L : TCSSListElement;

begin
  R:=ParseRule('{ a : 1px 2px, 3px 4px; }');
  AssertEquals('selector count',0,R.SelectorCount);
  D:=CheckDeclaration(R,0,'a');
  AssertEquals('Value count', 2, D.ChildCount);
  L:=TCSSListElement(CheckClass('List',TCSSListElement,D.Children[0]));
  AssertEquals('List element count', 2, L.ChildCount);
  CheckLiteral('Value 1 ',L.Children[0],1,cu_px);
  CheckLiteral('Value 2 ',L.Children[1],2,cu_px);
  L:=TCSSListElement(CheckClass('List',TCSSListElement,D.Children[1]));
  AssertEquals('List element count', 2, L.ChildCount);
  CheckLiteral('Value 3 ',L.Children[0],3,cu_px);
  CheckLiteral('Value 4 ',L.Children[1],4,cu_px);
end;

procedure TTestCSSParser.TestOneDeclarationExprValue;
begin
  // Todo
end;

procedure TTestCSSParser.TestOneDeclarationUnicodeRangeValue;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
begin
  R:=ParseRule('{ unicode-range: U+0400-045F, U+0490-0491, U+04B0-04B1, U+2116; }');
  D:=CheckDeclaration(R,0);
  AssertEquals('Count values', 4, D.ChildCount);
  CheckClass('Value 0',TCSSUnicodeRangeElement,D.Children[0]);
  CheckClass('Value 1',TCSSUnicodeRangeElement,D.Children[1]);
  CheckClass('Value 2',TCSSUnicodeRangeElement,D.Children[2]);
  CheckClass('Value 3',TCSSUnicodeRangeElement,D.Children[3]);
end;

procedure TTestCSSParser.TestOneDeclarationNoColon;
begin
  SkipInvalid:=true;
  ParseRule('@a b { 0% { d: e; } }');
end;

procedure TTestCSSParser.TestTwoDeclarationNoColon;
begin
  SkipInvalid:=true;
  ParseRule('@a b { 0% { d: e; } 100% { f : g; }  }');
end;

procedure TTestCSSParser.TestOneEmptyDeclaration;
var
  R : TCSSRuleElement;
begin
  R:=ParseRule('{ ; }');
  AssertEquals('selector count',0,R.SelectorCount);
  AssertEquals('declaration count',0,R.ChildCount);
end;

procedure TTestCSSParser.TestImportAtKeyWord;
var
  Rule: TCSSRuleElement;
  R : TCSSAtRuleElement;
begin
  Rule:=ParseRule('@import url("abc.css");');
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,Rule));
  AssertEquals('selector count',1,R.SelectorCount);
  AssertEquals('declaration count',0,R.ChildCount);
end;

procedure TTestCSSParser.TestMediaBoolean;
var
  R: TCSSAtRuleElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media print { *, *:before {} }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aSel:=TCSSIdentifierElement(CheckClass('media selector',TCSSIdentifierElement,R.Selectors[0]));
  AssertEquals('media selector name','print',aSel.Value);
end;

procedure TTestCSSParser.TestMediaNotBoolean;
var
  R: TCSSAtRuleElement;
  aList: TCSSListElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media not (print) { }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aList:=TCSSListElement(CheckClass('media selector',TCSSListElement,R.Selectors[0]));
  AssertEquals('selector list count',2,aList.ChildCount);
  aSel:=TCSSIdentifierElement(CheckClass('selector list[0]',TCSSIdentifierElement,aList[0]));
  AssertEquals('selector list[0] value','not',aSel.Value);
  aSel:=TCSSIdentifierElement(CheckClass('selector list[1]',TCSSIdentifierElement,aList[1]));
  AssertEquals('selector list[1] value','print',aSel.Value);
  AssertEquals('declaration count',0,R.ChildCount);
  AssertEquals('nested rule count',0,R.NestedRuleCount);
end;

procedure TTestCSSParser.TestMediaCommaBoolean;
var
  R: TCSSAtRuleElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media print, screen { }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',2,R.SelectorCount);
  aSel:=TCSSIdentifierElement(CheckClass('selector 0',TCSSIdentifierElement,R.Selectors[0]));
  AssertEquals('selector 0 value','print',aSel.Value);
  aSel:=TCSSIdentifierElement(CheckClass('selector 1',TCSSIdentifierElement,R.Selectors[1]));
  AssertEquals('selector 1 value','screen',aSel.Value);
end;

procedure TTestCSSParser.TestMediaCommaNotBoolean;
begin
  ParseRule('@media not print, not screen { }');
end;

procedure TTestCSSParser.TestMediaPlain;
var
  R: TCSSAtRuleElement;
  aBin: TCSSBinaryElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media (any-hover: hover) {  }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('selector 0',TCSSBinaryElement,R.Selectors[0]));
  AssertEquals('selector operation',boColon,aBin.Operation);
  aSel:=TCSSIdentifierElement(CheckClass('selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('selector left value','any-hover',aSel.Value);
  aSel:=TCSSIdentifierElement(CheckClass('selector right',TCSSIdentifierElement,aBin.Right));
  AssertEquals('selector right value','hover',aSel.Value);
end;

procedure TTestCSSParser.TestMediaPlainNoSpace;
// the whitespace around the ':' of a media feature is optional
var
  R: TCSSAtRuleElement;
  aBin: TCSSBinaryElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media (max-width:100px) {  }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('selector 0',TCSSBinaryElement,R.Selectors[0]));
  AssertEquals('selector operation',boColon,aBin.Operation);
  aSel:=TCSSIdentifierElement(CheckClass('selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('selector left value','max-width',aSel.Value);
  CheckLiteral('selector right',aBin.Right,100,cu_px);
end;

procedure TTestCSSParser.TestMediaNotPlain;
begin
  ParseRule('@media not (any-hover: hover) {  }');
end;

procedure TTestCSSParser.TestMediaNotIdentifier;
begin
  ParseRule('@media not screen {  }');
end;

procedure TTestCSSParser.TestMediaOnlyIdentifier;
begin
  ParseRule('@media only print {  }');
end;

procedure TTestCSSParser.TestMediaRangeNameValue;
var
  R: TCSSAtRuleElement;
  aBin: TCSSBinaryElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media (width > 100px) {  }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('selector 0',TCSSBinaryElement,R.Selectors[0]));
  AssertEquals('selector operation',boGT,aBin.Operation);
  aSel:=TCSSIdentifierElement(CheckClass('selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('selector left value','width',aSel.Value);
  CheckLiteral('selector right',aBin.Right,100,cu_px);
end;

procedure TTestCSSParser.TestMediaRangeValueName;
var
  R: TCSSAtRuleElement;
  aBin: TCSSBinaryElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media (100px <= width) {  }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('selector 0',TCSSBinaryElement,R.Selectors[0]));
  AssertEquals('selector operation',boLE,aBin.Operation);
  CheckLiteral('selector left',aBin.Left,100,cu_px);
  aSel:=TCSSIdentifierElement(CheckClass('selector right',TCSSIdentifierElement,aBin.Right));
  AssertEquals('selector right value','width',aSel.Value);
end;

procedure TTestCSSParser.TestMediaRangeValueLtNameLtValue;
begin
  ParseRule('@media (100px <= width < 200px) {  }');
end;

procedure TTestCSSParser.TestMediaRangeValueGtNameGtValue;
var
  R: TCSSAtRuleElement;
  aBinOuter, aBinInner: TCSSBinaryElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media (1000px > height >= 200px) {  }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aBinOuter:=TCSSBinaryElement(CheckClass('selector 0',TCSSBinaryElement,R.Selectors[0]));
  AssertEquals('selector outer operation',boGE,aBinOuter.Operation);
  aBinInner:=TCSSBinaryElement(CheckClass('selector outer left',TCSSBinaryElement,aBinOuter.Left));
  AssertEquals('selector inner operation',boGT,aBinInner.Operation);
  CheckLiteral('selector inner left',aBinInner.Left,1000,cu_px);
  aSel:=TCSSIdentifierElement(CheckClass('selector inner right',TCSSIdentifierElement,aBinInner.Right));
  AssertEquals('selector inner right value','height',aSel.Value);
  CheckLiteral('selector outer right',aBinOuter.Right,200,cu_px);
end;

procedure TTestCSSParser.TestMediaPlainAndPlain;
var
  R: TCSSAtRuleElement;
  aList: TCSSListElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media print and screen {  }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aList:=TCSSListElement(CheckClass('media selector',TCSSListElement,R.Selectors[0]));
  AssertEquals('selector list count',3,aList.ChildCount);
  aSel:=TCSSIdentifierElement(CheckClass('selector list[0]',TCSSIdentifierElement,aList[0]));
  AssertEquals('selector list[0] value','print',aSel.Value);
  aSel:=TCSSIdentifierElement(CheckClass('selector list[1]',TCSSIdentifierElement,aList[1]));
  AssertEquals('selector list[1] value','and',aSel.Value);
  aSel:=TCSSIdentifierElement(CheckClass('selector list[2]',TCSSIdentifierElement,aList[2]));
  AssertEquals('selector list[2] value','screen',aSel.Value);
end;

procedure TTestCSSParser.TestMediaPlainAndPlainBrackets;
var
  R: TCSSAtRuleElement;
  aList: TCSSListElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media (print and screen) {  }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aList:=TCSSListElement(CheckClass('media selector',TCSSListElement,R.Selectors[0]));
  AssertEquals('selector list count',3,aList.ChildCount);
  aSel:=TCSSIdentifierElement(CheckClass('selector list[0]',TCSSIdentifierElement,aList[0]));
  AssertEquals('selector list[0] value','print',aSel.Value);
  aSel:=TCSSIdentifierElement(CheckClass('selector list[1]',TCSSIdentifierElement,aList[1]));
  AssertEquals('selector list[1] value','and',aSel.Value);
  aSel:=TCSSIdentifierElement(CheckClass('selector list[2]',TCSSIdentifierElement,aList[2]));
  AssertEquals('selector list[2] value','screen',aSel.Value);
end;

procedure TTestCSSParser.TestMediaPlainOrPlain;
begin
  ParseRule('@media print or screen {  }');
end;

procedure TTestCSSParser.TestMediaPlainOrPlainBrackets;
begin
  ParseRule('@media (print or screen) {  }');
end;

procedure TTestCSSParser.TestMediaPlainCommaPlain;
begin
  ParseRule('@media print, screen {  }');
end;

procedure TTestCSSParser.TestMediaRatio;
var
  R: TCSSAtRuleElement;
  aBin, aRatio: TCSSBinaryElement;
  aSel: TCSSIdentifierElement;
begin
  R:=TCSSAtRuleElement(ParseRule('@media (aspect-ratio > 3/2) {  }'));
  AssertEquals('at keyword','@media',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('selector 0',TCSSBinaryElement,R.Selectors[0]));
  AssertEquals('selector operation',boGT,aBin.Operation);
  aSel:=TCSSIdentifierElement(CheckClass('selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('selector left value','aspect-ratio',aSel.Value);
  aRatio:=TCSSBinaryElement(CheckClass('selector right',TCSSBinaryElement,aBin.Right));
  AssertEquals('selector right operation',boDIV,aRatio.Operation);
  CheckLiteral('selector right left',aRatio.Left,3);
  CheckLiteral('selector right right',aRatio.Right,2);
end;

procedure TTestCSSParser.TestMediaNestedBracket;
begin
  ParseRule('@media ((print)) {  }');
end;

procedure TTestCSSParser.TestMediaSkipDeclaration;
// a @media contains only rules, the color:red is skipped
var
  M: TCSSAtRuleElement;
  aMediaSel: TCSSIdentifierElement;
  aNestedRule: TCSSRuleElement;
  aSel: TCSSClassNameElement;
  D: TCSSDeclarationElement;
begin
  SkipInvalid:=true;
  M:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@media print { color:red; .foo { width:1px; } }')));
  AssertEquals('at keyword','@media',M.AtKeyWord);
  AssertEquals('selector count',1,M.SelectorCount);
  aMediaSel:=TCSSIdentifierElement(CheckClass('media selector',TCSSIdentifierElement,M.Selectors[0]));
  AssertEquals('media selector name','print',aMediaSel.Value);
  AssertEquals('declaration count',0,M.ChildCount);
  AssertEquals('nested rule count',1,M.NestedRuleCount);

  aNestedRule:=M.NestedRules[0];
  AssertEquals('nested selector count',1,aNestedRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('nested selector',TCSSClassNameElement,aNestedRule.Selectors[0]));
  AssertEquals('nested sel name','foo',aSel.Value);
  AssertEquals('nested nested rule count',0,aNestedRule.NestedRuleCount);
  AssertEquals('nested declaration count',1,aNestedRule.ChildCount);
  D:=CheckDeclaration(aNestedRule,0,'width');
  AssertEquals('nested value count',1,D.ChildCount);
  CheckLiteral('nested value',D.Children[0],1,cu_px);
end;

procedure TTestCSSParser.TestMediaInRule;
// a @media nested in a style rule has the same conditions as a top level @media
// and its block can contain declarations and nested rules
var
  aRule, aNestedRule: TCSSRuleElement;
  M: TCSSAtRuleElement;
  aSel: TCSSClassNameElement;
  aBin: TCSSBinaryElement;
  aCond: TCSSIdentifierElement;
  D: TCSSDeclarationElement;
  Id: TCSSIdentifierElement;
begin
  aRule:=ParseRule('.bar { color:blue; @media (width > 100px) { color:red; .foo { top:1px; } } }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('Selector',TCSSClassNameElement,aRule.Selectors[0]));
  AssertEquals('Sel name','bar',aSel.Value);
  AssertEquals('declaration count',1,aRule.ChildCount);
  D:=CheckDeclaration(aRule,0,'color');
  Id:=TCSSIdentifierElement(CheckClass('Value',TCSSIdentifierElement,D.Children[0]));
  AssertEquals('Value','blue',Id.Value);
  AssertEquals('nested rule count',1,aRule.NestedRuleCount);

  M:=TCSSAtRuleElement(CheckClass('nested at',TCSSAtRuleElement,aRule.NestedRules[0]));
  AssertEquals('nested at keyword','@media',M.AtKeyWord);
  // same media condition tree as the top level @media, see TestMediaRangeNameValue
  AssertEquals('nested selector count',1,M.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('media selector',TCSSBinaryElement,M.Selectors[0]));
  AssertEquals('media selector operation',boGT,aBin.Operation);
  aCond:=TCSSIdentifierElement(CheckClass('media selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('media selector left value','width',aCond.Value);
  CheckLiteral('media selector right',aBin.Right,100,cu_px);

  AssertEquals('nested declaration count',1,M.ChildCount);
  D:=CheckDeclaration(M,0,'color');
  Id:=TCSSIdentifierElement(CheckClass('nested value',TCSSIdentifierElement,D.Children[0]));
  AssertEquals('nested value','red',Id.Value);
  AssertEquals('nested nested rule count',1,M.NestedRuleCount);

  aNestedRule:=M.NestedRules[0];
  aSel:=TCSSClassNameElement(CheckClass('nested nested selector',TCSSClassNameElement,aNestedRule.Selectors[0]));
  AssertEquals('nested nested sel name','foo',aSel.Value);
  D:=CheckDeclaration(aNestedRule,0,'top');
  CheckLiteral('nested nested value',D.Children[0],1,cu_px);
end;

procedure TTestCSSParser.TestSupportsFunction;
begin
  ParseRule('@supports ((position: -webkit-sticky) or (position: sticky)) {'+ sLineBreak+
  '  .sticky-top { '+ sLineBreak+
  '    position: -webkit-sticky; '+ sLineBreak+
  '    position: sticky; '+ sLineBreak+
  '    top: 0; '+ sLineBreak+
  '    z-index: 1020; '+ sLineBreak+
  '  } '+ sLineBreak+
  '} '
  );
end;

procedure TTestCSSParser.TestStartingStyleAtKeyWord;
var
  R: TCSSAtRuleElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,ParseRule('@starting-style { }')));
  AssertEquals('at keyword','@starting-style',R.AtKeyWord);
  AssertEquals('selector count',0,R.SelectorCount);
  AssertEquals('declaration count',0,R.ChildCount);
  AssertEquals('nested rule count',0,R.NestedRuleCount);
end;

procedure TTestCSSParser.TestStartingStyleInRule;
var
  aRule: TCSSRuleElement;
  R: TCSSAtRuleElement;
  aSel: TCSSClassNameElement;
  D: TCSSDeclarationElement;
  Id: TCSSIdentifierElement;
begin
  aRule:=ParseRule('.foo { background-color: green; @starting-style { background-color: transparent; } }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('Selector',TCSSClassNameElement,aRule.Selectors[0]));
  AssertEquals('Sel name','foo',aSel.Value);
  AssertEquals('declaration count',1,aRule.ChildCount);
  D:=CheckDeclaration(aRule,0,'background-color');
  AssertEquals('Value count',1,D.ChildCount);
  Id:=TCSSIdentifierElement(CheckClass('Value',TCSSIdentifierElement,D.Children[0]));
  AssertEquals('Value','green',Id.Value);

  AssertEquals('nested rule count',1,aRule.NestedRuleCount);
  R:=TCSSAtRuleElement(CheckClass('nested at',TCSSAtRuleElement,aRule.NestedRules[0]));
  AssertEquals('nested at keyword','@starting-style',R.AtKeyWord);
  AssertEquals('nested selector count',0,R.SelectorCount);
  AssertEquals('nested nested rule count',0,R.NestedRuleCount);
  AssertEquals('nested declaration count',1,R.ChildCount);
  D:=CheckDeclaration(R,0,'background-color');
  AssertEquals('nested value count',1,D.ChildCount);
  Id:=TCSSIdentifierElement(CheckClass('nested value',TCSSIdentifierElement,D.Children[0]));
  AssertEquals('nested value','transparent',Id.Value);
end;

procedure TTestCSSParser.TestRuleInStartingStyle;
var
  R: TCSSAtRuleElement;
  aNestedRule: TCSSRuleElement;
  aSel: TCSSClassNameElement;
  D: TCSSDeclarationElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,ParseRule('@starting-style { .foo { opacity: 0; } }')));
  AssertEquals('at keyword','@starting-style',R.AtKeyWord);
  AssertEquals('selector count',0,R.SelectorCount);
  AssertEquals('declaration count',0,R.ChildCount);
  AssertEquals('nested rule count',1,R.NestedRuleCount);

  aNestedRule:=R.NestedRules[0];
  AssertEquals('nested selector count',1,aNestedRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('nested selector',TCSSClassNameElement,aNestedRule.Selectors[0]));
  AssertEquals('nested sel name','foo',aSel.Value);
  AssertEquals('nested nested rule count',0,aNestedRule.NestedRuleCount);
  AssertEquals('nested declaration count',1,aNestedRule.ChildCount);
  D:=CheckDeclaration(aNestedRule,0,'opacity');
  AssertEquals('nested value count',1,D.ChildCount);
  CheckLiteral('nested value',D.Children[0],0);
end;

procedure TTestCSSParser.TestStartingStyleSkipDeclaration;
// a top level @starting-style contains only rules, the color:red is skipped
var
  R: TCSSAtRuleElement;
  aNestedRule: TCSSRuleElement;
  aSel: TCSSClassNameElement;
  D: TCSSDeclarationElement;
begin
  SkipInvalid:=true;
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@starting-style { color: red; .foo { width: 1px; } }')));
  AssertEquals('at keyword','@starting-style',R.AtKeyWord);
  AssertEquals('selector count',0,R.SelectorCount);
  AssertEquals('declaration count',0,R.ChildCount);
  AssertEquals('nested rule count',1,R.NestedRuleCount);

  aNestedRule:=R.NestedRules[0];
  AssertEquals('nested selector count',1,aNestedRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('nested selector',TCSSClassNameElement,aNestedRule.Selectors[0]));
  AssertEquals('nested sel name','foo',aSel.Value);
  AssertEquals('nested nested rule count',0,aNestedRule.NestedRuleCount);
  AssertEquals('nested declaration count',1,aNestedRule.ChildCount);
  D:=CheckDeclaration(aNestedRule,0,'width');
  AssertEquals('nested value count',1,D.ChildCount);
  CheckLiteral('nested value',D.Children[0],1,cu_px);
end;

procedure TTestCSSParser.TestStartingStyleInMediaSkipDeclaration;
// a @starting-style in a @media contains only rules, the color:red is skipped
var
  M, R: TCSSAtRuleElement;
  aMediaSel: TCSSIdentifierElement;
  aNestedRule: TCSSRuleElement;
  aSel: TCSSClassNameElement;
  D: TCSSDeclarationElement;
begin
  SkipInvalid:=true;
  M:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@media print { @starting-style { color: red; .foo { width: 1px; } } }')));
  AssertEquals('at keyword','@media',M.AtKeyWord);
  AssertEquals('selector count',1,M.SelectorCount);
  aMediaSel:=TCSSIdentifierElement(CheckClass('media selector',TCSSIdentifierElement,M.Selectors[0]));
  AssertEquals('media selector name','print',aMediaSel.Value);
  AssertEquals('declaration count',0,M.ChildCount);
  AssertEquals('nested rule count',1,M.NestedRuleCount);

  R:=TCSSAtRuleElement(CheckClass('nested at',TCSSAtRuleElement,M.NestedRules[0]));
  AssertEquals('nested at keyword','@starting-style',R.AtKeyWord);
  AssertEquals('nested selector count',0,R.SelectorCount);
  AssertEquals('nested declaration count',0,R.ChildCount);
  AssertEquals('nested nested rule count',1,R.NestedRuleCount);

  aNestedRule:=R.NestedRules[0];
  AssertEquals('nested nested selector count',1,aNestedRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('nested nested selector',TCSSClassNameElement,aNestedRule.Selectors[0]));
  AssertEquals('nested nested sel name','foo',aSel.Value);
  AssertEquals('nested nested declaration count',1,aNestedRule.ChildCount);
  D:=CheckDeclaration(aNestedRule,0,'width');
  AssertEquals('nested nested value count',1,D.ChildCount);
  CheckLiteral('nested nested value',D.Children[0],1,cu_px);
end;

procedure TTestCSSParser.TestSupportsInRule;
// a @supports nested in a style rule can contain declarations and nested rules
var
  aRule, aNestedRule: TCSSRuleElement;
  R: TCSSAtRuleElement;
  aSel: TCSSClassNameElement;
  D: TCSSDeclarationElement;
  Id: TCSSIdentifierElement;
begin
  aRule:=ParseRule('.bar { color:blue; @supports (display:grid) { color:red; .foo { top:1px; } } }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('Selector',TCSSClassNameElement,aRule.Selectors[0]));
  AssertEquals('Sel name','bar',aSel.Value);
  AssertEquals('declaration count',1,aRule.ChildCount);
  D:=CheckDeclaration(aRule,0,'color');
  Id:=TCSSIdentifierElement(CheckClass('Value',TCSSIdentifierElement,D.Children[0]));
  AssertEquals('Value','blue',Id.Value);
  AssertEquals('nested rule count',1,aRule.NestedRuleCount);

  R:=TCSSAtRuleElement(CheckClass('nested at',TCSSAtRuleElement,aRule.NestedRules[0]));
  AssertEquals('nested at keyword','@supports',R.AtKeyWord);
  AssertEquals('nested selector count',1,R.SelectorCount);
  AssertEquals('nested declaration count',1,R.ChildCount);
  D:=CheckDeclaration(R,0,'color');
  Id:=TCSSIdentifierElement(CheckClass('nested value',TCSSIdentifierElement,D.Children[0]));
  AssertEquals('nested value','red',Id.Value);
  AssertEquals('nested nested rule count',1,R.NestedRuleCount);

  aNestedRule:=R.NestedRules[0];
  aSel:=TCSSClassNameElement(CheckClass('nested nested selector',TCSSClassNameElement,aNestedRule.Selectors[0]));
  AssertEquals('nested nested sel name','foo',aSel.Value);
  D:=CheckDeclaration(aNestedRule,0,'top');
  CheckLiteral('nested nested value',D.Children[0],1,cu_px);
end;

procedure TTestCSSParser.TestSupportsSkipDeclaration;
// a @supports contains only rules, the color:red is skipped
var
  R: TCSSAtRuleElement;
  aBody: TCSSCompoundElement;
  aNestedRule: TCSSRuleElement;
  aSel: TCSSClassNameElement;
  D: TCSSDeclarationElement;
begin
  SkipInvalid:=true;
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@supports (display:grid) { color:red; .foo { width:1px; } }')));
  AssertEquals('at keyword','@supports',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  AssertEquals('nested rule count',0,R.NestedRuleCount);
  AssertEquals('child count',1,R.ChildCount);
  aBody:=TCSSCompoundElement(CheckClass('body',TCSSCompoundElement,R.Children[0]));
  AssertEquals('body child count',1,aBody.ChildCount);

  aNestedRule:=TCSSRuleElement(CheckClass('body rule',TCSSRuleElement,aBody.Children[0]));
  AssertEquals('rule selector count',1,aNestedRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('rule selector',TCSSClassNameElement,aNestedRule.Selectors[0]));
  AssertEquals('rule sel name','foo',aSel.Value);
  AssertEquals('rule declaration count',1,aNestedRule.ChildCount);
  D:=CheckDeclaration(aNestedRule,0,'width');
  AssertEquals('rule value count',1,D.ChildCount);
  CheckLiteral('rule value',D.Children[0],1,cu_px);
end;

procedure TTestCSSParser.TestUnknownAtRuleSkipDeclaration;
// an unknown at-rule contains only rules, the color:red is skipped
var
  R: TCSSAtRuleElement;
  aBody: TCSSCompoundElement;
  aNestedRule: TCSSRuleElement;
  aSel: TCSSClassNameElement;
begin
  SkipInvalid:=true;
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@unknown { color:red; .foo { width:1px; } }')));
  AssertEquals('at keyword','@unknown',R.AtKeyWord);
  AssertEquals('selector count',0,R.SelectorCount);
  AssertEquals('nested rule count',0,R.NestedRuleCount);
  AssertEquals('child count',1,R.ChildCount);
  aBody:=TCSSCompoundElement(CheckClass('body',TCSSCompoundElement,R.Children[0]));
  AssertEquals('body child count',1,aBody.ChildCount);

  aNestedRule:=TCSSRuleElement(CheckClass('body rule',TCSSRuleElement,aBody.Children[0]));
  aSel:=TCSSClassNameElement(CheckClass('rule selector',TCSSClassNameElement,aNestedRule.Selectors[0]));
  AssertEquals('rule sel name','foo',aSel.Value);
  CheckDeclaration(aNestedRule,0,'width');
end;

procedure TTestCSSParser.TestKeyframesEmpty;
var
  R: TCSSAtRuleElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,ParseRule('@keyframes fade { }')));
  AssertEquals('at keyword','@keyframes',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  CheckSelector(R,0,'fade');
  AssertEquals('declaration count',0,R.ChildCount);
  AssertEquals('keyframe count',0,R.NestedRuleCount);
end;

procedure TTestCSSParser.TestKeyframesFromTo;
var
  R: TCSSAtRuleElement;
  aKeyframe: TCSSRuleElement;
  D: TCSSDeclarationElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@keyframes fade { from { top: 1px; } to { top: 2px; } }')));
  AssertEquals('at keyword','@keyframes',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  CheckSelector(R,0,'fade');
  AssertEquals('declaration count',0,R.ChildCount);
  AssertEquals('keyframe count',2,R.NestedRuleCount);

  aKeyframe:=R.NestedRules[0];
  AssertEquals('keyframe 0 selector count',1,aKeyframe.SelectorCount);
  CheckClass('keyframe 0 selector',TCSSIdentifierElement,aKeyframe.Selectors[0]);
  CheckSelector(aKeyframe,0,'from');
  AssertEquals('keyframe 0 declaration count',1,aKeyframe.ChildCount);
  D:=CheckDeclaration(aKeyframe,0,'top');
  CheckLiteral('keyframe 0 value',D.Children[0],1,cu_px);

  aKeyframe:=R.NestedRules[1];
  AssertEquals('keyframe 1 selector count',1,aKeyframe.SelectorCount);
  CheckSelector(aKeyframe,0,'to');
  D:=CheckDeclaration(aKeyframe,0,'top');
  CheckLiteral('keyframe 1 value',D.Children[0],2,cu_px);
end;

procedure TTestCSSParser.TestKeyframesPercentage;
var
  R: TCSSAtRuleElement;
  aKeyframe: TCSSRuleElement;
  D: TCSSDeclarationElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@keyframes fade { 0% { top: 1px; } 100% { top: 2px; } }')));
  AssertEquals('at keyword','@keyframes',R.AtKeyWord);
  AssertEquals('keyframe count',2,R.NestedRuleCount);

  aKeyframe:=R.NestedRules[0];
  AssertEquals('keyframe 0 selector count',1,aKeyframe.SelectorCount);
  CheckLiteral('keyframe 0 selector',aKeyframe.Selectors[0],0,cuPercent);
  D:=CheckDeclaration(aKeyframe,0,'top');
  CheckLiteral('keyframe 0 value',D.Children[0],1,cu_px);

  aKeyframe:=R.NestedRules[1];
  AssertEquals('keyframe 1 selector count',1,aKeyframe.SelectorCount);
  CheckLiteral('keyframe 1 selector',aKeyframe.Selectors[0],100,cuPercent);
  D:=CheckDeclaration(aKeyframe,0,'top');
  CheckLiteral('keyframe 1 value',D.Children[0],2,cu_px);
end;

procedure TTestCSSParser.TestKeyframesPercentageList;
var
  R: TCSSAtRuleElement;
  aKeyframe: TCSSRuleElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@keyframes fade { 0%, 50%, to { top: 1px; } }')));
  AssertEquals('keyframe count',1,R.NestedRuleCount);
  aKeyframe:=R.NestedRules[0];
  AssertEquals('keyframe selector count',3,aKeyframe.SelectorCount);
  CheckLiteral('keyframe selector 0',aKeyframe.Selectors[0],0,cuPercent);
  CheckLiteral('keyframe selector 1',aKeyframe.Selectors[1],50,cuPercent);
  CheckSelector(aKeyframe,2,'to');
  AssertEquals('keyframe declaration count',1,aKeyframe.ChildCount);
  CheckDeclaration(aKeyframe,0,'top');
end;

procedure TTestCSSParser.TestKeyframesFloatPercentage;
var
  R: TCSSAtRuleElement;
  aKeyframe: TCSSRuleElement;
  aSel: TCSSFloatElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@keyframes fade { 12.5% { top: 1px; } }')));
  AssertEquals('keyframe count',1,R.NestedRuleCount);
  aKeyframe:=R.NestedRules[0];
  AssertEquals('keyframe selector count',1,aKeyframe.SelectorCount);
  aSel:=TCSSFloatElement(CheckClass('keyframe selector',TCSSFloatElement,aKeyframe.Selectors[0]));
  AssertEquals('keyframe selector value',12.5,aSel.Value,0.001);
  AssertEquals('keyframe selector units',cuPercent,aSel.Units);
  CheckDeclaration(aKeyframe,0,'top');
end;

procedure TTestCSSParser.TestKeyframesMultipleDeclarations;
var
  R: TCSSAtRuleElement;
  aKeyframe: TCSSRuleElement;
  D: TCSSDeclarationElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@keyframes fade { 0% { top: 1px; left: 2px } }')));
  AssertEquals('keyframe count',1,R.NestedRuleCount);
  aKeyframe:=R.NestedRules[0];
  AssertEquals('keyframe declaration count',2,aKeyframe.ChildCount);
  D:=CheckDeclaration(aKeyframe,0,'top');
  CheckLiteral('declaration 0 value',D.Children[0],1,cu_px);
  D:=CheckDeclaration(aKeyframe,1,'left');
  CheckLiteral('declaration 1 value',D.Children[0],2,cu_px);
end;

procedure TTestCSSParser.TestKeyframesVendorPrefixed;
var
  R: TCSSAtRuleElement;
  aKeyframe: TCSSRuleElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@-webkit-keyframes fade { 0% { top: 1px; } }')));
  AssertEquals('at keyword','@-webkit-keyframes',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  CheckSelector(R,0,'fade');
  AssertEquals('keyframe count',1,R.NestedRuleCount);
  aKeyframe:=R.NestedRules[0];
  CheckLiteral('keyframe selector',aKeyframe.Selectors[0],0,cuPercent);

  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@-moz-keyframes fade { to { top: 1px; } }')));
  AssertEquals('moz at keyword','@-moz-keyframes',R.AtKeyWord);
  AssertEquals('moz keyframe count',1,R.NestedRuleCount);
  CheckSelector(R.NestedRules[0],0,'to');
end;

procedure TTestCSSParser.TestKeyframesNameString;
var
  R: TCSSAtRuleElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@keyframes "fade" { }')));
  AssertEquals('at keyword','@keyframes',R.AtKeyWord);
  AssertEquals('selector count',1,R.SelectorCount);
  CheckClass('name',TCSSStringElement,R.Selectors[0]);
  CheckSelector(R,0,'fade');
  AssertEquals('keyframe count',0,R.NestedRuleCount);
end;

procedure TTestCSSParser.TestKeyframesInMedia;
var
  M, R: TCSSAtRuleElement;
  aKeyframe: TCSSRuleElement;
begin
  M:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@media print { @keyframes fade { 0% { top: 1px; } } }')));
  AssertEquals('at keyword','@media',M.AtKeyWord);
  AssertEquals('nested rule count',1,M.NestedRuleCount);

  R:=TCSSAtRuleElement(CheckClass('nested at',TCSSAtRuleElement,M.NestedRules[0]));
  AssertEquals('nested at keyword','@keyframes',R.AtKeyWord);
  CheckSelector(R,0,'fade');
  AssertEquals('keyframe count',1,R.NestedRuleCount);
  aKeyframe:=R.NestedRules[0];
  CheckLiteral('keyframe selector',aKeyframe.Selectors[0],0,cuPercent);
  CheckDeclaration(aKeyframe,0,'top');
end;

procedure TTestCSSParser.TestKeyframesAsString;
var
  R: TCSSAtRuleElement;
begin
  R:=TCSSAtRuleElement(CheckClass('at',TCSSAtRuleElement,
       ParseRule('@keyframes fade { 0%, 50% { top: 1px; } to { top: 2px; } }')));
  AssertEquals('AsString',
    '@keyframes fade { 0%, 50% { top : 1px; } to { top : 2px; } }',R.AsString);
end;

procedure TTestCSSParser.TestSkipUnknownFunction;
begin
  SkipInvalid:=true;
  ParseRule(':-webkit-any(table, thead, tbody, tfoot, tr) > form:-internal-is-html {'+sLineBreak
    +'  display: none !important;'+sLineBreak
    +'}');
end;

procedure TTestCSSParser.TestNestedRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aSel: TCSSClassNameElement;
begin
  aRule:=ParseRule('.parent { .child { } }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('Selector',TCSSClassNameElement,aRule.Selectors[0]));
  AssertEquals('Sel name','parent',aSel.Value);
  AssertEquals('No declarations',0,aRule.ChildCount);
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('Nested selector',TCSSClassNameElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested sel name','child',aSel.Value);
  AssertEquals('No nested declarations',0,aNestedRule.ChildCount);
  AssertEquals('No nested rules',0,aNestedRule.NestedRuleCount);
end;

procedure TTestCSSParser.TestNestedAndSpaceRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aSel: TCSSClassNameElement;
  aAndSel: TCSSIdentifierElement;
  aBin: TCSSBinaryElement;
begin
  aRule:=ParseRule('.parent { & .child { } }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('Selector',TCSSClassNameElement,aRule.Selectors[0]));
  AssertEquals('Sel name','parent',aSel.Value);
  AssertEquals('No declarations',0,aRule.ChildCount);
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('Nested selector',TCSSBinaryElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector operation',boWhiteSpace,aBin.Operation);
  aAndSel:=TCSSIdentifierElement(CheckClass('Nested selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('Nested selector left value','&',aAndSel.Value);
  aSel:=TCSSClassNameElement(CheckClass('Nested selector right',TCSSClassNameElement,aBin.Right));
  AssertEquals('Nested selector right value','child',aSel.Value);
  AssertEquals('No nested declarations',0,aNestedRule.ChildCount);
  AssertEquals('No nested rules',0,aNestedRule.NestedRuleCount);
end;

procedure TTestCSSParser.TestNestedAndNoSpaceRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aSel: TCSSClassNameElement;
  aAndSel: TCSSIdentifierElement;
  aList: TCSSListElement;
begin
  aRule:=ParseRule('.parent { &.child { } }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aSel:=TCSSClassNameElement(CheckClass('Selector',TCSSClassNameElement,aRule.Selectors[0]));
  AssertEquals('Sel name','parent',aSel.Value);
  AssertEquals('No declarations',0,aRule.ChildCount);
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aList:=TCSSListElement(CheckClass('Nested selector',TCSSListElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector list count',2,aList.ChildCount);
  aAndSel:=TCSSIdentifierElement(CheckClass('Nested selector[0]',TCSSIdentifierElement,aList[0]));
  AssertEquals('Nested selector[0] value','&',aAndSel.Value);
  aSel:=TCSSClassNameElement(CheckClass('Nested selector[1]',TCSSClassNameElement,aList[1]));
  AssertEquals('Nested selector[1] value','child',aSel.Value);
  AssertEquals('No nested declarations',0,aNestedRule.ChildCount);
  AssertEquals('No nested rules',0,aNestedRule.NestedRuleCount);
end;

procedure TTestCSSParser.TestNestedPlusRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aIdent: TCSSIdentifierElement;
  aUnary: TCSSUnaryElement;
begin
  aRule:=ParseRule('h1 { + p { } }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Selector',TCSSIdentifierElement,aRule.Selectors[0]));
  AssertEquals('Sel name','h1',aIdent.Value);
  AssertEquals('No declarations',0,aRule.ChildCount);
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aUnary:=TCSSUnaryElement(CheckClass('Nested selector',TCSSUnaryElement,aNestedRule.Selectors[0]));
  if aUnary.Operation<>uoPlus then
    Fail('Nested selector operation expected uoPlus, but found '+GetEnumName(TypeInfo(TCSSUnaryOperation),Ord(aUnary.Operation)));
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector right',TCSSIdentifierElement,aUnary.Right));
  AssertEquals('Nested selector right value','p',aIdent.Value);
  AssertEquals('No nested declarations',0,aNestedRule.ChildCount);
  AssertEquals('No nested rules',0,aNestedRule.NestedRuleCount);
end;

procedure TTestCSSParser.TestNestedAndPlusRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aIdent: TCSSIdentifierElement;
  aBin: TCSSBinaryElement;
begin
  aRule:=ParseRule('h1 { & + p { } }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Selector',TCSSIdentifierElement,aRule.Selectors[0]));
  AssertEquals('Sel name','h1',aIdent.Value);
  AssertEquals('No declarations',0,aRule.ChildCount);
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('Nested selector',TCSSBinaryElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector operation',boPlus,aBin.Operation);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('Nested selector left value','&',aIdent.Value);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector right',TCSSIdentifierElement,aBin.Right));
  AssertEquals('Nested selector right value','p',aIdent.Value);
  AssertEquals('No nested declarations',0,aNestedRule.ChildCount);
  AssertEquals('No nested rules',0,aNestedRule.NestedRuleCount);
end;

procedure TTestCSSParser.TestNestedRule_AppendedAndOperator;
var
  aRule, aNestedRule: TCSSRuleElement;
  aBin: TCSSBinaryElement;
  aClass: TCSSClassNameElement;
  aIdent: TCSSIdentifierElement;
begin
  aRule:=ParseRule(
   '.foo {'+LineEnding
  +'  .bar & {'+LineEnding
  +'  }'+LineEnding
  +'}');
  // outer rule: .foo { }
  AssertEquals('selector count',1,aRule.SelectorCount);
  aClass:=TCSSClassNameElement(CheckClass('Selector',TCSSClassNameElement,aRule.Selectors[0]));
  AssertEquals('Sel name','foo',aClass.Value);
  AssertEquals('No declarations',0,aRule.ChildCount);
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  // nested rule: .bar & { }
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('Nested selector',TCSSBinaryElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector operation',boWhiteSpace,aBin.Operation);
  aClass:=TCSSClassNameElement(CheckClass('Nested selector left',TCSSClassNameElement,aBin.Left));
  AssertEquals('Nested selector left value','bar',aClass.Value);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector right',TCSSIdentifierElement,aBin.Right));
  AssertEquals('Nested selector right value','&',aIdent.Value);
  AssertEquals('No nested declarations',0,aNestedRule.ChildCount);
  AssertEquals('No nested rules',0,aNestedRule.NestedRuleCount);
end;

procedure TTestCSSParser.TestNestedRule_NestedDeclarations;
var
  aRule, aNestedRule: TCSSRuleElement;
  aIdent: TCSSIdentifierElement;
  aBin: TCSSBinaryElement;
  aDecl: TCSSDeclarationElement;
begin
  aRule:=ParseRule(
   'div {'+LineEnding
  +'  & span {'+LineEnding
  +'  }'+LineEnding
  +'  color: blue;'+LineEnding
  +'}');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Selector',TCSSIdentifierElement,aRule.Selectors[0]));
  AssertEquals('Sel name','div',aIdent.Value);
  AssertEquals('Declaration count',0,aRule.ChildCount);
  AssertEquals('Nested rule count',2,aRule.NestedRuleCount);
  // Check nested rule: & span { }
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('Nested selector',TCSSBinaryElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector operation',boWhiteSpace,aBin.Operation);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('Nested selector left value','&',aIdent.Value);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector right',TCSSIdentifierElement,aBin.Right));
  AssertEquals('Nested selector right value','span',aIdent.Value);
  AssertEquals('No nested declarations',0,aNestedRule.ChildCount);
  AssertEquals('No nested rules',0,aNestedRule.NestedRuleCount);
  // Check nested declaration rule
  aNestedRule:=aRule.NestedRules[1];
  AssertEquals('Nested Declaration selector count',0,aNestedRule.SelectorCount);
  // declaration: color: blue
  aDecl:=CheckDeclaration(aNestedRule,0,'color');
  AssertEquals('Declaration value count',1,aDecl.ChildCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Declaration value',TCSSIdentifierElement,aDecl.Children[0]));
  AssertEquals('Declaration value','blue',aIdent.Value);
end;

procedure TTestCSSParser.TestNestedTypeRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aClass: TCSSClassNameElement;
  aIdent: TCSSIdentifierElement;
begin
  aRule:=ParseRule('.parent { div { } }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aClass:=TCSSClassNameElement(CheckClass('Selector',TCSSClassNameElement,aRule.Selectors[0]));
  AssertEquals('Sel name','parent',aClass.Value);
  AssertEquals('No declarations',0,aRule.ChildCount);
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector',TCSSIdentifierElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested sel name','div',aIdent.Value);
  AssertEquals('No nested declarations',0,aNestedRule.ChildCount);
  AssertEquals('No nested rules',0,aNestedRule.NestedRuleCount);
end;

procedure TTestCSSParser.TestNestedTypeSpaceTypeRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aIdent: TCSSIdentifierElement;
  aBin: TCSSBinaryElement;
begin
  aRule:=ParseRule('.parent { div span { } }');
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('Nested selector',TCSSBinaryElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector operation',boWhiteSpace,aBin.Operation);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('Nested selector left value','div',aIdent.Value);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector right',TCSSIdentifierElement,aBin.Right));
  AssertEquals('Nested selector right value','span',aIdent.Value);
end;

procedure TTestCSSParser.TestNestedTypeMultiLineRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aIdent: TCSSIdentifierElement;
  aBin: TCSSBinaryElement;
  aDecl: TCSSDeclarationElement;
  LineLen: Integer;
begin
  // The look ahead for the '{' has to read the next lines and rewind, so the
  // source positions must survive that.
  aRule:=ParseRule(
   '.parent {'+LineEnding
  +'  div'+LineEnding
  +'  span'+LineEnding
  +'  {'+LineEnding
  +'    color: red;'+LineEnding
  +'  }'+LineEnding
  +'}');
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('Nested selector',TCSSBinaryElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector operation',boWhiteSpace,aBin.Operation);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('Nested selector left value','div',aIdent.Value);
  AssertEquals('Nested selector left row',2,aIdent.SourceRow);
  AssertEquals('Nested selector left col',2,aIdent.SourceCol);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector right',TCSSIdentifierElement,aBin.Right));
  AssertEquals('Nested selector right value','span',aIdent.Value);
  AssertEquals('Nested selector right row',3,aIdent.SourceRow);
  // declaration: color: red
  aDecl:=CheckDeclaration(aNestedRule,0,'color');
  AssertEquals('Declaration row',5,aDecl.SourceRow);
  AssertEquals('Declaration col',4,aDecl.SourceCol);
  LineLen:=Length(LineEnding);
  AssertEquals('Declaration source pos',
    (9+LineLen)+(5+LineLen)+(6+LineLen)+(3+LineLen)+4,aDecl.SourcePos);
end;

procedure TTestCSSParser.TestNestedTypeCommaTypeRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aIdent: TCSSIdentifierElement;
begin
  aRule:=ParseRule('.parent { div, span { } }');
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',2,aNestedRule.SelectorCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector[0]',TCSSIdentifierElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector[0] value','div',aIdent.Value);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector[1]',TCSSIdentifierElement,aNestedRule.Selectors[1]));
  AssertEquals('Nested selector[1] value','span',aIdent.Value);
end;

procedure TTestCSSParser.TestNestedTypeAttributeRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aList: TCSSListElement;
  aIdent: TCSSIdentifierElement;
begin
  // the '{' of the statement must be searched behind the edged brackets
  aRule:=ParseRule('.parent { div[title=foo] { } }');
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aList:=TCSSListElement(CheckClass('Nested selector',TCSSListElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector list count',2,aList.ChildCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector[0]',TCSSIdentifierElement,aList[0]));
  AssertEquals('Nested selector[0] value','div',aIdent.Value);
  CheckClass('Nested selector[1]',TCSSArrayElement,aList[1]);
end;

procedure TTestCSSParser.TestNestedTypeStringRule;
var
  aRule, aNestedRule: TCSSRuleElement;
begin
  // the '{' and the ';' within the string and the brackets must be skipped when
  // searching the end of the statement
  aRule:=ParseRule('.parent { div:not([title="a{b;c"]) { } }');
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  AssertEquals('No nested declarations',0,aNestedRule.ChildCount);
end;

procedure TTestCSSParser.TestNestedTypePseudoRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aIdent: TCSSIdentifierElement;
  aList: TCSSListElement;
  aPseudo: TCSSPseudoClassElement;
begin
  // Note: 'div:hover' is a single ctkPSEUDO token, the same token as in the
  // declaration 'color:red', so this needs a look ahead for the '{'.
  aRule:=ParseRule('.parent { div:hover { } }');
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aList:=TCSSListElement(CheckClass('Nested selector',TCSSListElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector list count',2,aList.ChildCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector[0]',TCSSIdentifierElement,aList[0]));
  AssertEquals('Nested selector[0] value','div',aIdent.Value);
  aPseudo:=TCSSPseudoClassElement(CheckClass('Nested selector[1]',TCSSPseudoClassElement,aList[1]));
  AssertEquals('Nested selector[1] value',':hover',aPseudo.Value);
end;

procedure TTestCSSParser.TestNestedTypePseudoElementRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aIdent: TCSSIdentifierElement;
  aBin: TCSSBinaryElement;
begin
  aRule:=ParseRule('.parent { div::before { } }');
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('Nested selector',TCSSBinaryElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested selector operation',boDoubleColon,aBin.Operation);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector left',TCSSIdentifierElement,aBin.Left));
  AssertEquals('Nested selector left value','div',aIdent.Value);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector right',TCSSIdentifierElement,aBin.Right));
  AssertEquals('Nested selector right value','before',aIdent.Value);
end;

procedure TTestCSSParser.TestNestedStarRule;
var
  aRule, aNestedRule: TCSSRuleElement;
  aIdent: TCSSIdentifierElement;
begin
  aRule:=ParseRule('.parent { * { } }');
  AssertEquals('Nested rule count',1,aRule.NestedRuleCount);
  aNestedRule:=aRule.NestedRules[0];
  AssertEquals('Nested selector count',1,aNestedRule.SelectorCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Nested selector',TCSSIdentifierElement,aNestedRule.Selectors[0]));
  AssertEquals('Nested sel name','*',aIdent.Value);
end;

procedure TTestCSSParser.TestPseudoElement_TrailingSelectorDropsRule;
// a pseudo element must be the last of a compound selector, otherwise the
// selector is invalid and the whole rule is dropped

  procedure CheckDropped(const aSelector: string);
  var
    L: TCSSCompoundElement;
    aRule: TCSSRuleElement;
    aIdent: TCSSIdentifierElement;
  begin
    Parse(aSelector+' { color: red; } div { }');
    L:=TCSSCompoundElement(CheckClass(aSelector+' list',TCSSCompoundElement,ParseResult));
    AssertEquals(aSelector+' rule count',1,L.ChildCount);
    aRule:=TCSSRuleElement(CheckClass(aSelector+' rule',TCSSRuleElement,L.Children[0]));
    AssertEquals(aSelector+' selector count',1,aRule.SelectorCount);
    aIdent:=TCSSIdentifierElement(CheckClass(aSelector+' selector',TCSSIdentifierElement,aRule.Selectors[0]));
    AssertEquals(aSelector+' selector name','div',aIdent.Value);
  end;

begin
  SkipInvalid:=true;
  CheckDropped('a::b.c');
  CheckDropped('a::b#c');
  CheckDropped('a::b[c]');
  CheckDropped('a::b*');
  CheckDropped('::b.c');
  CheckDropped('::b#c');
  CheckDropped('a::b(1).c');
  CheckDropped('a::b.c span');
  CheckDropped('span a::b.c');
  CheckDropped('a::b:hover.c');
  CheckDropped('a::b:hover#c');
end;

procedure TTestCSSParser.TestPseudoElement_TrailingSelectorInSelectorList;
var
  L: TCSSCompoundElement;
begin
  SkipInvalid:=true;
  Parse('a::b.c, div { color: red; }');
  L:=TCSSCompoundElement(CheckClass('list',TCSSCompoundElement,ParseResult));
  AssertEquals('rule count',0,L.ChildCount);
end;

procedure TTestCSSParser.TestPseudoElement_TrailingSelectorInNestedRule;
var
  aRule: TCSSRuleElement;
begin
  SkipInvalid:=true;
  aRule:=ParseRule('.p { a::b.c { color: blue; } color: red; }');
  AssertEquals('Nested rule count',0,aRule.NestedRuleCount);
  CheckDeclaration(aRule,0,'color');
end;

procedure TTestCSSParser.TestPseudoElement_TrailingSelectorInIs;
// :is() is forgiving: an invalid argument does not drop the rule
var
  aRule: TCSSRuleElement;
  aList: TCSSListElement;
  aCall: TCSSCallElement;
  aIdent: TCSSIdentifierElement;
begin
  SkipInvalid:=true;
  aRule:=ParseRule('div:is(a::b.c, span) { }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aList:=TCSSListElement(CheckClass('selector',TCSSListElement,aRule.Selectors[0]));
  AssertEquals('list count',2,aList.ChildCount);
  aCall:=TCSSCallElement(CheckClass('call',TCSSCallElement,aList.Children[1]));
  AssertEquals('call name',':is',aCall.Name);
  AssertEquals('arg count',2,aCall.ArgCount);
  AssertTrue('arg 0 is invalid',aCall.Args[0].ClassType=TCSSElement);
  aIdent:=TCSSIdentifierElement(CheckClass('arg 1',TCSSIdentifierElement,aCall.Args[1]));
  AssertEquals('arg 1 name','span',aIdent.Value);
end;

procedure TTestCSSParser.TestPseudoElement_TrailingSelectorInNot;
// :not() is not forgiving: an invalid argument drops the rule
var
  L: TCSSCompoundElement;
begin
  SkipInvalid:=true;
  Parse('div:not(a::b.c) { color: red; }');
  L:=TCSSCompoundElement(CheckClass('list',TCSSCompoundElement,ParseResult));
  AssertEquals('rule count',0,L.ChildCount);
end;

procedure TTestCSSParser.TestPseudoElement_DescendantIsValid;
// 'a::b .c' is a valid descendant selector (although it matches nothing)
var
  aRule: TCSSRuleElement;
  aBin, aLeft: TCSSBinaryElement;
begin
  aRule:=ParseRule('a::b .c { }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aBin:=TCSSBinaryElement(CheckClass('selector',TCSSBinaryElement,aRule.Selectors[0]));
  AssertEquals('selector operation',boWhiteSpace,aBin.Operation);
  aLeft:=TCSSBinaryElement(CheckClass('left',TCSSBinaryElement,aBin.Left));
  AssertEquals('left operation',boDoubleColon,aLeft.Operation);
  CheckClass('right',TCSSClassNameElement,aBin.Right);
end;

procedure TTestCSSParser.TestPseudoElement_PseudoClassAfter;
// pseudo classes after a pseudo element belong to the same compound selector
var
  aRule: TCSSRuleElement;
  aList: TCSSListElement;
  aBin: TCSSBinaryElement;
  aPseudo: TCSSPseudoClassElement;
  aIdent: TCSSIdentifierElement;
begin
  aRule:=ParseRule('.scroll-box::-webkit-scrollbar-button:vertical:decrement { }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aList:=TCSSListElement(CheckClass('selector',TCSSListElement,aRule.Selectors[0]));
  AssertEquals('list count',3,aList.ChildCount);
  aBin:=TCSSBinaryElement(CheckClass('list[0]',TCSSBinaryElement,aList[0]));
  AssertEquals('list[0] operation',boDoubleColon,aBin.Operation);
  CheckClass('list[0] left',TCSSClassNameElement,aBin.Left);
  aIdent:=TCSSIdentifierElement(CheckClass('list[0] right',TCSSIdentifierElement,aBin.Right));
  AssertEquals('list[0] right value','-webkit-scrollbar-button',aIdent.Value);
  aPseudo:=TCSSPseudoClassElement(CheckClass('list[1]',TCSSPseudoClassElement,aList[1]));
  AssertEquals('list[1] value',':vertical',aPseudo.Value);
  aPseudo:=TCSSPseudoClassElement(CheckClass('list[2]',TCSSPseudoClassElement,aList[2]));
  AssertEquals('list[2] value',':decrement',aPseudo.Value);
end;

procedure TTestCSSParser.TestPseudoElement_PseudoClassAfterUnary;
var
  aRule: TCSSRuleElement;
  aList: TCSSListElement;
  aUn: TCSSUnaryElement;
  aPseudo: TCSSPseudoClassElement;
begin
  aRule:=ParseRule('::before:hover { }');
  AssertEquals('selector count',1,aRule.SelectorCount);
  aList:=TCSSListElement(CheckClass('selector',TCSSListElement,aRule.Selectors[0]));
  AssertEquals('list count',2,aList.ChildCount);
  aUn:=TCSSUnaryElement(CheckClass('list[0]',TCSSUnaryElement,aList[0]));
  AssertTrue('list[0] operation',aUn.Operation=uoDoubleColon);
  aPseudo:=TCSSPseudoClassElement(CheckClass('list[1]',TCSSPseudoClassElement,aList[1]));
  AssertEquals('list[1] value',':hover',aPseudo.Value);
end;

procedure TTestCSSParser.TestNestedRule_DeclarationNoSpace;
var
  aRule: TCSSRuleElement;
  aDecl: TCSSDeclarationElement;
  aIdent: TCSSIdentifierElement;
begin
  // 'color:red' has no space, so the ':red' is a ctkPSEUDO token, but it is a
  // declaration, not a nested rule.
  aRule:=ParseRule('.parent { color:red; }');
  AssertEquals('Nested rule count',0,aRule.NestedRuleCount);
  aDecl:=CheckDeclaration(aRule,0,'color');
  AssertEquals('Declaration value count',1,aDecl.ChildCount);
  aIdent:=TCSSIdentifierElement(CheckClass('Declaration value',TCSSIdentifierElement,aDecl.Children[0]));
  AssertEquals('Declaration value','red',aIdent.Value);
end;

procedure TTestCSSParser.TestNestedRule_CustomProperty;
var
  aRule: TCSSRuleElement;
begin
  aRule:=ParseRule('.parent { --my-var: 1px; }');
  AssertEquals('Nested rule count',0,aRule.NestedRuleCount);
  CheckDeclaration(aRule,0,'--my-var');
end;

procedure TTestCSSParser.TestDeclarationSourcePosition;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
begin
  // The declaration source position must point to the start of the attribute name.
  R:=ParseRule('a {'+LineEnding
              +'  padding-top: 3px;'+LineEnding
              +'}');
  D:=CheckDeclaration(R,0,'padding-top');
  AssertEquals('Declaration source row',2,D.SourceRow);
  AssertEquals('Declaration source col',2,D.SourceCol);
end;

procedure TTestCSSParser.TestDeclarationValueSourcePosition;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  V : TCSSElement;
begin
  // The declaration value source position must point to the start of the value.
  R:=ParseRule('a {'+LineEnding
              +'  padding-top: 3px;'+LineEnding
              +'}');
  D:=CheckDeclaration(R,0,'padding-top');
  AssertEquals('Value count',1,D.ChildCount);
  V:=D.Children[0];
  AssertNotNull('Value not nil',V);
  AssertEquals('Value source row',2,V.SourceRow);
  AssertEquals('Value source col',15,V.SourceCol);
end;

procedure TTestCSSParser.TestDeclarationValueSourceStreamPos;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  V : TCSSElement;
  LineStart : Integer;
begin
  // SourcePos is the 0-based stream position of the start of the element.
  // On a single line it equals the (0-based) column.
  R:=ParseRule('a{p:b}');
  D:=CheckDeclaration(R,0,'p');
  AssertEquals('Declaration source pos',2,D.SourcePos); // 'p' is at offset 2
  AssertEquals('Value count',1,D.ChildCount);
  V:=D.Children[0];
  AssertEquals('Value source pos',4,V.SourcePos); // 'b' is at offset 4

  // On later lines it accounts for the preceding lines and their line endings.
  R:=ParseRule('a {'+LineEnding
              +'  padding-top: 3px;'+LineEnding
              +'}');
  LineStart:=Length('a {')+Length(LineEnding); // offset of the start of line 2
  D:=CheckDeclaration(R,0,'padding-top');
  AssertEquals('Declaration source pos',LineStart+2,D.SourcePos);
  AssertEquals('Value count',1,D.ChildCount);
  V:=D.Children[0];
  AssertEquals('Value source pos',LineStart+15,V.SourcePos);

  // A unary value points at the operator.
  R:=ParseRule('a{p:>b}');
  D:=CheckDeclaration(R,0,'p');
  AssertEquals('Unary value count',1,D.ChildCount);
  V:=D.Children[0];
  CheckClass('Unary value class',TCSSUnaryElement,V);
  AssertEquals('Unary value source pos',4,V.SourcePos); // '>' is at offset 4
end;

procedure TTestCSSParser.TestDeclarationValueClassSourcePosition;

  // Parse 'a{p:<aValue>}' and check that the value element is of the expected
  // class and its source position points to the start of the value (column 4).
  procedure CheckValuePos(const aValue: String; aExpectedClass: TCSSElementClass);
  var
    R : TCSSRuleElement;
    D : TCSSDeclarationElement;
    V : TCSSElement;
  begin
    R:=ParseRule('a{p:'+aValue+'}');
    D:=CheckDeclaration(R,0,'p');
    AssertEquals('Value count for '+aValue,1,D.ChildCount);
    V:=D.Children[0];
    CheckClass('Value class for '+aValue,aExpectedClass,V);
    AssertEquals('Value source row for '+aValue,1,V.SourceRow);
    AssertEquals('Value source col for '+aValue,4,V.SourceCol);
  end;

begin
  CheckValuePos('b',TCSSIdentifierElement);
  CheckValuePos('3px',TCSSIntegerElement);
  CheckValuePos('-.5em',TCSSFloatElement);
  CheckValuePos('"b"',TCSSStringElement);
  CheckValuePos('#ABABAB',TCSSHashValueElement);
  CheckValuePos('url("b.c")',TCSSURLElement);
  CheckValuePos('U+0400',TCSSUnicodeRangeElement);
end;

procedure TTestCSSParser.TestDeclarationValueStartLocation;

  // Parse 'a{p:<aValue>}' and check that GetValueStartLocation returns the start
  // of the value (row 1, column aExpectedCol). The value starts at column 4.
  procedure CheckStart(const aValue: String; aExpectedClass: TCSSElementClass; aExpectedCol: Integer);
  var
    R : TCSSRuleElement;
    D : TCSSDeclarationElement;
    aRow, aCol : Integer;
  begin
    R:=ParseRule('a{p:'+aValue+'}');
    D:=CheckDeclaration(R,0,'p');
    AssertEquals('Value count for '+aValue,1,D.ChildCount);
    CheckClass('Value class for '+aValue,aExpectedClass,D.Children[0]);
    D.GetValueStartLocation(aRow,aCol);
    AssertEquals('Value start row for '+aValue,1,aRow);
    AssertEquals('Value start col for '+aValue,aExpectedCol,aCol);
  end;

begin
  CheckStart('b',TCSSIdentifierElement,4);        // simple identifier
  CheckStart('calc(1px)',TCSSCallElement,4);      // function call
  CheckStart('(1 + 2)',TCSSParenthesisElement,4); // parenthesized value: the opening bracket
  CheckStart('>b',TCSSUnaryElement,4);            // unary: the prefix operator
end;

procedure TTestCSSParser.TestDeclarationValueEndLocation;

  // Parse 'a{p:<aValue>}' and check that GetValueEndLocation returns the position
  // right after the last character of the value.
  procedure CheckEnd(const aValue: String; aExpectedClass: TCSSElementClass; aExpectedCol: Integer);
  var
    R : TCSSRuleElement;
    D : TCSSDeclarationElement;
    aRow, aCol : Integer;
  begin
    R:=ParseRule('a{p:'+aValue+'}');
    D:=CheckDeclaration(R,0,'p');
    AssertEquals('Value count for '+aValue,1,D.ChildCount);
    CheckClass('Value class for '+aValue,aExpectedClass,D.Children[0]);
    // The parser stored the exact end location in the EndRow/EndCol properties.
    AssertEquals('EndRow for '+aValue,1,D.EndRow);
    AssertEquals('EndCol for '+aValue,aExpectedCol,D.EndCol);
    // GetValueEndLocation returns the stored position.
    D.GetValueEndLocation(aRow,aCol);
    AssertEquals('Value end row for '+aValue,1,aRow);
    AssertEquals('Value end col for '+aValue,aExpectedCol,aCol);
  end;

begin
  // The value starts at column 4; the end column is 4 + length of the value text.
  CheckEnd('b',TCSSIdentifierElement,5);            // 'b'
  CheckEnd('3px',TCSSIntegerElement,7);             // '3px'
  CheckEnd('calc(1px)',TCSSCallElement,13);         // 'calc(1px)'
  CheckEnd('(1 + 2)',TCSSParenthesisElement,11);    // '(1 + 2)'
  CheckEnd('>b',TCSSUnaryElement,6);                // '>b'
end;

procedure TTestCSSParser.TestDeclarationValueEndLocationExact;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
begin
  // Leading/trailing whitespace: the end excludes the trailing space.
  //             0123456789
  R:=ParseRule('a{p:  3px }');
  D:=CheckDeclaration(R,0,'p');
  AssertEquals('spaced EndRow',1,D.EndRow);
  AssertEquals('spaced EndCol',9,D.EndCol); // after 'x' at col 8

  // Non-canonical spacing inside parentheses: the end is the actual ')' position.
  //             0123456789012
  R:=ParseRule('a{p:( 1 + 2 )}');
  D:=CheckDeclaration(R,0,'p');
  AssertEquals('spaced paren EndRow',1,D.EndRow);
  AssertEquals('spaced paren EndCol',13,D.EndCol); // after ')' at col 12

  // !important is not part of the value.
  //             0123456789
  R:=ParseRule('a{p:3px !important}');
  D:=CheckDeclaration(R,0,'p');
  AssertTrue('important flag',D.IsImportant);
  AssertEquals('important EndRow',1,D.EndRow);
  AssertEquals('important EndCol',7,D.EndCol); // after 'x' at col 6, excludes !important
end;

procedure TTestCSSParser.TestDeclarationParenthesisValue;
var
  R : TCSSRuleElement;
  D : TCSSDeclarationElement;
  aParen : TCSSParenthesisElement;
  aBin : TCSSBinaryElement;
begin
  R:=ParseRule('a{p:(1 + 2)}');
  D:=CheckDeclaration(R,0,'p');
  AssertEquals('Value count',1,D.ChildCount);
  aParen:=TCSSParenthesisElement(CheckClass('Value',TCSSParenthesisElement,D.Children[0]));
  // The parenthesis node points at the opening bracket ...
  AssertEquals('Parenthesis source row',1,aParen.SourceRow);
  AssertEquals('Parenthesis source col',4,aParen.SourceCol);
  // ... and wraps the inner expression, which keeps its own position (the operator).
  AssertEquals('Parenthesis child count',1,aParen.ChildCount);
  aBin:=TCSSBinaryElement(CheckClass('Inner value',TCSSBinaryElement,aParen.Children[0]));
  AssertEquals('Inner binary operation',boPlus,aBin.Operation);
  AssertEquals('Inner binary source col',7,aBin.SourceCol);
  CheckLiteral('Inner binary left',aBin.Left,1);
  CheckLiteral('Inner binary right',aBin.Right,2);
  // The parentheses round-trip through AsString.
  AssertEquals('AsString','(1 + 2)',aParen.AsString);
end;



{ TTestBaseCSSParser }

function TTestBaseCSSParser.GetFirstRule: TCSSRuleElement;
var
  L : TCSSCompoundElement;
begin
  L:=TCSSCompoundElement(CheckClass('list',TCSSCompoundElement,ParseResult));
  AssertTrue('Result has at least 1 child',L.ChildCount>0);
  if L.Children[0] is TCSSAtRuleElement then
    Result:=TCSSAtRuleElement(CheckClass('First element is rule',TCSSAtRuleElement,L.Children[0]))
  else
    Result:=TCSSRuleElement(CheckClass('First element is rule',TCSSRuleElement,L.Children[0]));
end;

function TTestBaseCSSParser.GetFirstInlineDeclaration: TCSSDeclarationElement;
var
  Rule: TCSSRuleElement;
begin
  Rule:=TCSSRuleElement(CheckClass('rule',TCSSRuleElement,ParseResult));
  if Rule.ChildCount=0 then
    Fail('No valid child found');
  Result:=TCSSDeclarationElement(CheckClass('declaration',TCSSDeclarationElement,Rule.Children[0]));
end;

function TTestBaseCSSParser.OnScannerWarn(Sender: TObject; Msg: string; aRow, aCol: integer
  ): boolean;
var
  aScanner: TCSSScanner;
begin
  Result:=true;
  aScanner:=FParser.Scanner;
  writeln('TTestBaseCSSParser.OnScannerWarn ',aScanner.CurFilename+'('+IntToStr(aRow)+','+IntToStr(aCol)+') ',Msg);
end;

procedure TTestBaseCSSParser.SetUp;
begin
  inherited SetUp;
  FParser:=Nil;
  FSource:=Nil;
end;

procedure TTestBaseCSSParser.Clear;

begin
  if FParseResult<>FToFree then
    FreeAndNil(FToFree);
  FreeAndNil(FParseResult);
  FreeAndNil(FParser);
  FreeAndNil(FSource);
end;

procedure TTestBaseCSSParser.TearDown;
begin
  Clear;
  inherited TearDown;
end;

procedure TTestBaseCSSParser.CreateParser(const ASource: string);
begin
  Clear;
  FSource:=TStringStream.Create(ASource);
  FParser:=TCSSParser.Create(FSource);
  if SkipInvalid then
    FParser.Scanner.OnWarn:=@OnScannerWarn;
end;

procedure TTestBaseCSSParser.Parse;
begin
  FParseResult:=FParser.Parse;
  FToFree:=FParseResult;
end;

procedure TTestBaseCSSParser.ParseInline;
begin
  FParseResult:=FParser.ParseInline;
  FToFree:=FParseResult;
end;

procedure TTestBaseCSSParser.Parse(const aSource: String);
begin
  CreateParser(aSource);
  Parse;
end;

procedure TTestBaseCSSParser.ParseInline(const aSource: String);
begin
  CreateParser(aSource);
  ParseInline;
end;

function TTestBaseCSSParser.ParseRule(const aSource: String): TCSSRuleElement;
begin
  Parse(aSource);
  if ParseResult is TCSSRuleElement then
    Result:=ParseResult as TCSSRuleElement
  else
    Result:=FirstRule;
end;

procedure TTestBaseCSSParser.AssertEquals(AMessage : String; AExpected, AActual: TCSSUnit);

Var
  S,EN1,EN2 : String;

begin
  If (AActual<>AExpected) then
    begin
    EN1:=GetEnumName(TypeINfo(TCSSUnit),Ord(AExpected));
    EN2:=GetEnumName(TypeINfo(TCSSUnit),Ord(AActual));
    S:=Format('%s : %s <> %s',[AMessage,EN1,EN2]);
    Fail(S);
    end;
end;

procedure TTestBaseCSSParser.AssertEquals(AMessage: String; AExpected, AActual: TCSSBinaryOperation);
Var
  S,EN1,EN2 : String;

begin
  If (AActual<>AExpected) then
    begin
    EN1:=GetEnumName(TypeINfo(TCSSBinaryOperation),Ord(AExpected));
    EN2:=GetEnumName(TypeINfo(TCSSBinaryOperation),Ord(AActual));
    S:=Format('%s : %s <> %s',[AMessage,EN1,EN2]);
    Fail(S);
    end;
end;


function TTestBaseCSSParser.CheckClass(const aMsg: String; aExpectedClass: TCSSElementClass; aActual: TCSSElement): TCSSElement;
begin
  AssertNotNull(aMsg+': Not null element',aExpectedClass);
  AssertNotNull(aMsg+': Not null class',aActual);
  AssertEquals(aMsg,aExpectedClass,aActual.ClassType);
  Result:=aActual;
end;

function TTestBaseCSSParser.CheckDeclaration(aRule: TCSSRuleElement; aIndex: Integer): TCSSDeclarationElement;
begin
  AssertTrue('Have rule child '+IntToStr(aIndex),aIndex<aRule.ChildCount);
  Result:=TCSSDeclarationElement(CheckClass('Decl', TCSSDeclarationElement,aRule.Children[aIndex]));
end;

function TTestBaseCSSParser.CheckDeclaration(aRule: TCSSRuleElement; aIndex: Integer; const AKey: String): TCSSDeclarationElement;

var
  ID : TCSSIdentifierElement;

begin
  Result:=CheckDeclaration(aRule,aIndex);
  AssertEquals('Key count', 1, Result.KeyCount);
  ID:=TCSSIdentifierElement(CheckClass('key 0', TCSSIdentifierElement,Result.Keys[0]));
  AssertEquals('Key 0  name',aKey,id.Value);
end;

function TTestBaseCSSParser.CheckSelector(aRule: TCSSRuleElement; aIndex: Integer): TCSSElement;
begin
  AssertTrue('Have rule selector '+IntToStr(aIndex),aIndex<aRule.SelectorCount);
  Result:=aRule.Selectors[aIndex];
  AssertNotNull('Have selector non-nil',Result);
end;

function TTestBaseCSSParser.CheckSelector(aRule: TCSSRuleElement; aIndex: Integer; const aName: String): TCSSElement;
begin
  Result:=CheckSelector(aRule,aIndex);
  if Result is TCSSIdentifierElement then
    AssertEquals('Selector '+IntToStr(aIndex)+'name',aName,TCSSIdentifierElement(Result).Name)
  else if Result is TCSSStringElement then
    AssertEquals('Selector '+IntToStr(aIndex)+'name',aName,TCSSStringElement(Result).Value)
  else
    Fail('Selector '+IntToStr(aIndex)+' has no known type')
end;

function TTestBaseCSSParser.CheckList(aList: TCSSListElement; aIndex: Integer): TCSSElement;
begin
  AssertTrue('Have list index '+IntToStr(aIndex),aIndex<aList.ChildCount);
  Result:=aList[aIndex];
  AssertNotNull('Have element non-nil',Result);
end;

function TTestBaseCSSParser.CheckList(aList: TCSSListElement; aIndex: Integer; const aName: String): TCSSElement;
begin
  Result:=CheckList(aList,aIndex);
  if Result is TCSSIdentifierElement then
    AssertEquals('List element '+IntToStr(aIndex)+'name',aName,TCSSIdentifierElement(Result).Name)
  else if Result is TCSSStringElement then
    AssertEquals('List element '+IntToStr(aIndex)+'name',aName,TCSSStringElement(Result).Value)
  else
    Fail('List element '+IntToStr(aIndex)+' has no known type')
end;

function TTestBaseCSSParser.CheckLiteral(Msg: String; aEl: TCSSelement; aValue: String): TCSSStringElement;

begin
  Result:=TCSSStringElement(CheckClass(Msg+': class', TCSSStringElement,aEl));
  AssertEquals(Msg+': String Value',aValue,Result.Value);
end;

function TTestBaseCSSParser.CheckLiteral(Msg: String; aEl: TCSSelement; aValue: Integer): TCSSIntegerElement;
begin
  Result:=TCSSIntegerElement(CheckClass(Msg+': Class', TCSSIntegerElement,aEl));
  AssertEquals(Msg+': Value ',aValue,Result.Value);
end;

function TTestBaseCSSParser.CheckLiteral(Msg: String; aEl: TCSSelement; aValue: Integer; AUnits: TCSSUnit): TCSSIntegerElement;
begin
  Result:=CheckLiteral(Msg,aEl,aValue);
  AssertEquals('Units',aUnits,Result.Units);
end;

function TTestBaseCSSParser.GetCalArg(aCall: TCSSCallElement; aIndex: Integer): TCSSElement;
begin
  AssertNotNull('Have call element',aCall);
  AssertTrue('Have argument '+IntToStr(aIndex),aIndex<aCall.ChildCount);
  Result:=aCall.Children[0];
  AssertNotNull('Have call argument',Result);
end;

function TTestBaseCSSParser.GetSecondRule: TCSSRuleElement;
var
  L : TCSSCompoundElement;
begin
  L:=TCSSCompoundElement(CheckClass('list',TCSSCompoundElement,ParseResult));
  AssertTrue('Result has at least 2 children',L.ChildCount>1);
  if L.Children[1] is TCSSAtRuleElement then
    Result:=TCSSAtRuleElement(CheckClass('Second element is rule',TCSSAtRuleElement,L.Children[1]))
  else
    Result:=TCSSRuleElement(CheckClass('Second element is rule',TCSSRuleElement,L.Children[1]));
end;

initialization
  RegisterTests([TTestCSSParser,TTestCSSFilesParser]);
end.

