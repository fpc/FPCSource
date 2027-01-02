{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2017 by Michael Van Canneyt

    Unit tests for Pascal-to-Javascript converter class.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************

 Examples:
   ./testpas2js --suite=TTestOptimizations
   ./testpas2js --suite=TTestOptimizations.TestOmitLocalVar
}
unit TCOptimizations;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, testregistry, fppas2js, pastree,
  PScanner, Pas2jsUseAnalyzer, PasResolver, PasResolveEval,
  TCModules;

type

  { TCustomTestOptimizations }

  TCustomTestOptimizations = class(TCustomTestModule)
  private
    FAnalyzerModule: TPas2JSAnalyzer;
    FAnalyzerProgram: TPas2JSAnalyzer;
    FWholeProgramOptimization: boolean;
    function OnConverterIsElementUsed(Sender: TObject; El: TPasElement): boolean;
    function OnConverterIsNameUsed(Sender: TObject; El: TPasElement; const JSName: string): boolean;
    function OnConverterIsTypeInfoUsed(Sender: TObject; El: TPasElement): boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    procedure ParseModule; override;
    procedure ParseProgram; override;
    function CreateConverter: TPasToJSConverter; override;
  public
    property AnalyzerModule: TPas2JSAnalyzer read FAnalyzerModule;
    property AnalyzerProgram: TPas2JSAnalyzer read FAnalyzerProgram;
    property WholeProgramOptimization: boolean read FWholeProgramOptimization
        write FWholeProgramOptimization;
  end;

  { TTestOptimizations }

  TTestOptimizations = class(TCustomTestOptimizations)
  published
    // unit optimization: jsshortrefglobals
    procedure TestOptShortRefGlobals_Program;
    procedure TestOptShortRefGlobals_Unit_FromIntfImpl_ToIntfImpl;
    procedure TestOptShortRefGlobals_Enums;
    procedure TestOptShortRefGlobals_Property;
    procedure TestOptShortRefGlobals_ExternalAbstract;
    procedure TestOptShortRefGlobals_Class;
    procedure TestOptShortRefGlobals_NestedClass;
    procedure TestOptShortRefGlobals_GenericFunction;
    procedure TestOptShortRefGlobals_GenericMethod_Call;
    procedure TestOptShortRefGlobals_GenericStaticMethod_Call;
    // ToDo: GenericMethod_CallInherited ObjFPC+Delphi
    procedure TestOptShortRefGlobals_GenericClassHelperMethod;
    procedure TestOptShortRefGlobals_GenericMethod_ProcVar;
    procedure TestOptShortRefGlobals_GenericStaticMethod_ProcVar;
    procedure TestOptShortRefGlobals_SameUnit_EnumType;
    procedure TestOptShortRefGlobals_SameUnit_ClassType;
    procedure TestOptShortRefGlobals_SameUnit_RecordType;
    procedure TestOptShortRefGlobals_Unit_InitNoImpl;

    // Obfuscate Identifiers
    procedure TestObfuscateLocalIdentifiers_Program; // ToDo

    // unit optimization: jssetshortcuts
    procedure TestOptSetShortcuts_InSingle_Enum;
    procedure TestOptSetShortcuts_InSingle_Char;
    procedure TestOptSetShortcuts_InSingle_Integer;
    procedure TestOptSetShortcuts_InSingle_Precedence;
    procedure TestOptSetShortcuts_NotInSingle;
    procedure TestOptSetShortcuts_InOther_Keep;
    procedure TestOptSetShortcuts_IntersectSingle_Empty;
    procedure TestOptSetShortcuts_IntersectSingle_Right;
    procedure TestOptSetShortcuts_IntersectSingle_CharInt;
    procedure TestOptSetShortcuts_IntersectOther_Keep;
    procedure TestOptSetShortcuts_Off;

    // unit optimization: jsinlinerefindex
    procedure TestOptInlineRefIndex_Const;
    procedure TestOptInlineRefIndex_Variable_Keep;
    procedure TestOptInlineRefIndex_COMIntf;
    procedure TestOptInlineRefIndex_Off;

    // unit optimization: jsfoldconstants
    procedure TestOptFoldConstants_Integer;
    procedure TestOptFoldConstants_Bitwise;
    procedure TestOptFoldConstants_Boolean;
    procedure TestOptFoldConstants_String;
    procedure TestOptFoldConstants_Float_Keep;
    procedure TestOptFoldConstants_Checks;
    procedure TestOptFoldConstants_Off;
    procedure TestOptDirectReturn;
    procedure TestOptDirectReturn_Method;
    procedure TestOptDirectReturn_Unit;
    procedure TestOptDirectReturn_Array;
    procedure TestOptDirectReturn_Keep;
    procedure TestOptDirectReturn_Record_Keep;
    procedure TestOptDirectReturn_Asm_Keep;
    procedure TestOptDirectReturn_Format_Keep;
    procedure TestOptDirectReturn_Exit;
    procedure TestOptDirectReturn_Exit_Keep;
    procedure TestOptDirectReturn_Off;
    procedure TestOptShareSets;
    procedure TestOptShareSets_Keep;
    procedure TestOptShareSets_SetShortcuts;
    procedure TestOptShareSets_Off;
    procedure TestOptShareSets_Unit;
    procedure TestOptShareRefs_Loop;
    procedure TestOptShareRefs_TempValue;
    procedure TestOptShareRefs_Block;
    procedure TestOptShareRefs_Nested;
    procedure TestOptShareRefs_AnonymousFunction;
    procedure TestOptShareRefs_RangeCheck;
    procedure TestOptShareRefs_TypeHelper;
    procedure TestOptShareRefs_Keep;
    procedure TestOptShareRefs_BuiltInProc;
    procedure TestOptShareRefs_Global;
    procedure TestOptShareRefs_GlobalRecord;
    procedure TestOptShareRefs_Field;
    procedure TestOptShareRefs_Local;
    procedure TestOptShareRefs_ArrayElement;
    procedure TestOptShareRefs_ReplacedObject;
    procedure TestOptShareRefs_PathAsm;
    procedure TestOptShareRefs_Off;
    procedure TestOptCombineVars;
    procedure TestOptCombineVars_Block;
    procedure TestOptCombineVars_Asm;
    procedure TestOptCombineVars_Off;
    procedure TestOptSkipArrayClone_ReturnLocal;
    procedure TestOptSkipArrayClone_ReturnKeep;
    procedure TestOptSkipArrayClone_Temporary;
    procedure TestOptSkipArrayClone_RecordElement;
    procedure TestOptSkipArrayClone_Off;
    procedure TestOptOmitConstants;
    procedure TestOptOmitConstants_Members;
    procedure TestOptOmitConstants_Asm;
    procedure TestOptOmitConstants_Unit;
    procedure TestOptOmitConstants_LibraryExport;
    procedure TestOptShareRefs_InlineVar;
    procedure TestOptCombineVars_InlineVar;
    procedure TestOptOmitConstants_InlineConst;
    procedure TestOptOmitConstants_Off;
    procedure TestOptInitVars;
    procedure TestOptInitVars_Keep;
    procedure TestOptInitVars_Exit;
    procedure TestOptInitVars_NestedProc;
    procedure TestOptInitVars_Asm;
    procedure TestOptInitVars_COMInterface;
    procedure TestOptInitVars_CombineVars;
    procedure TestOptInitVars_RangeCheck;
    procedure TestOptInitVars_ForLoop;
    procedure TestOptInitVars_Block;
    procedure TestOptInitVars_BlockAnonymous;
    procedure TestOptInitVars_ForLoopCombineVars;
    procedure TestOptInitVars_Branches;
    procedure TestOptInitVars_BranchesKeep;
    procedure TestOptInitVars_BranchesExit;
    procedure TestOptInitVars_BranchesRepeat;
    procedure TestOptInitVars_SetLength;
    procedure TestOptInitVars_SetLengthKeep;
    procedure TestOptInitVars_Off;
    procedure TestOptCompoundAssign;
    procedure TestOptCompoundAssign_Paths;
    procedure TestOptCompoundAssign_Keep;
    procedure TestOptCompoundAssign_ExternalClass;
    procedure TestOptCompoundAssign_RangeCheck;
    procedure TestOptCompoundAssign_Off;

    // Whole Program Optimization - omit not used elements
    procedure TestWPO_OmitLocalVar;
    procedure TestWPO_OmitLocalProc;
    procedure TestWPO_OmitLocalProcForward;
    procedure TestWPO_OmitProcLocalVar;
    procedure TestWPO_OmitProcLocalConst;
    procedure TestWPO_OmitProcLocalType;
    procedure TestWPO_OmitProcLocalProc;
    procedure TestWPO_OmitProcLocalForwardProc;
    procedure TestWPO_OmitRecordMember;
    procedure TestWPO_OmitNotUsedTObject;
    procedure TestWPO_TObject;
    procedure TestWPO_Class_Property;
    procedure TestWPO_Class_PropertyPath;
    procedure TestWPO_Class_OmitField;
    procedure TestWPO_Class_OmitMethod;
    procedure TestWPO_Class_OmitClassMethod;
    procedure TestWPO_Class_OmitPropertyGetter1;
    procedure TestWPO_Class_OmitPropertyGetter2;
    procedure TestWPO_Class_OmitPropertySetter1;
    procedure TestWPO_Class_OmitPropertySetter2;
    procedure TestWPO_Class_KeepNewInstance;
    procedure TestWPO_CallInherited;
    procedure TestWPO_UseUnit;
    procedure TestWPO_OmitConstants;
    procedure TestWPO_RangeErrorConstructor;
    procedure TestWPO_InvalidCastConstructor_As;
    procedure TestWPO_InvalidCastConstructor_ObjectChecks;
    procedure TestWPO_InvalidCastConstructor_Asm;
    procedure TestWPO_InvalidCastConstructor_NotUsed;
    procedure TestWPO_IntOverflowConstructor;
    procedure TestWPO_IntOverflowConstructor_Section;
    procedure TestWPO_IntOverflowConstructor_NotUsed;
    procedure TestWPO_ArrayOfConst_Use;
    procedure TestWPO_ArrayOfConst_NotUsed;
    procedure TestWPO_Class_PropertyInOtherUnit;
    procedure TestWPO_ProgramPublicDeclaration;
    procedure TestWPO_ConstructorDefaultValueConst;
    procedure TestWPO_RTTI_PublishedField;
    procedure TestWPO_RTTI_TypeInfo;
    procedure TestWPO_RTTI_PrivateField;
  end;

implementation

{ TCustomTestOptimizations }

function TCustomTestOptimizations.OnConverterIsElementUsed(Sender: TObject;
  El: TPasElement): boolean;
var
  A: TPas2JSAnalyzer;
begin
  if WholeProgramOptimization then
    A:=AnalyzerProgram
  else if Sender=Converter then
    A:=AnalyzerModule
  else
    begin
    {$IF defined(VerbosePas2JS) or defined(VerbosePasAnalyzer)}
    writeln('TCustomTestOptimizations.OnConverterIsElementUsed El=',GetObjName(El),' WPO=',WholeProgramOptimization,' Sender=',GetObjName(Sender));
    {$ENDIF}
    Fail('converting other unit without WPO');
    end;
  Result:=A.IsUsed(El);
  {$IF defined(VerbosePas2JS) or defined(VerbosePasAnalyzer)}
  writeln('TCustomTestOptimizations.OnConverterIsElementUsed El=',GetObjName(El),' WPO=',WholeProgramOptimization,' Result=',Result);
  {$ENDIF}
end;

function TCustomTestOptimizations.OnConverterIsNameUsed(Sender: TObject;
  El: TPasElement; const JSName: string): boolean;
begin
  if WholeProgramOptimization then
    Result:=AnalyzerProgram.IsNameUsed(El,JSName)
  else
    Result:=AnalyzerModule.IsNameUsed(El,JSName);
  if Sender=nil then ;
end;

function TCustomTestOptimizations.OnConverterIsTypeInfoUsed(Sender: TObject;
  El: TPasElement): boolean;
var
  A: TPas2JSAnalyzer;
begin
  if WholeProgramOptimization then
    A:=AnalyzerProgram
  else if Sender=Converter then
    A:=AnalyzerModule
  else
    begin
    {$IF defined(VerbosePas2JS) or defined(VerbosePasAnalyzer)}
    writeln('TCustomTestOptimizations.OnConverterIsTypeInfoUsed El=',GetObjName(El),' WPO=',WholeProgramOptimization,' Sender=',GetObjName(Sender));
    {$ENDIF}
    Fail('converting other unit without WPO');
    end;
  Result:=A.IsTypeInfoUsed(El);
  {$IF defined(VerbosePas2JS) or defined(VerbosePasAnalyzer)}
  writeln('TCustomTestOptimizations.OnConverterIsTypeInfoUsed El=',GetObjName(El),' WPO=',WholeProgramOptimization,' Result=',Result);
  {$ENDIF}
end;

procedure TCustomTestOptimizations.SetUp;
begin
  inherited SetUp;
  FWholeProgramOptimization:=false;
  FAnalyzerModule:=TPas2JSAnalyzer.Create;
  FAnalyzerModule.Resolver:=ResolverEngine;
  FAnalyzerProgram:=TPas2JSAnalyzer.Create;
  FAnalyzerProgram.Resolver:=ResolverEngine;
end;

procedure TCustomTestOptimizations.TearDown;
begin
  FreeAndNil(FAnalyzerProgram);
  FreeAndNil(FAnalyzerModule);
  inherited TearDown;
end;

procedure TCustomTestOptimizations.ParseModule;
begin
  inherited ParseModule;
  {$IF defined(VerbosePas2JS) or defined(VerbosePasAnalyzer)}
  writeln('TCustomTestOptimizations.ParseModule START');
  {$ENDIF}
  AnalyzerModule.AnalyzeModule(Module);
  {$IF defined(VerbosePas2JS) or defined(VerbosePasAnalyzer)}
  writeln('TCustomTestOptimizations.ParseModule END');
  {$ENDIF}
end;

procedure TCustomTestOptimizations.ParseProgram;
begin
  WholeProgramOptimization:=true;
  inherited ParseProgram;
  {$IF defined(VerbosePas2JS) or defined(VerbosePasAnalyzer)}
  writeln('TCustomTestOptimizations.ParseProgram START');
  {$ENDIF}
  AnalyzerProgram.AnalyzeWholeProgram(Module as TPasProgram);
  {$IF defined(VerbosePas2JS) or defined(VerbosePasAnalyzer)}
  writeln('TCustomTestOptimizations.ParseProgram START');
  {$ENDIF}
end;

function TCustomTestOptimizations.CreateConverter: TPasToJSConverter;
begin
  Result:=inherited CreateConverter;
  Result.OnIsElementUsed:=@OnConverterIsElementUsed;
  Result.OnIsNameUsed:=@OnConverterIsNameUsed;
  Result.OnIsTypeInfoUsed:=@OnConverterIsTypeInfoUsed;
end;

{ TTestOptimizations }

procedure TTestOptimizations.TestOptShortRefGlobals_Program;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TColor = (red,green,blue);',
    '  TColors = set of TColor;',
    'const',
    '  cRedBlue = [red,blue];',
    'type',
    '  TBird = class',
    '  public',
    '    class var c: word;',
    '    class function Run(w: word): word; virtual; abstract;',
    '  end;',
    '  TRec = record',
    '    x: word;',
    '  end;',
    'var b: TBird;',
    '']),
  LinesToStr([
    '']));

  StartProgram(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'uses unita;',
  'type',
  '  TEagle = class(TBird)',
  '    class function Run(w: word = 5): word; override;',
  '  end;',
  'class function TEagle.Run(w: word): word;',
  'begin',
  'end;',
  'var',
  '  e: TEagle;',
  '  r: TRec;',
  '  c: TColors;',
  'begin',
  '  e:=TEagle.Create;',
  '  b:=TBird.Create;',
  '  e.c:=e.c+1;',
  '  r.x:=TBird.c;',
  '  r.x:=b.c;',
  '  r.x:=e.Run;',
  '  r.x:=e.Run();',
  '  r.x:=e.Run(4);',
  '  c:=cRedBlue;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShortRefGlobals_Program',
    LinesToStr([
    'var $lt = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'var $lt2 = $lm.TRec;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Run = function (w) {',
    '    var Result = 0;',
    '    return Result;',
    '  };',
    '});',
    'this.e = null;',
    'this.r = $lt2.$new();',
    'this.c = {};',
    '']),
    LinesToStr([
    '$mod.e = $lt.$create("Create");',
    '$lm.b = $lt1.$create("Create");',
    '$lt1.c = $mod.e.c + 1;',
    '$mod.r.x = $lt1.c;',
    '$mod.r.x = $lm.b.c;',
    '$mod.r.x = $mod.e.$class.Run(5);',
    '$mod.r.x = $mod.e.$class.Run(5);',
    '$mod.r.x = $mod.e.$class.Run(4);',
    '$mod.c = rtl.refSet($lm.cRedBlue);',
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_Unit_FromIntfImpl_ToIntfImpl;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TBird = class',
    '  public Speed: word;',
    '  end;',
    '  TRecA = record',
    '    x: word;',
    '  end;',
    'var Bird: TBird;',
    '']),
  LinesToStr([
    '']));
  AddModuleWithIntfImplSrc('UnitB.pas',
  LinesToStr([
    'type',
    '  TAnt = class',
    '  public Size: word;',
    '  end;',
    '  TRecB = record',
    '    y: word;',
    '  end;',
    '  TBear = class',
    '  end;',
    '  TFrog = class',
    '  end;',
    'var Ant: TAnt;',
    '']),
  LinesToStr([
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TEagle = class(TBird)', // intf-JS to intf-uses
  '    procedure Fly;',
  '  end;',
  'implementation',
  'uses unitb;',
  'type',
  '  TRedAnt = class(TAnt)', // impl-JS to impl-uses
  '    procedure Run;',
  '  end;',
  'procedure TEagle.Fly;',
  'begin',
  '  TRedAnt.Create;', // intf-JS to impl-JS
  '  TAnt.Create;', // intf-JS to impl-uses
  '  TBird.Create;', // intf-JS to intf-uses
  '  TEagle.Create;', // intf-JS to intf-JS
  'end;',
  'procedure TRedAnt.Run;',
  'begin',
  '  TRedAnt.Create;', // impl-JS to impl-JS
  '  TAnt.Create;', // impl-JS to impl-uses
  '  TBird.Create;', // impl-JS to intf-uses
  '  TEagle.Create;', // impl-JS to intf-JS
  '  TBear.Create', // only in impl-JS to impl-uses
  'end;',
  'var',
  '  RedAnt: TRedAnt;',
  '  Ant: TAnt;',
  '  Bird: TBird;',
  '  Eagle: TEagle;',
  'initialization',
  '  RedAnt:=TRedAnt.Create;', // init to impl-JS
  '  Ant:=TAnt.Create;', // init to impl-uses
  '  Bird:=TBird.Create;', // init to intf-uses
  '  Eagle:=TEagle.Create;', // init to intf-JS
  '  TFrog.Create;', // only in init to impl-uses
  '  Eagle.Fly;',
  '  RedAnt.Run;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_Unit_FromIntfImpl_ToIntfImpl',
    LinesToStr([
    'var $impl = $mod.$impl;',
    'var $lt = null;',
    'var $lt1 = null;',
    'var $lm = pas.UnitA;',
    'var $lt2 = $lm.TBird;',
    'var $lm1 = null;',
    'var $lt3 = null;',
    'var $lt4 = null;',
    'var $lt5 = null;',
    'rtl.createClass(this, "TEagle", $lt2, function () {',
    '  $lt = this;',
    '  this.Fly = function () {',
    '    $lt1.$create("Create");',
    '    $lt3.$create("Create");',
    '    $lt2.$create("Create");',
    '    $lt.$create("Create");',
    '  };',
    '});',
    '']),
    LinesToStr([
    '$impl.RedAnt = $lt1.$create("Create");',
    '$impl.Ant = $lt3.$create("Create");',
    '$impl.Bird = $lt2.$create("Create");',
    '$impl.Eagle = $lt.$create("Create");',
    '$lt5.$create("Create");',
    '$impl.Eagle.Fly();',
    '$impl.RedAnt.Run();',
    '']),
    LinesToStr([
    '$lm1 = pas.UnitB;',
    '$lt3 = $lm1.TAnt;',
    '$lt4 = $lm1.TBear;',
    '$lt5 = $lm1.TFrog;',
    'rtl.createClass($impl, "TRedAnt", $lt3, function () {',
    '  $lt1 = this;',
    '  this.Run = function () {',
    '    $lt1.$create("Create");',
    '    $lt3.$create("Create");',
    '    $lt2.$create("Create");',
    '    $lt.$create("Create");',
    '    $lt4.$create("Create");',
    '  };',
    '});',
    '$impl.RedAnt = null;',
    '$impl.Ant = null;',
    '$impl.Bird = null;',
    '$impl.Eagle = null;',
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_Enums;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TColor = (red,green,blue);',
    '',
    '']),
  LinesToStr([
    '']));
  AddModuleWithIntfImplSrc('UnitB.pas',
  LinesToStr([
    'type',
    '  TSize = (small,big);',
    '',
    '']),
  LinesToStr([
    '']));
  StartUnit(true,[supWriteln]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'const',
  '  ColorRed = TColor.Red;',
  'procedure Fly;',
  'implementation',
  'uses unitb;',
  'const',
  '  SizeSmall = TSize.Small;',
  'procedure Fly;',
  'begin',
  '  writeln(ColorRed);',
  '  writeln(TColor.Blue);',
  '  writeln(SizeSmall);',
  '  writeln(TSize.Big);',
  '  writeln(unitb.TSize.Big);',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_Enums',
    LinesToStr([
    'var $impl = $mod.$impl;',
    'var $lm = pas.UnitA;',
    'var $lt = $lm.TColor;',
    'var $lt1 = $lt.red;',
    'var $lt2 = $lt.blue;',
    'var $lm1 = null;',
    'var $lt3 = null;',
    'var $lt4 = null;',
    'var $lt5 = null;',
    'this.ColorRed = $lt1;',
    'this.Fly = function () {',
    '  console.log($lt1);',
    '  console.log($lt2);',
    '  console.log($lt4);',
    '  console.log($lt5);',
    '  console.log($lt5);',
    '};',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '$lm1 = pas.UnitB;',
    '$lt3 = $lm1.TSize;',
    '$lt4 = $lt3.small;',
    '$lt5 = $lt3.big;',
    '$impl.SizeSmall = $lt4;',
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_Property;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TBird = class',
    '    FWing: TObject;',
    '    class var FLeg: TObject;',
    '  public',
    '    property Wing: TObject read FWing write FWing;',
    '    class property Leg: TObject read FLeg write FLeg;',
    '  end;',
    '']),
  LinesToStr([
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TEagle = class(TBird)', // intf-JS to intf-uses
  '    procedure Fly(o: TObject);',
  '  end;',
  'implementation',
  'procedure TEagle.Fly(o: TObject);',
  'begin',
  '  Fly(Wing);',
  '  Fly(Leg);',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_Property',
    LinesToStr([
    'var $lt = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Fly = function (o) {',
    '    this.Fly(this.FWing);',
    '    this.Fly(this.FLeg);',
    '  };',
    '});',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_ExternalAbstract;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TBird = class',
    '    generic function FlyExt<T>(a: word = 103): T; external name ''Flying'';',
    '    class procedure JumpVirtual(a: word = 104); virtual; abstract;',
    '    class procedure RunStaticExt(a: word = 105); static; external name ''Running'';',
    '  end;',
    'procedure SayExt(a: word = 106); external name ''Saying'';',
    '']),
  LinesToStr([
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TEagle = class(TBird)',
  '    procedure Test;',
  '  end;',
  'implementation',
  'procedure TEagle.Test;',
  'begin',
  '  specialize FlyExt<Word>;',
  '  specialize FlyExt<Word>(1);',
  '  specialize JumpVirtual;',
  '  specialize JumpVirtual(2);',
  '  specialize RunStaticExt;',
  '  specialize RunStaticExt(3);',
  '  specialize SayExt;',
  '  specialize SayExt(4);',
  '  Self.specialize FlyExt<Word>;',
  '  Self.specialize FlyExt<Word>(11);',
  '  Self.specialize JumpVirtual;',
  '  Self.specialize JumpVirtual(12);',
  '  Self.specialize RunStaticExt;',
  '  Self.specialize RunStaticExt(13);',
  '  with Self do begin',
  '    specialize FlyExt<Word>;',
  '    specialize FlyExt<Word>(21);',
  '    specialize JumpVirtual;',
  '    specialize JumpVirtual(22);',
  '    specialize RunStaticExt;',
  '    specialize RunStaticExt(23);',
  '  end;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_ExternalAbstract',
    LinesToStr([
    'var $lt = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Test = function () {',
    '    this.Flying(103);',
    '    this.Flying(1);',
    '    this.$class.JumpVirtual(104);',
    '    this.$class.JumpVirtual(2);',
    '    this.Running(105);',
    '    this.Running(3);',
    '    Saying(106);',
    '    Saying(4);',
    '    this.Flying(103);',
    '    this.Flying(11);',
    '    this.$class.JumpVirtual(104);',
    '    this.$class.JumpVirtual(12);',
    '    this.Running(105);',
    '    this.Running(13);',
    '    this.Flying(103);',
    '    this.Flying(21);',
    '    this.$class.JumpVirtual(104);',
    '    this.$class.JumpVirtual(22);',
    '    this.Running(105);',
    '    this.Running(23);',
    '  };',
    '});',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_Class;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TBird = class',
    '  end;',
    '']),
  LinesToStr([
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TEagle = class(TBird)',
  '    Size: TBird;',
  '    class var Color: TBird;',
  '    procedure Fly;',
  '    class procedure Run;',
  '  end;',
  'implementation',
  'procedure TEagle.Fly;',
  'begin',
  '  Size:=Size;',
  '  Self.Size:=Self.Size;',
  '  Color:=Color;',
  '  Self.Color:=Self.Color;',
  'end;',
  'class procedure TEagle.Run;',
  'begin',
  '  Color:=Color;',
  '  Self.Color:=Self.Color;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_Class',
    LinesToStr([
    'var $lt = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Color = null;',
    '  this.$init = function () {',
    '    $lt1.$init.call(this);',
    '    this.Size = null;',
    '  };',
    '  this.$final = function () {',
    '    this.Size = undefined;',
    '    $lt1.$final.call(this);',
    '  };',
    '  this.Fly = function () {',
    '    this.Size = this.Size;',
    '    this.Size = this.Size;',
    '    $lt.Color = this.Color;',
    '    $lt.Color = this.Color;',
    '  };',
    '  this.Run = function () {',
    '    $lt.Color = this.Color;',
    '    $lt.Color = this.Color;',
    '  };',
    '});',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_NestedClass;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShortRefGlobals}',
  'type',
  '  TObject = class',
  '    constructor Create;',
  '  end;',
  '  TBird = class',
  '  public type',
  '    TLeg = class',
  '    public type',
  '      TToe = class',
  '      end;',
  '    public',
  '      class function Run: TObject;',
  '    end;',
  '  end;',
  'constructor TObject.Create;',
  'begin',
  'end;',
  'class function TBird.TLeg.Run: TObject;',
  'begin',
  'end;',
  'var',
  '  o: TObject;',
  'begin',
  '  o:=TBird.TLeg.Create;',
  '  o:=TBird.TLeg.TToe.Create;',
  '  o:=TBird.TLeg.Run;',
  '  o:=TBird.TLeg(o);',
  '  if o is TBird.TLeg.TToe then ;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShortRefGlobals_NestedClass',
    LinesToStr([
    'var $lt = null;',
    'var $lt1 = null;',
    'var $lt2 = null;',
    'var $lt3 = null;',
    'rtl.createClass(this, "TObject", null, function () {',
    '  $lt = this;',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.Create = function () {',
    '    return this;',
    '  };',
    '});',
    'rtl.createClass(this, "TBird", $lt, function () {',
    '  $lt1 = this;',
    '  rtl.createClass(this, "TLeg", $lt, function () {',
    '    $lt2 = this;',
    '    rtl.createClass(this, "TToe", $lt, function () {',
    '      $lt3 = this;',
    '    }, "TBird.TLeg.TToe");',
    '    this.Run = function () {',
    '      var Result = null;',
    '      return Result;',
    '    };',
    '  }, "TBird.TLeg");',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o = $lt2.$create("Create");',
    '$mod.o = $lt3.$create("Create");',
    '$mod.o = $lt2.Run();',
    '$mod.o = $mod.o;',
    'if ($lt3.isPrototypeOf($mod.o)) ;',
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_GenericFunction;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'generic function Run<T>(a: T): T;',
    '']),
  LinesToStr([
    'generic function Run<T>(a: T): T;',
    'begin',
    'end;',
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TEagle = class',
  '  end;',
  'procedure Fly;',
  'implementation',
  'procedure Fly;',
  'begin',
  '  specialize Run<TEagle>(nil);',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_GenericFunction',
    LinesToStr([
    'var $lt = null;',
    'var $lm = pas.system;',
    'var $lt1 = $lm.TObject;',
    'var $lm1 = pas.UnitA;',
    'var $lp = $lm1.Run$G1;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '});',
    'this.Fly = function () {',
    '  $lp(null);',
    '};',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_GenericMethod_Call;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TBird = class',
    '    generic function Fly<T>(a: word = 13): T;',
    '    generic class function Jump<T>(b: word = 14): T;',
    '  end;',
    '']),
  LinesToStr([
    'generic function TBird.Fly<T>(a: word): T;',
    'begin',
    'end;',
    'generic class function TBird.Jump<T>(b: word): T;',
    'begin',
    'end;',
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TEagle = class(TBird)',
  '    procedure Test;',
  '    generic function Run<T>(c: word = 25): T;',
  '    generic class function Sing<T>(d: word = 26): T;',
  '  end;',
  'implementation',
  'procedure TEagle.Test;',
  'begin',
  '  specialize Run<Word>;',
  '  specialize Run<Word>(1);',
  '  specialize Sing<Word>;',
  '  specialize Sing<Word>(2);',
  '  specialize Fly<Word>;',
  '  specialize Fly<Word>(3);',
  '  specialize Jump<Word>;',
  '  specialize Jump<Word>(4);',
  '  Self.specialize Fly<Word>;',
  '  Self.specialize Fly<Word>(5);',
  '  Self.specialize Jump<Word>;',
  '  Self.specialize Jump<Word>(6);',
  '  with Self do begin',
  '    specialize Fly<Word>;',
  '    specialize Fly<Word>(7);',
  '    specialize Jump<Word>;',
  '    specialize Jump<Word>(8);',
  '  end;',
  'end;',
  'generic function TEagle.Run<T>(c: word): T;',
  'begin',
  '  specialize Fly<T>;',
  '  specialize Fly<T>(7);',
  'end;',
  'generic class function TEagle.Sing<T>(d: word): T;',
  'begin',
  '  specialize Jump<T>;',
  '  specialize Jump<T>(8);',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_GenericMethod_Call',
    LinesToStr([
    'var $lt = null;',
    'var $lp = null;',
    'var $lp1 = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'var $lp2 = $lt1.Fly$G1;',
    'var $lp3 = $lt1.Jump$G1;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Test = function () {',
    '    $lp.apply(this, 25);',
    '    $lp.apply(this, 1);',
    '    $lp1.apply(this.$class, 26);',
    '    $lp1.apply(this.$class, 2);',
    '    $lp2.apply(this, 13);',
    '    $lp2.apply(this, 3);',
    '    $lp3.apply(this.$class, 14);',
    '    $lp3.apply(this.$class, 4);',
    '    $lp2.apply(this, 13);',
    '    $lp2.apply(this, 5);',
    '    $lp3.apply(this.$class, 14);',
    '    $lp3.apply(this, 6);',
    '    $lp2.apply(this, 13);',
    '    $lp2.apply(this, 7);',
    '    $lp3.apply(this.$class, 14);',
    '    $lp3.apply(this.$class, 8);',
    '  };',
    '  this.Run$G1 = $lp = function (c) {',
    '    var Result = 0;',
    '    $lp2.apply(this, 13);',
    '    $lp2.apply(this, 7);',
    '    return Result;',
    '  };',
    '  this.Sing$G1 = $lp1 = function (d) {',
    '    var Result = 0;',
    '    $lp3.apply(this, 14);',
    '    $lp3.apply(this, 8);',
    '    return Result;',
    '  };',
    '});',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_GenericStaticMethod_Call;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TBird = class',
    '    generic class function Fly<T>(a: word = 13): T; static;',
    '    class function Say(a: word = 13): word; static;',
    '  end;',
    '']),
  LinesToStr([
    'generic class function TBird.Fly<T>(a: word): T;',
    'begin',
    'end;',
    'class function TBird.Say(a: word): word;',
    'begin',
    'end;',
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TEagle = class(TBird)',
  '    procedure Test;',
  '    generic class function Run<T>(c: word = 25): T; static;',
  '    class function Lay(c: word = 25): word; static;',
  '  end;',
  'implementation',
  'procedure TEagle.Test;',
  'begin',
  '  specialize Fly<Word>;',
  '  specialize Fly<Word>(31);',
  '  Say;',
  '  Say(32);',
  '  specialize Run<Word>;',
  '  specialize Run<Word>(33);',
  '  Lay;',
  '  Lay(34);',
  '  self.specialize Fly<Word>;',
  '  self.specialize Fly<Word>(41);',
  '  self.Say;',
  '  self.Say(42);',
  '  self.specialize Run<Word>;',
  '  self.specialize Run<Word>(43);',
  '  with Self do begin',
  '    specialize Fly<Word>;',
  '    specialize Fly<Word>(51);',
  '    Say;',
  '    Say(52);',
  '    specialize Run<Word>;',
  '    specialize Run<Word>(53);',
  '  end;',
  'end;',
  'generic class function TEagle.Run<T>(c: word): T;',
  'begin',
  'end;',
  'class function TEagle.Lay(c: word): word;',
  'begin',
  '  TEagle.specialize Fly<Word>;',
  '  TEagle.specialize Fly<Word>(61);',
  '  TEagle.Say;',
  '  TEagle.Say(62);',
  '  TEagle.specialize Run<Word>;',
  '  specialize Run<Word>(63);',
  '  Lay;',
  '  Lay(64);',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_GenericStaticMethod_Call',
    LinesToStr([
    'var $lt = null;',
    'var $lp = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'var $lp1 = $lt1.Fly$G1;',
    'var $lp2 = $lt1.Say;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Test = function () {',
    '    $lp1(13);',
    '    $lp1(31);',
    '    $lp2(13);',
    '    $lp2(32);',
    '    $lp(25);',
    '    $lp(33);',
    '    $lt.Lay(25);',
    '    $lt.Lay(34);',
    '    $lp1(13);',
    '    $lp1(41);',
    '    $lp2(13);',
    '    $lp2(42);',
    '    $lp(25);',
    '    $lp(43);',
    '    $lp1(13);',
    '    $lp1(51);',
    '    $lp2(13);',
    '    $lp2(52);',
    '    $lp(25);',
    '    $lp(53);',
    '  };',
    '  this.Lay = function (c) {',
    '    var Result = 0;',
    '    $lp1(13);',
    '    $lp1(61);',
    '    $lp2(13);',
    '    $lp2(62);',
    '    $lp(25);',
    '    $lp(63);',
    '    $lt.Lay(25);',
    '    $lt.Lay(64);',
    '    return Result;',
    '  };',
    '  this.Run$G1 = $lp = function (c) {',
    '    var Result = 0;',
    '    return Result;',
    '  };',
    '});',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_GenericClassHelperMethod;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TBird = class',
    '  end;',
    '  TBirdHelper = class helper for TBird',
    '    generic function Fly<T>(a: word = 13): T;',
    '    generic class function Say<T>(a: word = 13): T;',
    '  end;',
    '']),
  LinesToStr([
    'generic function TBirdHelper.Fly<T>(a: word): T;',
    'begin',
    'end;',
    'generic class function TBirdHelper.Say<T>(a: word): T;',
    'begin',
    'end;',
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TEagle = class(TBird)',
  '    procedure Test;',
  '    class procedure Lay;',
  '  end;',
  'implementation',
  'procedure TEagle.Test;',
  'begin',
  '  specialize Fly<Word>;',
  '  specialize Fly<Word>(31);',
  '  specialize Say<word>;',
  '  specialize Say<Word>(32);',
  '  self.specialize Fly<Word>;',
  '  self.specialize Fly<Word>(41);',
  '  self.specialize Say<Word>;',
  '  self.specialize Say<Word>(42);',
  '  with Self do begin',
  '    specialize Fly<Word>;',
  '    specialize Fly<Word>(51);',
  '    specialize Say<Word>;',
  '    specialize Say<Word>(52);',
  '  end;',
  'end;',
  'class procedure TEagle.Lay;',
  'begin',
  '  specialize Say<Word>;',
  '  specialize Say<Word>(32);',
  '  self.specialize Say<Word>;',
  '  self.specialize Say<Word>(42);',
  '  with Self do begin',
  '    specialize Say<Word>;',
  '    specialize Say<Word>(52);',
  '  end;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_GenericClassHelperMethod',
    LinesToStr([
    'var $lt = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'var $lt2 = $lm.TBirdHelper;',
    'var $lp = $lt2.Fly$G1;',
    'var $lp1 = $lt2.Say$G1;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Test = function () {',
    '    $lp.call(this, 13);',
    '    $lp.call(this, 31);',
    '    $lp1.call(this.$class, 13);',
    '    $lp1.call(this.$class, 32);',
    '    $lp.call(this, 13);',
    '    $lp.call(this, 41);',
    '    $lp1.call(this.$class, 13);',
    '    $lp1.call(this.$class, 42);',
    '    $lp.call(this, 13);',
    '    $lp.call(this, 51);',
    '    $lp1.call(this.$class, 13);',
    '    $lp1.call(this.$class, 52);',
    '  };',
    '  this.Lay = function () {',
    '    $lp1.call(this, 13);',
    '    $lp1.call(this, 32);',
    '    $lp1.call(this, 13);',
    '    $lp1.call(this, 42);',
    '    $lp1.call(this, 13);',
    '    $lp1.call(this, 52);',
    '  };',
    '});',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_GenericMethod_ProcVar;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    '{$mode delphi}',
    'type',
    '  TBird = class',
    '    function Fly<T>(a: word = 13): T;',
    '    class function Jump<T>(b: word = 14): T;',
    '  end;',
    '']),
  LinesToStr([
    'function TBird.Fly<T>(a: word): T;',
    'begin',
    'end;',
    'class function TBird.Jump<T>(b: word): T;',
    'begin',
    'end;',
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$mode delphi}',
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TFunc<T> = function(a: word): T of object;',
  '  TEagle = class(TBird)',
  '    procedure Test;',
  '    function Run<T>(c: word = 25): T;',
  '    class function Sing<T>(d: word = 26): T;',
  '  end;',
  'implementation',
  'procedure TEagle.Test;',
  'var f: TFunc<word>;',
  'begin',
  '  f:=@Run<Word>;',
  '  f:=@Sing<Word>;',
  '  f:=@Fly<Word>;',
  '  f:=@Jump<Word>;',
  '  f:=@Self.Fly<Word>;',
  '  f:=@Self.Jump<Word>;',
  '  with Self do begin',
  '    f:=@Fly<Word>;',
  '    f:=@Jump<Word>;',
  '  end;',
  'end;',
  'function TEagle.Run<T>(c: word): T;',
  'begin',
  'end;',
  'class function TEagle.Sing<T>(d: word): T;',
  'var f: TFunc<T>;',
  'begin',
  '  f:=@Jump<T>;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_GenericMethod_ProcVar',
    LinesToStr([
    'var $lt = null;',
    'var $lp = null;',
    'var $lp1 = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'var $lp2 = $lt1.Fly$G1;',
    'var $lp3 = $lt1.Jump$G1;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Test = function () {',
    '    var f = null;',
    '    f = rtl.createCallback(this, $lp);',
    '    f = rtl.createCallback(this.$class, $lp1);',
    '    f = rtl.createCallback(this, $lp2);',
    '    f = rtl.createCallback(this.$class, $lp3);',
    '    f = rtl.createCallback(this, $lp2);',
    '    f = rtl.createCallback(this.$class, $lp3);',
    '    f = rtl.createCallback(this, $lp2);',
    '    f = rtl.createCallback(this.$class, $lp3);',
    '  };',
    '  this.Run$G1 = $lp = function (c) {',
    '    var Result = 0;',
    '    return Result;',
    '  };',
    '  this.Sing$G1 = $lp1 = function (d) {',
    '    var Result = 0;',
    '    var f = null;',
    '    f = rtl.createCallback(this, $lp3);',
    '    return Result;',
    '  };',
    '});',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_GenericStaticMethod_ProcVar;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'type',
    '  TBird = class',
    '    generic class function Fly<T>(a: word = 13): T; static;',
    '    class function Say(a: word = 13): word; static;',
    '  end;',
    '']),
  LinesToStr([
    'generic class function TBird.Fly<T>(a: word): T;',
    'begin',
    'end;',
    'class function TBird.Say(a: word): word;',
    'begin',
    'end;',
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'uses unita;',
  'type',
  '  TFunc = function(a: word): word;',
  '  TEagle = class(TBird)',
  '    procedure Test;',
  '    generic class function Run<T>(c: word = 25): T; static;',
  '    class function Lay(c: word = 25): word; static;',
  '  end;',
  'implementation',
  'procedure TEagle.Test;',
  'var f: TFunc;',
  'begin',
  '  F:=@specialize Fly<Word>;',
  '  F:=@Say;',
  '  F:=@specialize Run<Word>;',
  '  F:=@Lay;',
  '  F:=@self.specialize Fly<Word>;',
  '  F:=@self.Say;',
  '  F:=@self.specialize Run<Word>;',
  '  with Self do begin',
  '    F:=@specialize Fly<Word>;',
  '    F:=@Say;',
  '    F:=@specialize Run<Word>;',
  '  end;',
  'end;',
  'generic class function TEagle.Run<T>(c: word): T;',
  'begin',
  'end;',
  'class function TEagle.Lay(c: word): word;',
  'var f: TFunc;',
  'begin',
  '  f:=@TEagle.specialize Fly<Word>;',
  '  f:=@TEagle.Say;',
  '  f:=@TEagle.specialize Run<Word>;',
  '  f:=@Lay;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_GenericStaticMethod_ProcVar',
    LinesToStr([
    'var $lt = null;',
    'var $lp = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'var $lp1 = $lt1.Fly$G1;',
    'var $lp2 = $lt1.Say;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Test = function () {',
    '    var f = null;',
    '    f = $lp1;',
    '    f = $lp2;',
    '    f = $lp;',
    '    f = $lt.Lay;',
    '    f = $lp1;',
    '    f = $lp2;',
    '    f = $lp;',
    '    f = $lp1;',
    '    f = $lp2;',
    '    f = $lp;',
    '  };',
    '  this.Lay = function (c) {',
    '    var Result = 0;',
    '    var f = null;',
    '    f = $lp1;',
    '    f = $lp2;',
    '    f = $lp;',
    '    f = $lt.Lay;',
    '    return Result;',
    '  };',
    '  this.Run$G1 = $lp = function (c) {',
    '    var Result = 0;',
    '    return Result;',
    '  };',
    '});',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_SameUnit_EnumType;
begin
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'type',
  '  TBird = class',
  '  type',
  '    TFlag = (big,small);',
  '    procedure Fly;',
  '  end;',
  '  TEnum = (red,blue);',
  'var',
  '  e: TEnum;',
  '  f: TBird.TFlag;',
  'procedure Run;',
  'implementation',
  'procedure TBird.Fly;',
  'begin',
  '  e:=blue;',
  '  f:=small;',
  'end;',
  'procedure Run;',
  'type TSub = (left,right);',
  'var s: TSub;',
  'begin',
  '  e:=red;',
  '  s:=right;',
  '  f:=big;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_SameUnit_EnumType',
    LinesToStr([
    'var $lt = null;',
    'var $lt1 = null;',
    'var $lt2 = null;',
    'var $lm = pas.system;',
    'var $lt3 = $lm.TObject;',
    'rtl.createClass(this, "TBird", $lt3, function () {',
    '  $lt = this;',
    '  $lt1 = this.TFlag = {',
    '    "0": "big",',
    '    big: 0,',
    '    "1": "small",',
    '    small: 1',
    '  };',
    '  this.Fly = function () {',
    '    $mod.e = $lt2.blue;',
    '    $mod.f = $lt1.small;',
    '  };',
    '});',
    '$lt2 = this.TEnum = {',
    '  "0": "red",',
    '  red: 0,',
    '  "1": "blue",',
    '  blue: 1',
    '};',
    'this.e = 0;',
    'this.f = 0;',
    'var TSub = {',
    '  "0": "left",',
    '  left: 0,',
    '  "1": "right",',
    '  right: 1',
    '};',
    'this.Run = function () {',
    '  var s = 0;',
    '  $mod.e = $lt2.red;',
    '  s = TSub.right;',
    '  $mod.f = $lt1.big;',
    '};',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_SameUnit_ClassType;
begin
  WithTypeInfo:=true;
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'type',
  '  TBird = class;',
  '  TAnt = class',
  '  type',
  '    TLeg = class',
  '    end;',
  '    procedure Run;',
  '  published',
  '    Bird: TBird;',
  '  end;',
  '  TBird = class',
  '    procedure Fly;',
  '  end;',
  'implementation',
  'type',
  '  TFrog = class',
  '  end;',
  'procedure TAnt.Run;',
  'begin',
  '  if typeinfo(TBird)=nil then;',
  '  Bird:=TBird.Create;',
  '  TLeg.Create;',
  '  TFrog.Create;',
  'end;',
  'procedure TBird.Fly;',
  'begin',
  '  if typeinfo(TAnt)=nil then;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_SameUnit_ClassType',
    LinesToStr([
    'var $impl = $mod.$impl;',
    'var $lt = null;',
    'var $lt1 = null;',
    'var $lt2 = null;',
    'var $lt3 = null;',
    'var $lm = pas.system;',
    'var $lt4 = $lm.TObject;',
    'this.$rtti.$Class("TBird");',
    'rtl.createClass(this, "TAnt", $lt4, function () {',
    '  $lt = this;',
    '  rtl.createClass(this, "TLeg", $lt4, function () {',
    '    $lt1 = this;',
    '  }, "TAnt.TLeg");',
    '  this.$init = function () {',
    '    $lt4.$init.call(this);',
    '    this.Bird = null;',
    '  };',
    '  this.$final = function () {',
    '    this.Bird = undefined;',
    '    $lt4.$final.call(this);',
    '  };',
    '  this.Run = function () {',
    '    if ($mod.$rtti["TBird"] === null) ;',
    '    this.Bird = $lt2.$create("Create");',
    '    $lt1.$create("Create");',
    '    $lt3.$create("Create");',
    '  };',
    '  var $r = this.$rtti;',
    '  $r.addField("Bird", $mod.$rtti["TBird"], 4);',
    '});',
    'rtl.createClass(this, "TBird", $lt4, function () {',
    '  $lt2 = this;',
    '  this.Fly = function () {',
    '    if ($mod.$rtti["TAnt"] === null) ;',
    '  };',
    '});',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    'rtl.createClass($impl, "TFrog", $lt4, function () {',
    '  $lt3 = this;',
    '});',
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_SameUnit_RecordType;
begin
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  '{$modeswitch advancedrecords}',
  'interface',
  'type',
  '  TAnt = record',
  '  type',
  '    TLeg = record',
  '      l: word;',
  '    end;',
  '    procedure Run;',
  '    Leg: TLeg;',
  '  end;',
  'implementation',
  'type',
  '  TBird = record',
  '    b: word;',
  '  end;',
  'procedure TAnt.Run;',
  'type',
  '  TFoot = record',
  '    f: word;',
  '  end;',
  'var',
  '  b: TBird;',
  '  l: TLeg;',
  '  a: TAnt;',
  '  f: TFoot;',
  'begin',
  '  b.b:=1;',
  '  l.l:=2;',
  '  a.Leg.l:=3;',
  '  f.f:=4;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_SameUnit_RecordType',
    LinesToStr([
    'var $impl = $mod.$impl;',
    'var $lt = null;',
    'var $lt1 = null;',
    'var $lt2 = null;',
    'rtl.recNewT(this, "TAnt", function () {',
    '  $lt = this;',
    '  rtl.recNewT(this, "TLeg", function () {',
    '    $lt1 = this;',
    '    this.l = 0;',
    '    this.$eq = function (b) {',
    '      return this.l === b.l;',
    '    };',
    '    this.$assign = function (s) {',
    '      this.l = s.l;',
    '      return this;',
    '    };',
    '  });',
    '  this.$new = function () {',
    '    var r = Object.create(this);',
    '    r.Leg = $lt1.$new();',
    '    return r;',
    '  };',
    '  this.$eq = function (b) {',
    '    return this.Leg.$eq(b.Leg);',
    '  };',
    '  this.$assign = function (s) {',
    '    this.Leg.$assign(s.Leg);',
    '    return this;',
    '  };',
    '  var TFoot = rtl.recNewT(null, "", function () {',
    '    this.f = 0;',
    '    this.$eq = function (b) {',
    '      return this.f === b.f;',
    '    };',
    '    this.$assign = function (s) {',
    '      this.f = s.f;',
    '      return this;',
    '    };',
    '  });',
    '  this.Run = function () {',
    '    var b = $lt2.$new();',
    '    var l = $lt1.$new();',
    '    var a = $lt.$new();',
    '    var f = TFoot.$new();',
    '    b.b = 1;',
    '    l.l = 2;',
    '    a.Leg.l = 3;',
    '    f.f = 4;',
    '  };',
    '}, true);',
    '']),
    LinesToStr([
    '']),
    LinesToStr([
    'rtl.recNewT($impl, "TBird", function () {',
    '  $lt2 = this;',
    '  this.b = 0;',
    '  this.$eq = function (b) {',
    '    return this.b === b.b;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.b = s.b;',
    '    return this;',
    '  };',
    '});',
    '']));
end;

procedure TTestOptimizations.TestOptShortRefGlobals_Unit_InitNoImpl;
begin
  AddModuleWithIntfImplSrc('UnitA.pas',
  LinesToStr([
    'var a: word;',
    'procedure Run(w: word);',
    '']),
  LinesToStr([
    'procedure Run(w: word);',
    'begin',
    'end;',
    '']));
  StartUnit(true,[supTObject]);
  Add([
  '{$optimization JSShortRefGlobals}',
  'interface',
  'implementation',
  'uses UnitA;', // empty implementation function
  'begin',
  '  Run(a);',
  '']);
  ConvertUnit;
  CheckSource('TestOptShortRefGlobals_Unit_InitNoImpl',
    LinesToStr([
    'var $impl = $mod.$impl;',
    'var $lm = null;',
    'var $lp = null;',
    '']),
    LinesToStr([
    '$lp($lm.a);',
    '']),
    LinesToStr([
    '$lm = pas.UnitA;',
    '$lp = $lm.Run;',
    '']));
end;

procedure TTestOptimizations.TestObfuscateLocalIdentifiers_Program;
begin
  exit;

  StartProgram(true,[supTObject]);
  Add([
  '{$optimization JSObfuscateLocalIdentifiers}',
  'uses unita;',
  'type',
  '  TEagle = class(TBird)',
  '    class function Run(w: word = 5): word; override;',
  '  end;',
  'class function TEagle.Run(w: word): word;',
  'begin',
  'end;',
  'var',
  '  e: TEagle;',
  '  r: TRec;',
  '  c: TColors;',
  'begin',
  '  e:=TEagle.Create;',
  '  b:=TBird.Create;',
  '  e.c:=e.c+1;',
  '  r.x:=TBird.c;',
  '  r.x:=b.c;',
  '  r.x:=e.Run;',
  '  r.x:=e.Run();',
  '  r.x:=e.Run(4);',
  '  c:=cRedBlue;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShortRefGlobals_Program',
    LinesToStr([
    'var $lt = null;',
    'var $lm = pas.UnitA;',
    'var $lt1 = $lm.TBird;',
    'var $lt2 = $lm.TRec;',
    'rtl.createClass(this, "TEagle", $lt1, function () {',
    '  $lt = this;',
    '  this.Run = function (w) {',
    '    var Result = 0;',
    '    return Result;',
    '  };',
    '});',
    'this.e = null;',
    'this.r = $lt2.$new();',
    'this.c = {};',
    '']),
    LinesToStr([
    '$mod.e = $lt.$create("Create");',
    '$lm.b = $lt1.$create("Create");',
    '$lt1.c = $mod.e.c + 1;',
    '$mod.r.x = $lt1.c;',
    '$mod.r.x = $lm.b.c;',
    '$mod.r.x = $mod.e.$class.Run(5);',
    '$mod.r.x = $mod.e.$class.Run(5);',
    '$mod.r.x = $mod.e.$class.Run(4);',
    '$mod.c = rtl.refSet($lm.cRedBlue);',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_InSingle_Enum;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'type TColor = (red,green,blue);',
  'function GetColor: TColor;',
  'begin',
  '  Result:=blue;',
  'end;',
  'var',
  '  c, d: TColor;',
  '  b: boolean;',
  'begin',
  '  b:=c in [red];',
  '  b:=c in [d];',
  '  b:=green in [c];',
  '  b:=GetColor in [GetColor()];',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_InSingle_Enum',
    LinesToStr([
    'this.TColor = {',
    '  "0": "red",',
    '  red: 0,',
    '  "1": "green",',
    '  green: 1,',
    '  "2": "blue",',
    '  blue: 2',
    '};',
    'this.GetColor = function () {',
    '  var Result = 0;',
    '  Result = $mod.TColor.blue;',
    '  return Result;',
    '};',
    'this.c = 0;',
    'this.d = 0;',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = $mod.c === $mod.TColor.red;',
    '$mod.b = $mod.c === $mod.d;',
    '$mod.b = $mod.TColor.green === $mod.c;',
    '$mod.b = $mod.GetColor() === $mod.GetColor();',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_InSingle_Char;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'var',
  '  c, d: char;',
  '  s: string;',
  '  b: boolean;',
  'begin',
  '  b:=c in [''a''];',
  '  b:=c in [d];',
  '  b:=''x'' in [c];',
  '  b:=s[1] in [''b''];',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_InSingle_Char',
    LinesToStr([
    'this.c = "\x00";',
    'this.d = "\x00";',
    'this.s = "";',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = $mod.c.charCodeAt() === 97;',
    '$mod.b = $mod.c.charCodeAt() === $mod.d.charCodeAt();',
    '$mod.b = 120 === $mod.c.charCodeAt();',
    '$mod.b = $mod.s.charCodeAt(0) === 98;',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_InSingle_Integer;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'var',
  '  i, j: byte;',
  '  b: boolean;',
  'begin',
  '  b:=i in [3];',
  '  b:=i in [j];',
  '  b:=i+1 in [j+2];',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_InSingle_Integer',
    LinesToStr([
    'this.i = 0;',
    'this.j = 0;',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = $mod.i === 3;',
    '$mod.b = $mod.i === $mod.j;',
    '$mod.b = ($mod.i + 1) === ($mod.j + 2);',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_InSingle_Precedence;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'var',
  '  i, j: byte;',
  '  b: boolean;',
  'begin',
  '  b:=not (i in [3]);',
  '  b:=(i in [3]) and (j in [4]);',
  '  b:=(i in [3]) = b;',
  '  if i in [3] then ;',
  '  while i in [3] do ;',
  '  repeat until i in [3];',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_InSingle_Precedence',
    LinesToStr([
    'this.i = 0;',
    'this.j = 0;',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = !($mod.i === 3);',
    '$mod.b = ($mod.i === 3) && ($mod.j === 4);',
    '$mod.b = ($mod.i === 3) === $mod.b;',
    'if ($mod.i === 3) ;',
    'while ($mod.i === 3) {',
    '};',
    'do {',
    '} while (!($mod.i === 3));',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_NotInSingle;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'var',
  '  i, j: byte;',
  '  c: char;',
  '  b: boolean;',
  'begin',
  '  b:=i not in [3];',
  '  b:=i not in [j];',
  '  b:=c not in [''a''];',
  '  b:=not (i not in [3]);',
  '  b:=i not in [1,2];',
  '  if i not in [3] then ;',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_NotInSingle',
    LinesToStr([
    'this.i = 0;',
    'this.j = 0;',
    'this.c = "\x00";',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = $mod.i !== 3;',
    '$mod.b = $mod.i !== $mod.j;',
    '$mod.b = $mod.c.charCodeAt() !== 97;',
    '$mod.b = !($mod.i !== 3);',
    '$mod.b = !($mod.i in rtl.createSet(1, 2));',
    'if ($mod.i !== 3) ;',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_InOther_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'type TBytes = set of byte;',
  'const Three = [3];',
  'var',
  '  i: byte;',
  '  s: TBytes;',
  '  b: boolean;',
  'begin',
  '  b:=i in s;',
  '  b:=i in [1,2];',
  '  b:=i in [1..3];',
  '  b:=i in Three;',
  '  b:=i in (s+[3]);',
  '  s:=[3];',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_InOther_Keep',
    LinesToStr([
    'this.Three = rtl.createSet(3);',
    'this.i = 0;',
    'this.s = {};',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = $mod.i in $mod.s;',
    '$mod.b = $mod.i in rtl.createSet(1, 2);',
    '$mod.b = $mod.i in rtl.createSet(null, 1, 3);',
    '$mod.b = $mod.i in $mod.Three;',
    '$mod.b = $mod.i in rtl.unionSet($mod.s, rtl.createSet(3));',
    '$mod.s = rtl.createSet(3);',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_IntersectSingle_Empty;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'type',
  '  TColor = (red,green,blue);',
  '  TColors = set of TColor;',
  'function GetSet: TColors;',
  'begin',
  'end;',
  'function GetColor: TColor;',
  'begin',
  'end;',
  'var',
  '  c: TColor;',
  '  s, t: TColors;',
  '  b: boolean;',
  'begin',
  '  b:=[c]*s=[];',
  '  b:=[c]*s<>[];',
  '  b:=[red]*s=[];',
  '  b:=[]=[c]*s;',
  '  b:=[]<>[c]*s;',
  '  b:=[c]*(s+t)=[];',
  '  b:=[GetColor]*GetSet<>[];',
  '  b:=not ([c]*s=[]);',
  '  b:=([c]*s<>[]) and ([red]*t=[]);',
  '  if [c]*s<>[] then ;',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_IntersectSingle_Empty',
    LinesToStr([
    'this.TColor = {',
    '  "0": "red",',
    '  red: 0,',
    '  "1": "green",',
    '  green: 1,',
    '  "2": "blue",',
    '  blue: 2',
    '};',
    'this.GetSet = function () {',
    '  var Result = {};',
    '  return Result;',
    '};',
    'this.GetColor = function () {',
    '  var Result = 0;',
    '  return Result;',
    '};',
    'this.c = 0;',
    'this.s = {};',
    'this.t = {};',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = !($mod.c in $mod.s);',
    '$mod.b = $mod.c in $mod.s;',
    '$mod.b = !($mod.TColor.red in $mod.s);',
    '$mod.b = !($mod.c in $mod.s);',
    '$mod.b = $mod.c in $mod.s;',
    '$mod.b = !($mod.c in rtl.unionSet($mod.s, $mod.t));',
    '$mod.b = $mod.GetColor() in $mod.GetSet();',
    '$mod.b = !!($mod.c in $mod.s);',
    '$mod.b = ($mod.c in $mod.s) && !($mod.TColor.red in $mod.t);',
    'if ($mod.c in $mod.s) ;',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_IntersectSingle_Right;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'type',
  '  TColor = (red,green,blue);',
  '  TColors = set of TColor;',
  'function GetSet: TColors;',
  'begin',
  'end;',
  'function GetColor: TColor;',
  'begin',
  'end;',
  'var',
  '  c: TColor;',
  '  s: TColors;',
  '  b: boolean;',
  'begin',
  '  b:=s*[c]=[];',
  '  b:=s*[red]<>[];',
  '  b:=[]=s*[c];',
  '  b:=GetSet*[c]=[];',
  '  b:=s*[GetColor]=[];',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_IntersectSingle_Right',
    LinesToStr([
    'this.TColor = {',
    '  "0": "red",',
    '  red: 0,',
    '  "1": "green",',
    '  green: 1,',
    '  "2": "blue",',
    '  blue: 2',
    '};',
    'this.GetSet = function () {',
    '  var Result = {};',
    '  return Result;',
    '};',
    'this.GetColor = function () {',
    '  var Result = 0;',
    '  return Result;',
    '};',
    'this.c = 0;',
    'this.s = {};',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = !($mod.c in $mod.s);',
    '$mod.b = $mod.TColor.red in $mod.s;',
    '$mod.b = !($mod.c in $mod.s);',
    '$mod.b = rtl.eqSet(rtl.intersectSet($mod.GetSet(), rtl.createSet($mod.c)), {});',
    '$mod.b = rtl.eqSet(rtl.intersectSet($mod.s, rtl.createSet($mod.GetColor())), {});',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_IntersectSingle_CharInt;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'type',
  '  TChars = set of char;',
  '  TBytes = set of byte;',
  'function GetBytes: TBytes;',
  'begin',
  'end;',
  'var',
  '  c: char;',
  '  i: byte;',
  '  cs: TChars;',
  '  bs: TBytes;',
  '  b: boolean;',
  'begin',
  '  b:=[''a'']*cs=[];',
  '  b:=[c]*cs<>[];',
  '  b:=cs*[''a'']<>[];',
  '  b:=[i]*bs=[];',
  '  b:=GetBytes*[3]<>[];',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_IntersectSingle_CharInt',
    LinesToStr([
    'this.GetBytes = function () {',
    '  var Result = {};',
    '  return Result;',
    '};',
    'this.c = "\x00";',
    'this.i = 0;',
    'this.cs = {};',
    'this.bs = {};',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = !(97 in $mod.cs);',
    '$mod.b = $mod.c.charCodeAt() in $mod.cs;',
    '$mod.b = 97 in $mod.cs;',
    '$mod.b = !($mod.i in $mod.bs);',
    '$mod.b = 3 in $mod.GetBytes();',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_IntersectOther_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSetShortcuts}',
  'type',
  '  TColor = (red,green,blue);',
  '  TColors = set of TColor;',
  'var',
  '  c: TColor;',
  '  s, t: TColors;',
  '  b: boolean;',
  'begin',
  '  b:=[red,blue]*s=[];',
  '  b:=[red..blue]*s=[];',
  '  b:=[c]*s=[red];',
  '  b:=[c]*s=t;',
  '  b:=s*t=[];',
  '  b:=[c]+s=[];',
  '  b:=[c]*s<=[];',
  '  s:=[c]*s;',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_IntersectOther_Keep',
    LinesToStr([
    'this.TColor = {',
    '  "0": "red",',
    '  red: 0,',
    '  "1": "green",',
    '  green: 1,',
    '  "2": "blue",',
    '  blue: 2',
    '};',
    'this.c = 0;',
    'this.s = {};',
    'this.t = {};',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = rtl.eqSet(rtl.intersectSet(rtl.createSet($mod.TColor.red, $mod.TColor.blue), $mod.s), {});',
    '$mod.b = rtl.eqSet(rtl.intersectSet(rtl.createSet(null, $mod.TColor.red, $mod.TColor.blue), $mod.s), {});',
    '$mod.b = rtl.eqSet(rtl.intersectSet(rtl.createSet($mod.c), $mod.s), rtl.createSet($mod.TColor.red));',
    '$mod.b = rtl.eqSet(rtl.intersectSet(rtl.createSet($mod.c), $mod.s), $mod.t);',
    '$mod.b = rtl.eqSet(rtl.intersectSet($mod.s, $mod.t), {});',
    '$mod.b = rtl.eqSet(rtl.unionSet(rtl.createSet($mod.c), $mod.s), {});',
    '$mod.b = rtl.leSet(rtl.intersectSet(rtl.createSet($mod.c), $mod.s), {});',
    '$mod.s = rtl.intersectSet(rtl.createSet($mod.c), $mod.s);',
    '']));
end;

procedure TTestOptimizations.TestOptSetShortcuts_Off;
begin
  StartProgram(false);
  Converter.Options:=Converter.Options+[coSetShortcuts];
  Add([
  '{$optimization JSSetShortcuts-}',
  'var',
  '  i: byte;',
  '  s: set of byte;',
  '  b: boolean;',
  'begin',
  '  b:=i in [3];',
  '  b:=[i]*s=[];',
  '']);
  ConvertProgram;
  CheckSource('TestOptSetShortcuts_Off',
    LinesToStr([
    'this.i = 0;',
    'this.s = {};',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = $mod.i in rtl.createSet(3);',
    '$mod.b = rtl.eqSet(rtl.intersectSet(rtl.createSet($mod.i), $mod.s), {});',
    '']));
end;

procedure TTestOptimizations.TestOptInlineRefIndex_Const;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInlineRefIndex}',
  '{$optimization EnumNumbers}',
  'type',
  '  TColor = (red,green,blue);',
  'const',
  '  Two = 2;',
  'var',
  '  a: array of longint;',
  '  m: array of array of longint;',
  '  s: array[5..7] of longint;',
  '  c: array[TColor] of longint;',
  'procedure Run(var i: longint);',
  'begin',
  '  i:=i+1;',
  'end;',
  'begin',
  '  Run(a[0]);',
  '  Run(a[Two]);',
  '  Run(m[3][4]);',
  '  Run(s[6]);',
  '  Run(c[blue]);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInlineRefIndex_Const',
    LinesToStr([
    'this.TColor = {',
    '  "0": "red",',
    '  red: 0,',
    '  "1": "green",',
    '  green: 1,',
    '  "2": "blue",',
    '  blue: 2',
    '};',
    'this.Two = 2;',
    'this.a = [];',
    'this.m = [];',
    'this.s = rtl.arraySetLength(null, 0, 3);',
    'this.c = rtl.arraySetLength(null, 0, 3);',
    'this.Run = function (i) {',
    '  i.set(i.get() + 1);',
    '};',
    '']),
    LinesToStr([
    '$mod.Run({',
    '  p: $mod.a,',
    '  get: function () {',
    '      return this.p[0];',
    '    },',
    '  set: function (v) {',
    '      this.p[0] = v;',
    '    }',
    '});',
    '$mod.Run({',
    '  p: $mod.a,',
    '  get: function () {',
    '      return this.p[2];',
    '    },',
    '  set: function (v) {',
    '      this.p[2] = v;',
    '    }',
    '});',
    '$mod.Run({',
    '  p: $mod.m[3],',
    '  get: function () {',
    '      return this.p[4];',
    '    },',
    '  set: function (v) {',
    '      this.p[4] = v;',
    '    }',
    '});',
    '$mod.Run({',
    '  p: $mod.s,',
    '  get: function () {',
    '      return this.p[1];',
    '    },',
    '  set: function (v) {',
    '      this.p[1] = v;',
    '    }',
    '});',
    '$mod.Run({',
    '  p: $mod.c,',
    '  get: function () {',
    '      return this.p[2];',
    '    },',
    '  set: function (v) {',
    '      this.p[2] = v;',
    '    }',
    '});',
    '']));
end;

procedure TTestOptimizations.TestOptInlineRefIndex_Variable_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInlineRefIndex}',
  'var',
  '  a: array of longint;',
  '  m: array of array of longint;',
  '  n: longint;',
  'procedure Run(var i: longint);',
  'begin',
  '  i:=i+1;',
  'end;',
  'begin',
  '  Run(a[n]);',
  '  Run(a[n+1]);',
  '  Run(m[n][3]);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInlineRefIndex_Variable_Keep',
    LinesToStr([
    'this.a = [];',
    'this.m = [];',
    'this.n = 0;',
    'this.Run = function (i) {',
    '  i.set(i.get() + 1);',
    '};',
    '']),
    LinesToStr([
    '$mod.Run({',
    '  a: $mod.n,',
    '  p: $mod.a,',
    '  get: function () {',
    '      return this.p[this.a];',
    '    },',
    '  set: function (v) {',
    '      this.p[this.a] = v;',
    '    }',
    '});',
    '$mod.Run({',
    '  a: $mod.n + 1,',
    '  p: $mod.a,',
    '  get: function () {',
    '      return this.p[this.a];',
    '    },',
    '  set: function (v) {',
    '      this.p[this.a] = v;',
    '    }',
    '});',
    '$mod.Run({',
    '  p: $mod.m[$mod.n],',
    '  get: function () {',
    '      return this.p[3];',
    '    },',
    '  set: function (v) {',
    '      this.p[3] = v;',
    '    }',
    '});',
    '']));
end;

procedure TTestOptimizations.TestOptInlineRefIndex_COMIntf;
begin
  StartProgram(false);
  Add([
  '{$interfaces com}',
  '{$optimization JSInlineRefIndex}',
  'type',
  '  IUnknown = interface',
  '    function _AddRef: longint;',
  '    function _Release: longint;',
  '  end;',
  'procedure Run(var i: IUnknown);',
  'begin',
  'end;',
  'var',
  '  a: array of IUnknown;',
  'begin',
  '  Run(a[1]);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInlineRefIndex_COMIntf',
    LinesToStr([
    'rtl.createInterface(this, "IUnknown", "{D7ADB0E1-758A-322B-BDDF-21CD521DDFA9}", ["_AddRef", "_Release"], null);',
    'this.Run = function (i) {',
    '};',
    'this.a = null;',
    '']),
    LinesToStr([
    '$mod.Run({',
    '  p: $mod.a,',
    '  get: function () {',
    '      return this.p[1];',
    '    },',
    '  set: function (v) {',
    '      rtl.setIntfP(this.p, 1, v);',
    '    }',
    '});',
    '']));
end;

procedure TTestOptimizations.TestOptInlineRefIndex_Off;
begin
  StartProgram(false);
  Converter.Options:=Converter.Options+[coInlineRefIndex];
  Add([
  '{$optimization JSInlineRefIndex-}',
  'var',
  '  a: array of longint;',
  'procedure Run(var i: longint);',
  'begin',
  '  i:=i+1;',
  'end;',
  'begin',
  '  Run(a[0]);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInlineRefIndex_Off',
    LinesToStr([
    'this.a = [];',
    'this.Run = function (i) {',
    '  i.set(i.get() + 1);',
    '};',
    '']),
    LinesToStr([
    '$mod.Run({',
    '  a: 0,',
    '  p: $mod.a,',
    '  get: function () {',
    '      return this.p[this.a];',
    '    },',
    '  set: function (v) {',
    '      this.p[this.a] = v;',
    '    }',
    '});',
    '']));
end;

procedure TTestOptimizations.TestOptFoldConstants_Integer;
begin
  StartProgram(false);
  Add([
  '{$optimization JSFoldConstants}',
  'const Two = 2;',
  'var',
  '  i: longint;',
  '  n: nativeint;',
  'begin',
  '  i:=2*3+7;',
  '  i:=(2+3)*(Two-4);',
  '  i:=i - -5;',
  '  i:=-(-3);',
  '  i:=17 div 5;',
  '  i:=-17 div 5;',
  '  i:=-17 mod 5;',
  '  i:=2*3*i;',
  '  i:=i+(2*3);',
  '  n:=$100000000+$FF;',
  '']);
  ConvertProgram;
  CheckSource('TestOptFoldConstants_Integer',
    LinesToStr([
    'this.Two = 2;',
    'this.i = 0;',
    'this.n = 0;',
    '']),
    LinesToStr([
    '$mod.i = 13;',
    '$mod.i = -10;',
    '$mod.i = $mod.i - -5;',
    '$mod.i = 3;',
    '$mod.i = 3;',
    '$mod.i = -3;',
    '$mod.i = -2;',
    '$mod.i = 6 * $mod.i;',
    '$mod.i = $mod.i + 6;',
    '$mod.n = 4294967551;',
    '']));
end;

procedure TTestOptimizations.TestOptFoldConstants_Bitwise;
begin
  StartProgram(false);
  Add([
  '{$optimization JSFoldConstants}',
  'var',
  '  i: longint;',
  '  w: longword;',
  'begin',
  '  i:=$F0 or $0F;',
  '  i:=$FF and not $0F;',
  '  i:=6 xor 3;',
  '  i:=1 shl 10;',
  '  i:=1024 shr 3;',
  '  w:=$F0000000 or $80000001;',
  '  w:=$F0000000 or 1;',
  '  w:=$FFFFFFFF and $FFFF0000;',
  '']);
  ConvertProgram;
  CheckSource('TestOptFoldConstants_Bitwise',
    LinesToStr([
    'this.i = 0;',
    'this.w = 0;',
    '']),
    LinesToStr([
    '$mod.i = 255;',
    '$mod.i = 240;',
    '$mod.i = 5;',
    '$mod.i = 1024;',
    '$mod.i = 128;',
    '$mod.w = 4026531841;',
    '$mod.w = 4026531841;',
    '$mod.w = 4294901760;',
    '']));
end;

procedure TTestOptimizations.TestOptFoldConstants_Boolean;
begin
  StartProgram(false);
  Add([
  '{$optimization JSFoldConstants}',
  'var',
  '  b: boolean;',
  'begin',
  '  b:=(3>2) and not (4=5);',
  '  b:=true xor true;',
  '  b:=(2>=3) or (1<>1);',
  '  b:=''a''=''b'';',
  '  b:=b and (2<3);',
  '']);
  ConvertProgram;
  CheckSource('TestOptFoldConstants_Boolean',
    LinesToStr([
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = true;',
    '$mod.b = false;',
    '$mod.b = false;',
    '$mod.b = false;',
    '$mod.b = $mod.b && true;',
    '']));
end;

procedure TTestOptimizations.TestOptFoldConstants_String;
begin
  StartProgram(false);
  Add([
  '{$optimization JSFoldConstants}',
  'const Name = ''Bob'';',
  'var',
  '  s: string;',
  'begin',
  '  s:=''foo''+''bar'';',
  '  s:=''a''+''b''+s+''c''+''d'';',
  '  s:=s+''a''+''b''+''c''+s+''d''+''e'';',
  '  s:=s+''a''+Name+''b'';',
  '  s:=''Hi ''+Name;',
  '  s:=''a''#13+''b'';',
  '']);
  ConvertProgram;
  CheckSource('TestOptFoldConstants_String',
    LinesToStr([
    'this.Name = "Bob";',
    'this.s = "";',
    '']),
    LinesToStr([
    '$mod.s = "foobar";',
    '$mod.s = "ab" + $mod.s + "cd";',
    '$mod.s = $mod.s + "abc" + $mod.s + "de";',
    '$mod.s = $mod.s + "a" + $mod.Name + "b";',
    '$mod.s = "Hi " + $mod.Name;',
    '$mod.s = "a\rb";',
    '']));
end;

procedure TTestOptimizations.TestOptFoldConstants_Float_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSFoldConstants}',
  'var',
  '  d: double;',
  'begin',
  '  d:=1/4;',
  '  d:=1.5+2.25;',
  '  d:=-0.5;',
  '  d:=-0.0;',
  '']);
  ConvertProgram;
  CheckSource('TestOptFoldConstants_Float_Keep',
    LinesToStr([
    'this.d = 0.0;',
    '']),
    LinesToStr([
    '$mod.d = 1 / 4;',
    '$mod.d = 1.5 + 2.25;',
    '$mod.d = -0.5;',
    '$mod.d = -0.0;',
    '']));
end;

procedure TTestOptimizations.TestOptFoldConstants_Checks;
begin
  StartProgram(false);
  Add([
  '{$optimization JSFoldConstants}',
  '{$Q+,R+}',
  'var',
  '  i: longint;',
  'begin',
  '  i:=2*3+7;',
  '  i:=i+2*3;',
  '']);
  ConvertProgram;
  CheckSource('TestOptFoldConstants_Checks',
    LinesToStr([
    'this.i = 0;',
    '']),
    LinesToStr([
    '$mod.i = 13;',
    '$mod.i = rtl.rc($mod.i + 6, -2147483648, 2147483647);',
    '']));
end;

procedure TTestOptimizations.TestOptFoldConstants_Off;
begin
  StartProgram(false);
  Converter.Options:=Converter.Options+[coFoldConstants];
  Add([
  '{$optimization JSFoldConstants-}',
  'var',
  '  i: longint;',
  '  s: string;',
  'begin',
  '  i:=2*3+7;',
  '  s:=''foo''+''bar'';',
  '']);
  ConvertProgram;
  CheckSource('TestOptFoldConstants_Off',
    LinesToStr([
    'this.i = 0;',
    'this.s = "";',
    '']),
    LinesToStr([
    '$mod.i = (2 * 3) + 7;',
    '$mod.s = "foo" + "bar";',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn;
begin
  StartProgram(false);
  Add([
  '{$optimization JSDirectReturn}',
  'function Add(a,b: longint): longint;',
  'begin',
  '  Result:=a+b;',
  'end;',
  'function Fact(n: longint): longint;',
  'begin',
  '  if n<2 then exit(1);',
  '  Fact:=n*Fact(n-1);',
  'end;',
  'function Twice(n: longint): longint;',
  'var i: longint;',
  '  function Inner(m: longint): longint;',
  '  begin',
  '    Result:=m*2;',
  '  end;',
  'begin',
  '  i:=Inner(n);',
  '  Result:=i;',
  'end;',
  'begin',
  '  Add(1,2);',
  '  Fact(3);',
  '  Twice(4);',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn',
    LinesToStr([
    'this.Add = function (a, b) {',
    '  return a + b;',
    '};',
    'this.Fact = function (n) {',
    '  if (n < 2) return 1;',
    '  return n * $mod.Fact(n - 1);',
    '};',
    'this.Twice = function (n) {',
    '  var i = 0;',
    '  function Inner(m) {',
    '    return m * 2;',
    '  };',
    '  i = Inner(n);',
    '  return i;',
    '};',
    '']),
    LinesToStr([
    '$mod.Add(1, 2);',
    '$mod.Fact(3);',
    '$mod.Twice(4);',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn_Method;
begin
  StartProgram(false);
  Add([
  '{$optimization JSDirectReturn}',
  'type',
  '  TObject = class',
  '    F: longint;',
  '    function GetF: longint;',
  '    function ReadF: longint;',
  '  end;',
  'function TObject.GetF: longint;',
  'begin',
  '  Result:=F;',
  'end;',
  'function TObject.ReadF: longint;',
  'begin',
  '  F:=Result;',
  '  Result:=F;',
  'end;',
  'var o: TObject;',
  'begin',
  '  o.GetF;',
  '  o.ReadF;',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn_Method',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.F = 0;',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.GetF = function () {',
    '    return this.F;',
    '  };',
    '  this.ReadF = function () {',
    '    var Result = 0;',
    '    this.F = Result;',
    '    Result = this.F;',
    '    return Result;',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.GetF();',
    '$mod.o.ReadF();',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn_Unit;
begin
  StartUnit(false);
  Add([
  '{$optimization JSDirectReturn}',
  'interface',
  'function Add(a,b: longint): longint;',
  'implementation',
  'function Add(a,b: longint): longint;',
  'begin',
  '  Result:=a+b;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptDirectReturn_Unit',
    LinesToStr([
    'this.Add = function (a, b) {',
    '  return a + b;',
    '};',
    '']),
    '');
end;

procedure TTestOptimizations.TestOptDirectReturn_Array;
begin
  StartProgram(false);
  Add([
  '{$optimization JSDirectReturn}',
  'type',
  '  TDyn = array of longint;',
  '  TStat = array[0..1] of longint;',
  '  TEnum = (a,b);',
  '  TSet = set of TEnum;',
  'var',
  '  d: TDyn;',
  '  t: TStat;',
  '  s: TSet;',
  'function GetDyn: TDyn;',
  'begin',
  '  Result:=d;',
  'end;',
  'function GetStat: TStat;',
  'begin',
  '  Result:=t;',
  'end;',
  'function GetSet: TSet;',
  'begin',
  '  Result:=s;',
  'end;',
  'begin',
  '  GetDyn;',
  '  GetStat;',
  '  GetSet;',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn_Array',
    LinesToStr([
    'this.TEnum = {',
    '  "0": "a",',
    '  a: 0,',
    '  "1": "b",',
    '  b: 1',
    '};',
    'this.d = [];',
    'this.t = rtl.arraySetLength(null, 0, 2);',
    'this.s = {};',
    'this.GetDyn = function () {',
    '  return rtl.arrayRef($mod.d);',
    '};',
    'this.GetStat = function () {',
    '  return $mod.t.slice(0);',
    '};',
    'this.GetSet = function () {',
    '  return rtl.refSet($mod.s);',
    '};',
    '']),
    LinesToStr([
    '$mod.GetDyn();',
    '$mod.GetStat();',
    '$mod.GetSet();',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSDirectReturn}',
  '{$COperators on}',
  'function PlainExit(n: longint): longint;',
  'begin',
  '  if n=0 then exit;',
  '  Result:=n;',
  'end;',
  'function ReadBefore(n: longint): longint;',
  'begin',
  '  if n=Result then n:=3;',
  '  Result:=n;',
  'end;',
  'function Compound(n: longint): longint;',
  'begin',
  '  Result+=n;',
  'end;',
  'function Nested(n: longint): longint;',
  '  procedure Sub;',
  '  begin',
  '    n:=Result;',
  '  end;',
  'begin',
  '  Sub;',
  '  Result:=n;',
  'end;',
  'function InTry(n: longint): longint;',
  'begin',
  '  try',
  '    Result:=n;',
  '  finally',
  '    n:=2;',
  '  end;',
  'end;',
  'begin',
  '  PlainExit(1);',
  '  ReadBefore(1);',
  '  Compound(1);',
  '  Nested(1);',
  '  InTry(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn_Keep',
    LinesToStr([
    'this.PlainExit = function (n) {',
    '  var Result = 0;',
    '  if (n === 0) return Result;',
    '  Result = n;',
    '  return Result;',
    '};',
    'this.ReadBefore = function (n) {',
    '  var Result = 0;',
    '  if (n === Result) n = 3;',
    '  Result = n;',
    '  return Result;',
    '};',
    'this.Compound = function (n) {',
    '  var Result = 0;',
    '  Result += n;',
    '  return Result;',
    '};',
    'this.Nested = function (n) {',
    '  var Result = 0;',
    '  function Sub() {',
    '    n = Result;',
    '  };',
    '  Sub();',
    '  Result = n;',
    '  return Result;',
    '};',
    'this.InTry = function (n) {',
    '  var Result = 0;',
    '  try {',
    '    Result = n;',
    '  } finally {',
    '    n = 2;',
    '  };',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.PlainExit(1);',
    '$mod.ReadBefore(1);',
    '$mod.Compound(1);',
    '$mod.Nested(1);',
    '$mod.InTry(1);',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn_Record_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSDirectReturn}',
  'type',
  '  TRec = record x: longint; end;',
  'var r: TRec;',
  'function GetRec: TRec;',
  'begin',
  '  Result:=r;',
  'end;',
  'begin',
  '  if GetRec.x=0 then ;',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn_Record_Keep',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'this.r = this.TRec.$new();',
    'this.GetRec = function () {',
    '  var Result = $mod.TRec.$new();',
    '  Result.$assign($mod.r);',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    'if ($mod.GetRec().x === 0) ;',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn_Asm_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSDirectReturn}',
  'function GetIt(n: longint): longint;',
  'begin',
  '  asm',
  '  Result = 3;',
  '  end;',
  '  Result:=n;',
  'end;',
  'begin',
  '  GetIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn_Asm_Keep',
    LinesToStr([
    'this.GetIt = function (n) {',
    '  var Result = 0;',
    '  Result = 3;',
    '  Result = n;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.GetIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn_Format_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSDirectReturn}',
  'var s: string;',
  'function GetIt(n: longint): longint;',
  'begin',
  '  str(n:Result,s);',
  '  Result:=n;',
  'end;',
  'begin',
  '  GetIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn_Format_Keep',
    LinesToStr([
    'this.s = "";',
    'this.GetIt = function (n) {',
    '  var Result = 0;',
    '  $mod.s = rtl.spaceLeft("" + n, Result);',
    '  Result = n;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.GetIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn_Exit;
begin
  StartProgram(false);
  Add([
  '{$optimization JSDirectReturn}',
  'function Simple(n: longint): longint;',
  'begin',
  '  exit(n);',
  'end;',
  'function IfElse(n: longint): longint;',
  'begin',
  '  if n=1 then',
  '    exit(2)',
  '  else begin',
  '    n:=3;',
  '    exit(n);',
  '  end;',
  'end;',
  'function CaseElse(n: longint): longint;',
  'begin',
  '  case n of',
  '  1: exit(2);',
  '  else',
  '    exit(3);',
  '  end;',
  'end;',
  'function TryFin(n: longint): longint;',
  'begin',
  '  try',
  '    exit(n);',
  '  finally',
  '    n:=2;',
  '  end;',
  'end;',
  'function TryExc(n: longint): longint;',
  'begin',
  '  try',
  '    exit(n);',
  '  except',
  '    exit(2);',
  '  end;',
  'end;',
  'begin',
  '  Simple(1);',
  '  IfElse(1);',
  '  CaseElse(1);',
  '  TryFin(1);',
  '  TryExc(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn_Exit',
    LinesToStr([
    'this.Simple = function (n) {',
    '  return n;',
    '};',
    'this.IfElse = function (n) {',
    '  if (n === 1) {',
    '    return 2}',
    '   else {',
    '    n = 3;',
    '    return n;',
    '  };',
    '};',
    'this.CaseElse = function (n) {',
    '  var $tmp = n;',
    '  if ($tmp === 1) {',
    '    return 2}',
    '   else {',
    '    return 3;',
    '  };',
    '};',
    'this.TryFin = function (n) {',
    '  try {',
    '    return n;',
    '  } finally {',
    '    n = 2;',
    '  };',
    '};',
    'this.TryExc = function (n) {',
    '  try {',
    '    return n;',
    '  } catch ($e) {',
    '    return 2;',
    '  };',
    '};',
    '']),
    LinesToStr([
    '$mod.Simple(1);',
    '$mod.IfElse(1);',
    '$mod.CaseElse(1);',
    '$mod.TryFin(1);',
    '$mod.TryExc(1);',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn_Exit_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSDirectReturn}',
  'function IfOnly(n: longint): longint;',
  'begin',
  '  if n=1 then exit(2);',
  'end;',
  'function CaseOnly(n: longint): longint;',
  'begin',
  '  case n of',
  '  1: exit(2);',
  '  end;',
  'end;',
  'function InLoop(n: longint): longint;',
  'begin',
  '  while n>0 do exit(n);',
  'end;',
  'function TryExc(n: longint): longint;',
  'begin',
  '  try',
  '    exit(n);',
  '  except',
  '  end;',
  'end;',
  'function PlainExit(n: longint): longint;',
  'begin',
  '  if n=1 then exit;',
  '  exit(n);',
  'end;',
  'begin',
  '  IfOnly(1);',
  '  CaseOnly(1);',
  '  InLoop(1);',
  '  TryExc(1);',
  '  PlainExit(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn_Exit_Keep',
    LinesToStr([
    'this.IfOnly = function (n) {',
    '  var Result = 0;',
    '  if (n === 1) return 2;',
    '  return Result;',
    '};',
    'this.CaseOnly = function (n) {',
    '  var Result = 0;',
    '  var $tmp = n;',
    '  if ($tmp === 1) return 2;',
    '  return Result;',
    '};',
    'this.InLoop = function (n) {',
    '  var Result = 0;',
    '  while (n > 0) return n;',
    '  return Result;',
    '};',
    'this.TryExc = function (n) {',
    '  var Result = 0;',
    '  try {',
    '    return n;',
    '  } catch ($e) {',
    '  };',
    '  return Result;',
    '};',
    'this.PlainExit = function (n) {',
    '  var Result = 0;',
    '  if (n === 1) return Result;',
    '  return n;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.IfOnly(1);',
    '$mod.CaseOnly(1);',
    '$mod.InLoop(1);',
    '$mod.TryExc(1);',
    '$mod.PlainExit(1);',
    '']));
end;

procedure TTestOptimizations.TestOptDirectReturn_Off;
begin
  StartProgram(false);
  Converter.Options:=Converter.Options+[coDirectReturn];
  Add([
  '{$optimization JSDirectReturn-}',
  'function Add(a,b: longint): longint;',
  'begin',
  '  Result:=a+b;',
  'end;',
  'begin',
  '  Add(1,2);',
  '']);
  ConvertProgram;
  CheckSource('TestOptDirectReturn_Off',
    LinesToStr([
    'this.Add = function (a, b) {',
    '  var Result = 0;',
    '  Result = a + b;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.Add(1, 2);',
    '']));
end;

procedure TTestOptimizations.TestOptShareSets;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareSets}',
  'type TSet = set of byte;',
  'var',
  '  s: TSet;',
  '  b: boolean;',
  '  c: char;',
  'procedure DoIt(t: TSet);',
  'begin',
  '  s:=t;',
  '  s:=[1,2];',
  'end;',
  'begin',
  '  b:=3 in [1,2];',
  '  b:=c in [''a''..''z'',''_''];',
  '  s:=[1,2];',
  '  s:=s+[3,4];',
  '  DoIt([1,2]);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareSets',
    LinesToStr([
    'var $set = rtl.refSet(rtl.createSet(1, 2));',
    'var $set1 = rtl.refSet(rtl.createSet(null, 97, 122, 95));',
    'var $set2 = rtl.refSet(rtl.createSet(3, 4));',
    'this.s = {};',
    'this.b = false;',
    'this.c = "\x00";',
    'this.DoIt = function (t) {',
    '  $mod.s = rtl.refSet(t);',
    '  $mod.s = $set;',
    '};',
    '']),
    LinesToStr([
    '$mod.b = 3 in $set;',
    '$mod.b = $mod.c.charCodeAt() in $set1;',
    '$mod.s = $set;',
    '$mod.s = rtl.unionSet($mod.s, $set2);',
    '$mod.DoIt($set);',
    '']));
end;

procedure TTestOptimizations.TestOptShareSets_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareSets}',
  'type TSet = set of byte;',
  'const Named = [1,2];',
  'var',
  '  s: TSet = [1,2];',
  '  n: byte;',
  'procedure DoIt;',
  'const k: TSet = [1,2];',
  'begin',
  '  s:=k;',
  'end;',
  'begin',
  '  s:=[];',
  '  s:=[1,n];',
  '  s:=Named;',
  '  DoIt;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareSets_Keep',
    LinesToStr([
    'this.Named = rtl.createSet(1, 2);',
    'this.s = rtl.createSet(1, 2);',
    'this.n = 0;',
    'var k = rtl.createSet(1, 2);',
    'this.DoIt = function () {',
    '  $mod.s = rtl.refSet(k);',
    '};',
    '']),
    LinesToStr([
    '$mod.s = {};',
    '$mod.s = rtl.createSet(1, $mod.n);',
    '$mod.s = rtl.refSet($mod.Named);',
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestOptShareSets_SetShortcuts;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareSets}',
  '{$optimization JSSetShortcuts}',
  'type TSet = set of byte;',
  'var',
  '  s: TSet;',
  '  n: byte;',
  '  b: boolean;',
  'begin',
  '  b:=n in [1];',
  '  b:=[1]*s=[];',
  '  b:=s*[1]<>[];',
  '  s:=s*[1];',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareSets_SetShortcuts',
    LinesToStr([
    'var $set = rtl.refSet(rtl.createSet(1));',
    'this.s = {};',
    'this.n = 0;',
    'this.b = false;',
    '']),
    LinesToStr([
    '$mod.b = $mod.n === 1;',
    '$mod.b = !(1 in $mod.s);',
    '$mod.b = 1 in $mod.s;',
    '$mod.s = rtl.intersectSet($mod.s, $set);',
    '']));
end;

procedure TTestOptimizations.TestOptShareSets_Off;
begin
  StartProgram(false);
  Converter.Options:=Converter.Options+[coShareSets];
  Add([
  '{$optimization JSShareSets-}',
  'type TSet = set of byte;',
  'var s: TSet;',
  'begin',
  '  s:=[1,2];',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareSets_Off',
    LinesToStr([
    'this.s = {};',
    '']),
    LinesToStr([
    '$mod.s = rtl.createSet(1, 2);',
    '']));
end;

procedure TTestOptimizations.TestOptShareSets_Unit;
begin
  StartUnit(false);
  Add([
  '{$optimization JSShareSets}',
  'interface',
  'function IsA(b: byte): boolean;',
  'implementation',
  'function IsB(b: byte): boolean;',
  'begin',
  '  exit(b in [1,2]);',
  'end;',
  'function IsA(b: byte): boolean;',
  'begin',
  '  exit(IsB(b) and (b in [1,2]));',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptShareSets_Unit',
    LinesToStr([
    'var $impl = $mod.$impl;',
    'var $set = rtl.refSet(rtl.createSet(1, 2));',
    'this.IsA = function (b) {',
    '  var Result = false;',
    '  return $impl.IsB(b) && (b in $set);',
    '  return Result;',
    '};',
    '']),
    '',
    LinesToStr([
    '$impl.IsB = function (b) {',
    '  var Result = false;',
    '  return b in $set;',
    '  return Result;',
    '};',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_Loop;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure DoIt(n: longint);',
  'var i, j: longint;',
  'begin',
  '  if n=0 then exit;',
  '  for i:=1 to 3 do',
  '    while n>0 do',
  '      Add(j,i);',
  '  repeat',
  '    Add(j,1);',
  '  until j>10;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_Loop',
    LinesToStr([
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.DoIt = function (n) {',
    '  var i = 0;',
    '  var j = 0;',
    '  if (n === 0) return;',
    '  var $ref = {',
    '    get: function () {',
    '      return j;',
    '    },',
    '    set: function (v) {',
    '      j = v;',
    '    }',
    '  };',
    '  for (i = 1; i <= 3; i++) while (n > 0) $mod.Add($ref, i);',
    '  do {',
    '    $mod.Add($ref, 1);',
    '  } while (!(j > 10));',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_TempValue;
begin
  StartProgram(false);
  Add([
  '{$modeswitch typehelpers}',
  '{$optimization JSShareRefs}',
  'type',
  '  THelper = type helper for string',
  '    procedure Fly;',
  '  end;',
  'procedure THelper.Fly;',
  'begin',
  '  Self:=Self+''!'';',
  'end;',
  'const Name = ''bird'';',
  'var i: longint;',
  'begin',
  '  for i:=1 to 3 do',
  '    Name.Fly;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_TempValue',
    LinesToStr([
    'rtl.createHelper(this, "THelper", null, function () {',
    '  this.Fly = function () {',
    '    this.set(this.get() + "!");',
    '  };',
    '});',
    'this.Name = "bird";',
    'this.i = 0;',
    '']),
    LinesToStr([
    'for ($mod.i = 1; $mod.i <= 3; $mod.i++) $mod.THelper.Fly.call({',
    '  a: $mod.Name,',
    '  get: function () {',
    '    return this.a;',
    '  },',
    '  set: function (v) {',
    '    this.a = v;',
    '  }',
    '});',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_Block;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'function DoIt(n: longint): longint;',
  'var i: longint;',
  'begin',
  '  if n=0 then',
  '  begin',
  '    i:=2;',
  '    Add(i,1);',
  '    Add(i,2);',
  '  end',
  '  else',
  '    Add(n,1);',
  '  try',
  '    Add(Result,1);',
  '  finally',
  '    Add(Result,2);',
  '  end;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_Block',
    LinesToStr([
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.DoIt = function (n) {',
    '  var Result = 0;',
    '  var i = 0;',
    '  if (n === 0) {',
    '    i = 2;',
    '    var $ref = {',
    '      get: function () {',
    '        return i;',
    '      },',
    '      set: function (v) {',
    '        i = v;',
    '      }',
    '    };',
    '    $mod.Add($ref, 1);',
    '    $mod.Add($ref, 2);',
    '  } else $mod.Add({',
    '    get: function () {',
    '      return n;',
    '    },',
    '    set: function (v) {',
    '      n = v;',
    '    }',
    '  }, 1);',
    '  var $ref1 = {',
    '    get: function () {',
    '      return Result;',
    '    },',
    '    set: function (v) {',
    '      Result = v;',
    '    }',
    '  };',
    '  try {',
    '    $mod.Add($ref1, 1);',
    '  } finally {',
    '    $mod.Add($ref1, 2);',
    '  };',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_Nested;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure DoIt(n: longint);',
  '  procedure Sub(m: longint);',
  '  begin',
  '    Add(n,m);',
  '    Add(n,m);',
  '  end;',
  'begin',
  '  Sub(1);',
  '  Add(n,1);',
  '  Add(n,2);',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_Nested',
    LinesToStr([
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.DoIt = function (n) {',
    '  function Sub(m) {',
    '    var $ref = {',
    '      get: function () {',
    '        return n;',
    '      },',
    '      set: function (v) {',
    '        n = v;',
    '      }',
    '    };',
    '    $mod.Add($ref, m);',
    '    $mod.Add($ref, m);',
    '  };',
    '  Sub(1);',
    '  var $ref = {',
    '    get: function () {',
    '      return n;',
    '    },',
    '    set: function (v) {',
    '      n = v;',
    '    }',
    '  };',
    '  $mod.Add($ref, 1);',
    '  $mod.Add($ref, 2);',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_AnonymousFunction;
begin
  StartProgram(false);
  Add([
  '{$modeswitch anonymousfunctions}',
  '{$modeswitch functionreferences}',
  '{$optimization JSShareRefs}',
  'type TProc = reference to procedure;',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure DoIt(n: longint);',
  'var p: TProc;',
  'begin',
  '  Add(n,1);',
  '  p:=procedure',
  '    begin',
  '      Add(n,2);',
  '      Add(n,3);',
  '    end;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_AnonymousFunction',
    LinesToStr([
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.DoIt = function (n) {',
    '  var p = null;',
    '  $mod.Add({',
    '    get: function () {',
    '      return n;',
    '    },',
    '    set: function (v) {',
    '      n = v;',
    '    }',
    '  }, 1);',
    '  p = function () {',
    '    var $ref = {',
    '      get: function () {',
    '        return n;',
    '      },',
    '      set: function (v) {',
    '        n = v;',
    '      }',
    '    };',
    '    $mod.Add($ref, 2);',
    '    $mod.Add($ref, 3);',
    '  };',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_RangeCheck;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  '{$R+}',
  'type TSmall = 1..5;',
  'procedure SetA(out a: TSmall);',
  'begin',
  'end;',
  'procedure SetB(out b);',
  'begin',
  'end;',
  'procedure DoIt;',
  'var s: TSmall;',
  'begin',
  '  SetA(s);',
  '  SetA(s);',
  '  SetB(s);',
  '  SetB(s);',
  'end;',
  'begin',
  '  DoIt;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_RangeCheck',
    LinesToStr([
    'this.SetA = function (a) {',
    '  rtl.rc(a.get(), 1, 5);',
    '};',
    'this.SetB = function (b) {',
    '};',
    'this.DoIt = function () {',
    '  var s = 0;',
    '  var $ref = {',
    '    get: function () {',
    '      return s;',
    '    },',
    '    set: function (v) {',
    '      rtl.rc(v, 1, 5);',
    '      s = v;',
    '    }',
    '  };',
    '  $mod.SetA($ref);',
    '  $mod.SetA($ref);',
    '  var $ref1 = {',
    '    get: function () {',
    '      return s;',
    '    },',
    '    set: function (v) {',
    '      s = v;',
    '    }',
    '  };',
    '  $mod.SetB($ref1);',
    '  $mod.SetB($ref1);',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_TypeHelper;
begin
  StartProgram(false);
  Add([
  '{$modeswitch typehelpers}',
  '{$optimization JSShareRefs}',
  'type',
  '  THelp = type helper for longint',
  '    procedure Up;',
  '  end;',
  'procedure THelp.Up;',
  'begin',
  'end;',
  'procedure DoIt;',
  'var i: longint;',
  'begin',
  '  while i<3 do',
  '    i.Up;',
  'end;',
  'begin',
  '  DoIt;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_TypeHelper',
    LinesToStr([
    'rtl.createHelper(this, "THelp", null, function () {',
    '  this.Up = function () {',
    '  };',
    '});',
    'this.DoIt = function () {',
    '  var i = 0;',
    '  var $ref = {',
    '    get: function () {',
    '      return i;',
    '    },',
    '    set: function (v) {',
    '      i = v;',
    '    }',
    '  };',
    '  while (i < 3) $mod.THelp.Up.call($ref);',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'type TRec = record x: longint; end;',
  'var g: longint;',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure Pass(var a: longint);',
  'var',
  '  r: TRec;',
  '  b: array of longint;',
  '  i: longint;',
  'begin',
  '  Add(a,1);',
  '  Add(a,2);',
  '  Add(r.x,1);',
  '  Add(r.x,2);',
  '  Add(b[i],1);',
  '  Add(b[i],2);',
  'end;',
  'begin',
  '  Add(g,1);',
  '  Add(g,2);',
  '  Pass(g);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_Keep',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'this.g = 0;',
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.Pass = function (a) {',
    '  var r = $mod.TRec.$new();',
    '  var b = [];',
    '  var i = 0;',
    '  $mod.Add(a, 1);',
    '  $mod.Add(a, 2);',
    '  var $ref = {',
    '    p: r,',
    '    get: function () {',
    '        return this.p.x;',
    '      },',
    '    set: function (v) {',
    '        this.p.x = v;',
    '      }',
    '  };',
    '  $mod.Add($ref, 1);',
    '  $mod.Add($ref, 2);',
    '  var $ref1 = {',
    '    a: i,',
    '    p: b,',
    '    get: function () {',
    '        return this.p[this.a];',
    '      },',
    '    set: function (v) {',
    '        this.p[this.a] = v;',
    '      }',
    '  };',
    '  $mod.Add($ref1, 1);',
    '  $mod.Add($ref1, 2);',
    '};',
    '']),
    LinesToStr([
    'var $ref = {',
    '  p: $mod,',
    '  get: function () {',
    '      return this.p.g;',
    '    },',
    '  set: function (v) {',
    '      this.p.g = v;',
    '    }',
    '};',
    '$mod.Add($ref, 1);',
    '$mod.Add($ref, 2);',
    '$mod.Pass($ref);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_BuiltInProc;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'type TArr = array of longint;',
  'procedure Fill(var a: TArr);',
  'begin',
  'end;',
  'procedure DoIt;',
  'var b: TArr;',
  'begin',
  '  SetLength(b,3);',
  '  Fill(b);',
  'end;',
  'begin',
  '  DoIt;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_BuiltInProc',
    LinesToStr([
    'this.Fill = function (a) {',
    '};',
    'this.DoIt = function () {',
    '  var b = [];',
    '  b = rtl.arraySetLength(b, 0, 3);',
    '  $mod.Fill({',
    '    get: function () {',
    '      return b;',
    '    },',
    '    set: function (v) {',
    '      b = v;',
    '    }',
    '  });',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_Global;
begin
  StartProgram(false);
  Add([
  '{$modeswitch typehelpers}',
  '{$optimization JSShareRefs}',
  'type',
  '  TIn = record y: longint; end;',
  '  TRec = record x: longint; r: TIn; end;',
  '  TObject = class F: longint; end;',
  '  THelp = type helper for longint',
  '    procedure Up;',
  '  end;',
  'var',
  '  g: longint;',
  '  r: TRec;',
  '  o: TObject;',
  'procedure THelp.Up;',
  'begin',
  'end;',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure DoIt(n: longint);',
  'begin',
  '  while n>0 do',
  '    begin',
  '    Add(g,n);',
  '    g.Up;',
  '    Add(r.r.y,n);',
  '    Add(r.x,n);',
  '    Add(o.F,n);',
  '    end;',
  'end;',
  'begin',
  '  DoIt(1);',
  '  Add(g,1);',
  '  Add(g,2);',
  '  Add(o.F,1);',
  '  Add(o.F,2);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_Global',
    LinesToStr([
    'rtl.recNewT(this, "TIn", function () {',
    '  this.y = 0;',
    '  this.$eq = function (b) {',
    '    return this.y === b.y;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.y = s.y;',
    '    return this;',
    '  };',
    '});',
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$new = function () {',
    '    var r = Object.create(this);',
    '    r.r = $mod.TIn.$new();',
    '    return r;',
    '  };',
    '  this.$eq = function (b) {',
    '    return (this.x === b.x) && this.r.$eq(b.r);',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    this.r.$assign(s.r);',
    '    return this;',
    '  };',
    '});',
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.F = 0;',
    '  };',
    '  this.$final = function () {',
    '  };',
    '});',
    'rtl.createHelper(this, "THelp", null, function () {',
    '  this.Up = function () {',
    '  };',
    '});',
    'this.g = 0;',
    'this.r = this.TRec.$new();',
    'this.o = null;',
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.DoIt = function (n) {',
    '  var $ref = {',
    '    p: $mod,',
    '    get: function () {',
    '        return this.p.g;',
    '      },',
    '    set: function (v) {',
    '        this.p.g = v;',
    '      }',
    '  };',
    '  while (n > 0) {',
    '    $mod.Add($ref, n);',
    '    $mod.THelp.Up.call($ref);',
    '    $mod.Add({',
    '      p: $mod.r.r,',
    '      get: function () {',
    '          return this.p.y;',
    '        },',
    '      set: function (v) {',
    '          this.p.y = v;',
    '        }',
    '    }, n);',
    '    $mod.Add({',
    '      p: $mod.r,',
    '      get: function () {',
    '          return this.p.x;',
    '        },',
    '      set: function (v) {',
    '          this.p.x = v;',
    '        }',
    '    }, n);',
    '    $mod.Add({',
    '      p: $mod.o,',
    '      get: function () {',
    '          return this.p.F;',
    '        },',
    '      set: function (v) {',
    '          this.p.F = v;',
    '        }',
    '    }, n);',
    '  };',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    'var $ref = {',
    '  p: $mod,',
    '  get: function () {',
    '      return this.p.g;',
    '    },',
    '  set: function (v) {',
    '      this.p.g = v;',
    '    }',
    '};',
    '$mod.Add($ref, 1);',
    '$mod.Add($ref, 2);',
    '$mod.Add({',
    '  p: $mod.o,',
    '  get: function () {',
    '      return this.p.F;',
    '    },',
    '  set: function (v) {',
    '      this.p.F = v;',
    '    }',
    '}, 1);',
    '$mod.Add({',
    '  p: $mod.o,',
    '  get: function () {',
    '      return this.p.F;',
    '    },',
    '  set: function (v) {',
    '      this.p.F = v;',
    '    }',
    '}, 2);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_GlobalRecord;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'type',
  '  TRec = record x: longint; end;',
  '  TRecs = array of TRec;',
  'var',
  '  g: TRec;',
  'const',
  '  c: TRec = (x: 1);',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure Loop(const a: TRecs);',
  'begin',
  '  for g in a do ;',
  'end;',
  'begin',
  '  Add(c.x,1);',
  '  Loop(nil);',
  '  Add(c.x,2);',
  '  Add(g.x,1);',
  '  Loop(nil);',
  '  Add(g.x,2);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_GlobalRecord',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'this.g = this.TRec.$new();',
    'this.c = this.TRec.$clone({x: 1});',
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.Loop = function (a) {',
    '  for (var $in = a, $l = 0, $end = rtl.length($in) - 1; $l <= $end; $l++) $mod.g = $in[$l];',
    '  if ($end >= 0) $mod.g = $mod.TRec.$clone($mod.g);',
    '};',
    '']),
    LinesToStr([
    'var $ref = {',
    '  p: $mod.c,',
    '  get: function () {',
    '      return this.p.x;',
    '    },',
    '  set: function (v) {',
    '      this.p.x = v;',
    '    }',
    '};',
    '$mod.Add($ref, 1);',
    '$mod.Loop([]);',
    '$mod.Add($ref, 2);',
    '$mod.Add({',
    '  p: $mod.g,',
    '  get: function () {',
    '      return this.p.x;',
    '    },',
    '  set: function (v) {',
    '      this.p.x = v;',
    '    }',
    '}, 1);',
    '$mod.Loop([]);',
    '$mod.Add({',
    '  p: $mod.g,',
    '  get: function () {',
    '      return this.p.x;',
    '    },',
    '  set: function (v) {',
    '      this.p.x = v;',
    '    }',
    '}, 2);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_Field;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'type',
  '  TRec = record x: longint; end;',
  '  TObject = class',
  '    F: longint;',
  '    R: TRec;',
  '    Next: TObject;',
  '    procedure DoIt;',
  '    procedure DoWith;',
  '  end;',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure TObject.DoIt;',
  '  procedure Sub;',
  '  begin',
  '    Add(F,1);',
  '    Add(F,2);',
  '  end;',
  'begin',
  '  Add(F,1);',
  '  Add(Self.F,2);',
  '  Add(R.x,1);',
  '  Add(R.x,2);',
  '  Add(Next.F,1);',
  '  Add(Next.F,2);',
  '  Sub;',
  'end;',
  'procedure TObject.DoWith;',
  'begin',
  '  with Next do',
  '    begin',
  '    Add(F,1);',
  '    Add(F,2);',
  '    end;',
  'end;',
  'var o: TObject;',
  'begin',
  '  o.DoIt;',
  '  o.DoWith;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_Field',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.F = 0;',
    '    this.R = $mod.TRec.$new();',
    '    this.Next = null;',
    '  };',
    '  this.$final = function () {',
    '    this.R = undefined;',
    '    this.Next = undefined;',
    '  };',
    '  this.DoIt = function () {',
    '    var $Self = this;',
    '    function Sub() {',
    '      var $ref = {',
    '        p: $Self,',
    '        get: function () {',
    '            return this.p.F;',
    '          },',
    '        set: function (v) {',
    '            this.p.F = v;',
    '          }',
    '      };',
    '      $mod.Add($ref, 1);',
    '      $mod.Add($ref, 2);',
    '    };',
    '    var $ref = {',
    '      p: this,',
    '      get: function () {',
    '          return this.p.F;',
    '        },',
    '      set: function (v) {',
    '          this.p.F = v;',
    '        }',
    '    };',
    '    $mod.Add($ref, 1);',
    '    var $ref1 = {',
    '      p: $Self,',
    '      get: function () {',
    '          return this.p.F;',
    '        },',
    '      set: function (v) {',
    '          this.p.F = v;',
    '        }',
    '    };',
    '    $mod.Add($ref1, 2);',
    '    var $ref2 = {',
    '      p: this.R,',
    '      get: function () {',
    '          return this.p.x;',
    '        },',
    '      set: function (v) {',
    '          this.p.x = v;',
    '        }',
    '    };',
    '    $mod.Add($ref2, 1);',
    '    $mod.Add($ref2, 2);',
    '    $mod.Add({',
    '      p: this.Next,',
    '      get: function () {',
    '          return this.p.F;',
    '        },',
    '      set: function (v) {',
    '          this.p.F = v;',
    '        }',
    '    }, 1);',
    '    $mod.Add({',
    '      p: this.Next,',
    '      get: function () {',
    '          return this.p.F;',
    '        },',
    '      set: function (v) {',
    '          this.p.F = v;',
    '        }',
    '    }, 2);',
    '    Sub();',
    '  };',
    '  this.DoWith = function () {',
    '    var $with = this.Next;',
    '    $mod.Add({',
    '      p: $with,',
    '      get: function () {',
    '          return this.p.F;',
    '        },',
    '      set: function (v) {',
    '          this.p.F = v;',
    '        }',
    '    }, 1);',
    '    $mod.Add({',
    '      p: $with,',
    '      get: function () {',
    '          return this.p.F;',
    '        },',
    '      set: function (v) {',
    '          this.p.F = v;',
    '        }',
    '    }, 2);',
    '  };',
    '});',
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.DoIt();',
    '$mod.o.DoWith();',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_Local;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'type',
  '  TRec = record x: longint; end;',
  '  TObject = class',
  '    F: longint;',
  '    R: TRec;',
  '    Next: TObject;',
  '  end;',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure DoIt(a: TObject; const b: TObject; c: TRec);',
  'var',
  '  o: TObject;',
  '  r: TRec;',
  'begin',
  '  Add(a.F,1);',
  '  Add(a.R.x,1);',
  '  a:=b;',
  '  Add(a.F,2);',
  '  Add(a.F,3);',
  '  Add(a.R.x,2);',
  '  while b.F<5 do',
  '    Add(b.F,1);',
  '  r:=c;',
  '  Add(r.x,1);',
  '  r:=c;',
  '  Add(r.x,2);',
  '  o:=a;',
  '  while o<>nil do',
  '    begin',
  '    Add(o.F,1);',
  '    Add(o.F,2);',
  '    o:=o.Next;',
  '    end;',
  'end;',
  'procedure Nested(a, b: TObject);',
  '  procedure Change;',
  '  begin',
  '    a:=b;',
  '  end;',
  'begin',
  '  Add(a.F,1);',
  '  Change;',
  '  Add(a.F,2);',
  'end;',
  'var r: TRec;',
  'begin',
  '  DoIt(nil,nil,r);',
  '  Nested(nil,nil);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_Local',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.F = 0;',
    '    this.R = $mod.TRec.$new();',
    '    this.Next = null;',
    '  };',
    '  this.$final = function () {',
    '    this.R = undefined;',
    '    this.Next = undefined;',
    '  };',
    '});',
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.DoIt = function (a, b, c) {',
    '  var o = null;',
    '  var r = $mod.TRec.$new();',
    '  $mod.Add({',
    '    p: a,',
    '    get: function () {',
    '        return this.p.F;',
    '      },',
    '    set: function (v) {',
    '        this.p.F = v;',
    '      }',
    '  }, 1);',
    '  $mod.Add({',
    '    p: a.R,',
    '    get: function () {',
    '        return this.p.x;',
    '      },',
    '    set: function (v) {',
    '        this.p.x = v;',
    '      }',
    '  }, 1);',
    '  a = b;',
    '  var $ref = {',
    '    p: a,',
    '    get: function () {',
    '        return this.p.F;',
    '      },',
    '    set: function (v) {',
    '        this.p.F = v;',
    '      }',
    '  };',
    '  $mod.Add($ref, 2);',
    '  $mod.Add($ref, 3);',
    '  $mod.Add({',
    '    p: a.R,',
    '    get: function () {',
    '        return this.p.x;',
    '      },',
    '    set: function (v) {',
    '        this.p.x = v;',
    '      }',
    '  }, 2);',
    '  var $ref1 = {',
    '    p: b,',
    '    get: function () {',
    '        return this.p.F;',
    '      },',
    '    set: function (v) {',
    '        this.p.F = v;',
    '      }',
    '  };',
    '  while (b.F < 5) $mod.Add($ref1, 1);',
    '  r.$assign(c);',
    '  var $ref2 = {',
    '    p: r,',
    '    get: function () {',
    '        return this.p.x;',
    '      },',
    '    set: function (v) {',
    '        this.p.x = v;',
    '      }',
    '  };',
    '  $mod.Add($ref2, 1);',
    '  r.$assign(c);',
    '  $mod.Add($ref2, 2);',
    '  o = a;',
    '  while (o !== null) {',
    '    $mod.Add({',
    '      p: o,',
    '      get: function () {',
    '          return this.p.F;',
    '        },',
    '      set: function (v) {',
    '          this.p.F = v;',
    '        }',
    '    }, 1);',
    '    $mod.Add({',
    '      p: o,',
    '      get: function () {',
    '          return this.p.F;',
    '        },',
    '      set: function (v) {',
    '          this.p.F = v;',
    '        }',
    '    }, 2);',
    '    o = o.Next;',
    '  };',
    '};',
    'this.Nested = function (a, b) {',
    '  function Change() {',
    '    a = b;',
    '  };',
    '  $mod.Add({',
    '    p: a,',
    '    get: function () {',
    '        return this.p.F;',
    '      },',
    '    set: function (v) {',
    '        this.p.F = v;',
    '      }',
    '  }, 1);',
    '  Change();',
    '  $mod.Add({',
    '    p: a,',
    '    get: function () {',
    '        return this.p.F;',
    '      },',
    '    set: function (v) {',
    '        this.p.F = v;',
    '      }',
    '  }, 2);',
    '};',
    'this.r = this.TRec.$new();',
    '']),
    LinesToStr([
    '$mod.DoIt(null, null, $mod.TRec.$clone($mod.r));',
    '$mod.Nested(null, null);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_ArrayElement;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'type',
  '  TInts = array of longint;',
  'var',
  '  g: TInts;',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure DoIt(n: longint; const c: TInts);',
  'var',
  '  a: TInts;',
  '  s: array[1..3] of longint;',
  '  i, j: longint;',
  'begin',
  '  Add(c[n],1);',
  '  Add(c[n],2);',
  '  SetLength(a,n);',
  '  for i:=1 to n do',
  '    begin',
  '    Add(a[0],i);',
  '    Add(s[2],i);',
  '    Add(a[i],1);',
  '    Add(a[i],2);',
  '    Add(a[i+1],1);',
  '    Add(a[i+1],2);',
  '    Add(g[0],1);',
  '    Add(g[0],2);',
  '    end;',
  '  j:=0;',
  '  while j<n do',
  '    begin',
  '    Add(a[j],3);',
  '    Add(a[j],4);',
  '    j:=j+1;',
  '    end;',
  'end;',
  'begin',
  '  DoIt(1,nil);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_ArrayElement',
    LinesToStr([
    'this.g = [];',
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.DoIt = function (n, c) {',
    '  var a = [];',
    '  var s = rtl.arraySetLength(null, 0, 3);',
    '  var i = 0;',
    '  var j = 0;',
    '  var $ref = {',
    '    a: n,',
    '    p: c,',
    '    get: function () {',
    '        return this.p[this.a];',
    '      },',
    '    set: function (v) {',
    '        this.p[this.a] = v;',
    '      }',
    '  };',
    '  $mod.Add($ref, 1);',
    '  $mod.Add($ref, 2);',
    '  a = rtl.arraySetLength(a, 0, n);',
    '  var $ref1 = {',
    '    a: 0,',
    '    p: a,',
    '    get: function () {',
    '        return this.p[this.a];',
    '      },',
    '    set: function (v) {',
    '        this.p[this.a] = v;',
    '      }',
    '  };',
    '  var $ref2 = {',
    '    a: 1,',
    '    p: s,',
    '    get: function () {',
    '        return this.p[this.a];',
    '      },',
    '    set: function (v) {',
    '        this.p[this.a] = v;',
    '      }',
    '  };',
    '  for (var $l = 1, $end = n; $l <= $end; $l++) {',
    '    i = $l;',
    '    $mod.Add($ref1, i);',
    '    $mod.Add($ref2, i);',
    '    var $ref3 = {',
    '      a: i,',
    '      p: a,',
    '      get: function () {',
    '          return this.p[this.a];',
    '        },',
    '      set: function (v) {',
    '          this.p[this.a] = v;',
    '        }',
    '    };',
    '    $mod.Add($ref3, 1);',
    '    $mod.Add($ref3, 2);',
    '    $mod.Add({',
    '      a: i + 1,',
    '      p: a,',
    '      get: function () {',
    '          return this.p[this.a];',
    '        },',
    '      set: function (v) {',
    '          this.p[this.a] = v;',
    '        }',
    '    }, 1);',
    '    $mod.Add({',
    '      a: i + 1,',
    '      p: a,',
    '      get: function () {',
    '          return this.p[this.a];',
    '        },',
    '      set: function (v) {',
    '          this.p[this.a] = v;',
    '        }',
    '    }, 2);',
    '    $mod.Add({',
    '      a: 0,',
    '      p: $mod.g,',
    '      get: function () {',
    '          return this.p[this.a];',
    '        },',
    '      set: function (v) {',
    '          this.p[this.a] = v;',
    '        }',
    '    }, 1);',
    '    $mod.Add({',
    '      a: 0,',
    '      p: $mod.g,',
    '      get: function () {',
    '          return this.p[this.a];',
    '        },',
    '      set: function (v) {',
    '          this.p[this.a] = v;',
    '        }',
    '    }, 2);',
    '  };',
    '  j = 0;',
    '  while (j < n) {',
    '    $mod.Add({',
    '      a: j,',
    '      p: a,',
    '      get: function () {',
    '          return this.p[this.a];',
    '        },',
    '      set: function (v) {',
    '          this.p[this.a] = v;',
    '        }',
    '    }, 3);',
    '    $mod.Add({',
    '      a: j,',
    '      p: a,',
    '      get: function () {',
    '          return this.p[this.a];',
    '        },',
    '      set: function (v) {',
    '          this.p[this.a] = v;',
    '        }',
    '    }, 4);',
    '    j = j + 1;',
    '  };',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1, []);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_ReplacedObject;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'type',
  '  TRec = record x: longint; end;',
  '  TRecs = array of TRec;',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'function ExitValue(const r: TRec): TRec;',
  'begin',
  '  try',
  '    Add(Result.x,1);',
  '    exit(r);',
  '  finally',
  '    Add(Result.x,2);',
  '  end;',
  'end;',
  'function NoExitValue: TRec;',
  'begin',
  '  Add(Result.x,1);',
  '  Add(Result.x,2);',
  'end;',
  'procedure ForIn(const a: TRecs);',
  'var',
  '  r: TRec;',
  '  i: longint;',
  'begin',
  '  for r in a do',
  '    i:=i+r.x;',
  '  Add(r.x,1);',
  '  Add(r.x,2);',
  'end;',
  'var r: TRec;',
  'begin',
  '  ExitValue(r);',
  '  NoExitValue;',
  '  ForIn(nil);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_ReplacedObject',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.ExitValue = function (r) {',
    '  var Result = $mod.TRec.$new();',
    '  $exit: {',
    '    try {',
    '      $mod.Add({',
    '        p: Result,',
    '        get: function () {',
    '            return this.p.x;',
    '          },',
    '        set: function (v) {',
    '            this.p.x = v;',
    '          }',
    '      }, 1);',
    '      Result = r;',
    '      break $exit;',
    '    } finally {',
    '      $mod.Add({',
    '        p: Result,',
    '        get: function () {',
    '            return this.p.x;',
    '          },',
    '        set: function (v) {',
    '            this.p.x = v;',
    '          }',
    '      }, 2);',
    '    };',
    '  };',
    '  return Result;',
    '};',
    'this.NoExitValue = function () {',
    '  var Result = $mod.TRec.$new();',
    '  var $ref = {',
    '    p: Result,',
    '    get: function () {',
    '        return this.p.x;',
    '      },',
    '    set: function (v) {',
    '        this.p.x = v;',
    '      }',
    '  };',
    '  $mod.Add($ref, 1);',
    '  $mod.Add($ref, 2);',
    '  return Result;',
    '};',
    'this.ForIn = function (a) {',
    '  var r = $mod.TRec.$new();',
    '  var i = 0;',
    '  for (var $in = a, $l = 0, $end = rtl.length($in) - 1; $l <= $end; $l++) {',
    '    r = $in[$l];',
    '    i = i + r.x;',
    '  };',
    '  if ($end >= 0) r = $mod.TRec.$clone(r);',
    '  $mod.Add({',
    '    p: r,',
    '    get: function () {',
    '        return this.p.x;',
    '      },',
    '    set: function (v) {',
    '        this.p.x = v;',
    '      }',
    '  }, 1);',
    '  $mod.Add({',
    '    p: r,',
    '    get: function () {',
    '        return this.p.x;',
    '      },',
    '    set: function (v) {',
    '        this.p.x = v;',
    '      }',
    '  }, 2);',
    '};',
    'this.r = this.TRec.$new();',
    '']),
    LinesToStr([
    '$mod.ExitValue($mod.r);',
    '$mod.NoExitValue();',
    '$mod.ForIn([]);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_PathAsm;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  'type',
  '  TObject = class F: longint; end;',
  'var g: longint;',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure DoIt(o: TObject);',
  'begin',
  '  Add(o.F,1);',
  '  asm',
  '  o = null;',
  '  end;',
  '  Add(o.F,2);',
  '  Add(g,1);',
  '  Add(g,2);',
  'end;',
  'begin',
  '  DoIt(nil);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_PathAsm',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.F = 0;',
    '  };',
    '  this.$final = function () {',
    '  };',
    '});',
    'this.g = 0;',
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.DoIt = function (o) {',
    '  $mod.Add({',
    '    p: o,',
    '    get: function () {',
    '        return this.p.F;',
    '      },',
    '    set: function (v) {',
    '        this.p.F = v;',
    '      }',
    '  }, 1);',
    '  o = null;',
    '  $mod.Add({',
    '    p: o,',
    '    get: function () {',
    '        return this.p.F;',
    '      },',
    '    set: function (v) {',
    '        this.p.F = v;',
    '      }',
    '  }, 2);',
    '  var $ref = {',
    '    p: $mod,',
    '    get: function () {',
    '        return this.p.g;',
    '      },',
    '    set: function (v) {',
    '        this.p.g = v;',
    '      }',
    '  };',
    '  $mod.Add($ref, 1);',
    '  $mod.Add($ref, 2);',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(null);',
    '']));
end;

procedure TTestOptimizations.TestOptShareRefs_Off;
begin
  StartProgram(false);
  Converter.Options:=Converter.Options+[coShareRefs];
  Add([
  '{$optimization JSShareRefs-}',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  '  a:=a+n;',
  'end;',
  'procedure DoIt(n: longint);',
  'begin',
  '  Add(n,1);',
  '  Add(n,2);',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_Off',
    LinesToStr([
    'this.Add = function (a, n) {',
    '  a.set(a.get() + n);',
    '};',
    'this.DoIt = function (n) {',
    '  $mod.Add({',
    '    get: function () {',
    '      return n;',
    '    },',
    '    set: function (v) {',
    '      n = v;',
    '    }',
    '  }, 1);',
    '  $mod.Add({',
    '    get: function () {',
    '      return n;',
    '    },',
    '    set: function (v) {',
    '      n = v;',
    '    }',
    '  }, 2);',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptCombineVars;
begin
  StartProgram(false);
  Add([
  '{$optimization JSCombineVars}',
  'function DoIt(n: longint): longint;',
  'var',
  '  i, j: longint;',
  '  s: string = ''a'';',
  '  function Sub: longint;',
  '  var k, l: longint;',
  '  begin',
  '    k:=1;',
  '    l:=2;',
  '    Result:=k+l+i;',
  '  end;',
  'begin',
  '  i:=n;',
  '  j:=Sub;',
  '  Result:=i+j;',
  '  s:=s+''b'';',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptCombineVars',
    LinesToStr([
    'this.DoIt = function (n) {',
    '  var Result = 0, i = 0, j = 0, s = "a";',
    '  function Sub() {',
    '    var Result = 0, k = 0, l = 0;',
    '    k = 1;',
    '    l = 2;',
    '    Result = k + l + i;',
    '    return Result;',
    '  };',
    '  i = n;',
    '  j = Sub();',
    '  Result = i + j;',
    '  s = s + "b";',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptCombineVars_Block;
begin
  StartProgram(false);
  Add([
  '{$optimization JSCombineVars}',
  '{$optimization JSShareRefs}',
  'type TRec = record x: longint; end;',
  'procedure Swap(var a,b: longint);',
  'begin',
  'end;',
  'function Get: TRec;',
  'begin',
  'end;',
  'procedure DoIt(n: longint);',
  'var i, j: longint;',
  'begin',
  '  with Get do i:=x;',
  '  if n>0 then',
  '    begin',
  '    Swap(i,j);',
  '    Swap(i,j);',
  '    end;',
  '  for i:=1 to n do ;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptCombineVars_Block',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'this.Swap = function (a, b) {',
    '};',
    'this.Get = function () {',
    '  var Result = $mod.TRec.$new();',
    '  return Result;',
    '};',
    'this.DoIt = function (n) {',
    '  var i = 0, j = 0, $with = $mod.Get();',
    '  i = $with.x;',
    '  if (n > 0) {',
    '    var $ref = {',
    '      get: function () {',
    '        return i;',
    '      },',
    '      set: function (v) {',
    '        i = v;',
    '      }',
    '    }, $ref1 = {',
    '      get: function () {',
    '        return j;',
    '      },',
    '      set: function (v) {',
    '        j = v;',
    '      }',
    '    };',
    '    $mod.Swap($ref, $ref1);',
    '    $mod.Swap($ref, $ref1);',
    '  };',
    '  for (var $l = 1, $end = n; $l <= $end; $l++) i = $l;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptCombineVars_Asm;
begin
  StartProgram(false);
  Add([
  '{$optimization JSCombineVars}',
  'procedure DoIt;',
  'var i: longint;',
  'begin',
  '  asm',
  '    var a = 1;',
  '    var b = 2;',
  '  end;',
  '  i:=1;',
  'end;',
  'begin',
  '  DoIt;',
  '']);
  ConvertProgram;
  CheckSource('TestOptCombineVars_Asm',
    LinesToStr([
    'this.DoIt = function () {',
    '  var i = 0;',
    '  var a = 1;',
    '  var b = 2;',
    '  i = 1;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestOptCombineVars_Off;
begin
  StartProgram(false);
  Converter.Options:=Converter.Options+[coCombineVars];
  Add([
  '{$optimization JSCombineVars-}',
  'procedure DoIt;',
  'var i, j: longint;',
  'begin',
  '  i:=1;',
  '  j:=i;',
  'end;',
  'begin',
  '  DoIt;',
  '']);
  ConvertProgram;
  CheckSource('TestOptCombineVars_Off',
    LinesToStr([
    'this.DoIt = function () {',
    '  var i = 0;',
    '  var j = 0;',
    '  i = 1;',
    '  j = i;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestOptSkipArrayClone_ReturnLocal;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSkipArrayClone}',
  'type',
  '  TDyn = array of longint;',
  '  TStat = array[0..2] of longint;',
  'function DynResult: TDyn;',
  'var a: TDyn;',
  'begin',
  '  SetLength(a,2);',
  '  Result:=a;',
  'end;',
  'function StatResult(b: TStat): TStat;',
  'begin',
  '  b[0]:=1;',
  '  Result:=b;',
  'end;',
  'function ExitTwice(n: longint): TStat;',
  'var a, b: TStat;',
  'begin',
  '  try',
  '    if n>0 then exit(a);',
  '  finally',
  '    b[0]:=1;',
  '  end;',
  '  exit(a);',
  'end;',
  'function Branches(n: longint): TStat;',
  'var a, b: TStat;',
  'begin',
  '  if n>0 then',
  '    Result:=a',
  '  else',
  '    begin',
  '    b[0]:=n;',
  '    Result:=b;',
  '    end;',
  'end;',
  'var s: TStat;',
  'begin',
  '  DynResult;',
  '  StatResult(s);',
  '  ExitTwice(1);',
  '  Branches(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptSkipArrayClone_ReturnLocal',
    LinesToStr([
    'this.DynResult = function () {',
    '  var Result = [];',
    '  var a = [];',
    '  a = rtl.arraySetLength(a, 0, 2);',
    '  Result = a;',
    '  return Result;',
    '};',
    'this.StatResult = function (b) {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  b[0] = 1;',
    '  Result = b;',
    '  return Result;',
    '};',
    'this.ExitTwice = function (n) {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  var a = rtl.arraySetLength(null, 0, 3);',
    '  var b = rtl.arraySetLength(null, 0, 3);',
    '  try {',
    '    if (n > 0) return a;',
    '  } finally {',
    '    b[0] = 1;',
    '  };',
    '  return a;',
    '  return Result;',
    '};',
    'this.Branches = function (n) {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  var a = rtl.arraySetLength(null, 0, 3);',
    '  var b = rtl.arraySetLength(null, 0, 3);',
    '  if (n > 0) {',
    '    Result = a}',
    '   else {',
    '    b[0] = n;',
    '    Result = b;',
    '  };',
    '  return Result;',
    '};',
    'this.s = rtl.arraySetLength(null, 0, 3);',
    '']),
    LinesToStr([
    '$mod.DynResult();',
    '$mod.StatResult($mod.s.slice(0));',
    '$mod.ExitTwice(1);',
    '$mod.Branches(1);',
    '']));
end;

procedure TTestOptimizations.TestOptSkipArrayClone_ReturnKeep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSSkipArrayClone}',
  '{$modeswitch anonymousfunctions}',
  'type',
  '  TDyn = array of longint;',
  '  TStat = array[0..2] of longint;',
  '  TProc = reference to procedure;',
  'var',
  '  g: TStat;',
  '  p: TProc;',
  'function NotLast: TStat;',
  'var a: TStat;',
  'begin',
  '  Result:=a;',
  '  a[0]:=1;',
  'end;',
  'function InLoop: TStat;',
  'var',
  '  a: TStat;',
  '  i: longint;',
  'begin',
  '  for i:=0 to 1 do',
  '    Result:=a;',
  'end;',
  'function InFinally: TStat;',
  'var a: TStat;',
  'begin',
  '  try',
  '    exit(a);',
  '  finally',
  '    a[0]:=1;',
  '  end;',
  'end;',
  'function Captured: TStat;',
  'var a: TStat;',
  'begin',
  '  p:=procedure begin a[0]:=1; end;',
  '  Result:=a;',
  'end;',
  'function HasAsm: TStat;',
  'var a: TStat;',
  'begin',
  '  asm',
  '  end;',
  '  Result:=a;',
  'end;',
  'function NotLocal(const c: TStat; n: longint): TStat;',
  'const k: TStat = (1,2,3);',
  'begin',
  '  if n=0 then exit(c);',
  '  if n=1 then exit(k);',
  '  Result:=g;',
  'end;',
  'begin',
  '  NotLast;',
  '  InLoop;',
  '  InFinally;',
  '  Captured;',
  '  HasAsm;',
  '  NotLocal(g,1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptSkipArrayClone_ReturnKeep',
    LinesToStr([
    'this.g = rtl.arraySetLength(null, 0, 3);',
    'this.p = null;',
    'this.NotLast = function () {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  var a = rtl.arraySetLength(null, 0, 3);',
    '  Result = a.slice(0);',
    '  a[0] = 1;',
    '  return Result;',
    '};',
    'this.InLoop = function () {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  var a = rtl.arraySetLength(null, 0, 3);',
    '  var i = 0;',
    '  for (i = 0; i <= 1; i++) Result = a.slice(0);',
    '  return Result;',
    '};',
    'this.InFinally = function () {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  var a = rtl.arraySetLength(null, 0, 3);',
    '  try {',
    '    return a.slice(0);',
    '  } finally {',
    '    a[0] = 1;',
    '  };',
    '  return Result;',
    '};',
    'this.Captured = function () {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  var a = rtl.arraySetLength(null, 0, 3);',
    '  $mod.p = function () {',
    '    a[0] = 1;',
    '  };',
    '  Result = a.slice(0);',
    '  return Result;',
    '};',
    'this.HasAsm = function () {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  var a = rtl.arraySetLength(null, 0, 3);',
    '  Result = a.slice(0);',
    '  return Result;',
    '};',
    'var k = [1, 2, 3];',
    'this.NotLocal = function (c, n) {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  if (n === 0) return c.slice(0);',
    '  if (n === 1) return k.slice(0);',
    '  Result = $mod.g.slice(0);',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.NotLast();',
    '$mod.InLoop();',
    '$mod.InFinally();',
    '$mod.Captured();',
    '$mod.HasAsm();',
    '$mod.NotLocal($mod.g, 1);',
    '']));
end;

procedure TTestOptimizations.TestOptSkipArrayClone_Temporary;
begin
  StartProgram(true,[supTObject]);
  Add([
  '{$optimization JSSkipArrayClone}',
  'type',
  '  TDyn = array of longint;',
  '  TStat = array[0..2] of longint;',
  '  TBird = class',
  '    FD: TDyn;',
  '    FS: TStat;',
  '    function GetD: TDyn;',
  '    function GetS: TStat;',
  '    function GetItems(i: longint): TDyn;',
  '    function GetA: TDyn; external name ''GetA'';',
  '    property D: TDyn read GetD;',
  '    property S: TStat read GetS;',
  '    property RD: TDyn read FD;',
  '    property A: TDyn read GetA;',
  '    property Items[i: longint]: TDyn read GetItems; default;',
  '  end;',
  '  TMatrix = array of TDyn;',
  '  TBox = class',
  '    function GetM: TMatrix;',
  '    property M: TMatrix read GetM;',
  '  end;',
  'function TBird.GetD: TDyn;',
  'begin',
  'end;',
  'function TBird.GetS: TStat;',
  'begin',
  'end;',
  'function TBird.GetItems(i: longint): TDyn;',
  'begin',
  'end;',
  'function TBox.GetM: TMatrix;',
  'begin',
  'end;',
  'procedure Run(d: TDyn; s: TStat);',
  'begin',
  'end;',
  'var',
  '  b: TBird;',
  '  x: TBox;',
  '  d: TDyn;',
  '  s: TStat;',
  '  ds: array of TStat;',
  'begin',
  '  d:=b.D;',
  '  s:=b.S;',
  '  d:=b[1];',
  '  d:=b.Items[2];',
  '  Run(b.D,b.S);',
  '  d:=concat(b.D);',
  '  ds:=[b.S,s];',
  '  d:=b.RD;',
  '  s:=b.FS;',
  '  d:=b.A;',
  '  d:=x.M[3];',
  '  d:=concat(b.RD);',
  '']);
  ConvertProgram;
  CheckSource('TestOptSkipArrayClone_Temporary',
    LinesToStr([
    'rtl.createClass(this, "TBird", pas.system.TObject, function () {',
    '  this.$init = function () {',
    '    pas.system.TObject.$init.call(this);',
    '    this.FD = [];',
    '    this.FS = rtl.arraySetLength(null, 0, 3);',
    '  };',
    '  this.$final = function () {',
    '    this.FD = undefined;',
    '    this.FS = undefined;',
    '    pas.system.TObject.$final.call(this);',
    '  };',
    '  this.GetD = function () {',
    '    var Result = [];',
    '    return Result;',
    '  };',
    '  this.GetS = function () {',
    '    var Result = rtl.arraySetLength(null, 0, 3);',
    '    return Result;',
    '  };',
    '  this.GetItems = function (i) {',
    '    var Result = [];',
    '    return Result;',
    '  };',
    '});',
    'rtl.createClass(this, "TBox", pas.system.TObject, function () {',
    '  this.GetM = function () {',
    '    var Result = [];',
    '    return Result;',
    '  };',
    '});',
    'this.Run = function (d, s) {',
    '};',
    'this.b = null;',
    'this.x = null;',
    'this.d = [];',
    'this.s = rtl.arraySetLength(null, 0, 3);',
    'this.ds = [];',
    '']),
    LinesToStr([
    '$mod.d = $mod.b.GetD();',
    '$mod.s = $mod.b.GetS();',
    '$mod.d = $mod.b.GetItems(1);',
    '$mod.d = $mod.b.GetItems(2);',
    '$mod.Run($mod.b.GetD(), $mod.b.GetS());',
    '$mod.d = $mod.b.GetD();',
    '$mod.ds = [$mod.b.GetS(), $mod.s.slice(0)];',
    '$mod.d = rtl.arrayRef($mod.b.FD);',
    '$mod.s = $mod.b.FS.slice(0);',
    '$mod.d = rtl.arrayRef($mod.b.GetA());',
    '$mod.d = rtl.arrayRef($mod.x.GetM()[3]);',
    '$mod.d = rtl.arrayRef($mod.b.FD);',
    '']));
end;

procedure TTestOptimizations.TestOptSkipArrayClone_RecordElement;
begin
  StartProgram(true,[supTObject]);
  Add([
  '{$optimization JSSkipArrayClone}',
  '{$modeswitch advancedrecords}',
  'type',
  '  TRec = record',
  '    x: longint;',
  '    function Me: TRec;',
  '  end;',
  '  TBird = class',
  '    function GetR: TRec;',
  '    function GetV: TRec; virtual;',
  '    property R: TRec read GetR;',
  '    property V: TRec read GetV;',
  '  end;',
  'var',
  '  g: TRec;',
  '  b: TBird;',
  '  a: array of TRec;',
  'function TRec.Me: TRec;',
  'begin',
  '  Result:=Self;',
  'end;',
  'function TBird.GetR: TRec;',
  'begin',
  'end;',
  'function TBird.GetV: TRec;',
  'begin',
  'end;',
  'function Get(n: longint): TRec;',
  'begin',
  '  Result.x:=n;',
  'end;',
  'function ExitVar: TRec;',
  'begin',
  '  exit(g);',
  'end;',
  'function HasAsm: TRec;',
  'begin',
  '  asm',
  '  end;',
  'end;',
  'function GetExt: TRec; external name ''GetExt'';',
  'begin',
  '  a:=[Get(1),g.Me,b.R];',
  '  a:=[g,TRec(g),a[0]];',
  '  a:=[ExitVar,HasAsm,b.V];',
  '  a:=[GetExt()];',
  '']);
  ConvertProgram;
  CheckSource('TestOptSkipArrayClone_RecordElement',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '  this.Me = function () {',
    '    var Result = $mod.TRec.$new();',
    '    Result.$assign(this);',
    '    return Result;',
    '  };',
    '});',
    'rtl.createClass(this, "TBird", pas.system.TObject, function () {',
    '  this.GetR = function () {',
    '    var Result = $mod.TRec.$new();',
    '    return Result;',
    '  };',
    '  this.GetV = function () {',
    '    var Result = $mod.TRec.$new();',
    '    return Result;',
    '  };',
    '});',
    'this.g = this.TRec.$new();',
    'this.b = null;',
    'this.a = [];',
    'this.Get = function (n) {',
    '  var Result = $mod.TRec.$new();',
    '  Result.x = n;',
    '  return Result;',
    '};',
    'this.ExitVar = function () {',
    '  var Result = $mod.TRec.$new();',
    '  return $mod.g;',
    '  return Result;',
    '};',
    'this.HasAsm = function () {',
    '  var Result = $mod.TRec.$new();',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.a = [$mod.Get(1), $mod.g.Me(), $mod.b.GetR()];',
    '$mod.a = [$mod.TRec.$clone($mod.g), $mod.TRec.$clone($mod.g), $mod.TRec.$clone($mod.a[0])];',
    '$mod.a = [$mod.TRec.$clone($mod.ExitVar()), $mod.TRec.$clone($mod.HasAsm()), $mod.TRec.$clone($mod.b.GetV())];',
    '$mod.a = [$mod.TRec.$clone(GetExt())];',
    '']));
end;

procedure TTestOptimizations.TestOptSkipArrayClone_Off;
begin
  StartProgram(false);
  Converter.Options:=Converter.Options+[coSkipArrayClone];
  Add([
  '{$optimization JSSkipArrayClone-}',
  'type',
  '  TDyn = array of longint;',
  '  TStat = array[0..2] of longint;',
  'function GetD: TDyn;',
  'var a: TDyn;',
  'begin',
  '  Result:=a;',
  'end;',
  'function GetS: TStat;',
  'var a: TStat;',
  'begin',
  '  exit(a);',
  'end;',
  'var d: TDyn;',
  'begin',
  '  d:=concat(GetD());',
  '  GetS;',
  '']);
  ConvertProgram;
  CheckSource('TestOptSkipArrayClone_Off',
    LinesToStr([
    'this.GetD = function () {',
    '  var Result = [];',
    '  var a = [];',
    '  Result = rtl.arrayRef(a);',
    '  return Result;',
    '};',
    'this.GetS = function () {',
    '  var Result = rtl.arraySetLength(null, 0, 3);',
    '  var a = rtl.arraySetLength(null, 0, 3);',
    '  return a.slice(0);',
    '  return Result;',
    '};',
    'this.d = [];',
    '']),
    LinesToStr([
    '$mod.d = rtl.arrayRef($mod.GetD());',
    '$mod.GetS();',
    '']));
end;

procedure TTestOptimizations.TestOptOmitConstants;
begin
  StartProgram(false);
  Add([
  '{$optimization JSOmitConstants}',
  'type TColor = (red,green);',
  'const',
  '  Int = 2;',
  '  Neg = -Int;',
  '  Fl = 1.5;',
  '  Yes = true;',
  '  Ptr = nil;',
  '  Col = green;',
  '  Str = ''abc'';',
  '  Cols = [red];',
  '  Typed: longint = 7;',
  '  Arr: array[0..Int] of longint = (Int,Neg,5);',
  '{$writeableconst off}',
  '  ReadOnly: longint = 8;',
  'function DoIt(n: longint = Int): longint;',
  'const',
  '  Loc = 9;',
  '  LocTyped: longint = 10;',
  '  LocStr = ''loc'';',
  'begin',
  '  Result:=Loc+LocTyped+ReadOnly;',
  '  if LocStr=Str then ;',
  'end;',
  'var',
  '  d: double;',
  '  c: TColor;',
  '  p: pointer;',
  '  s: string;',
  'begin',
  '  if Yes then d:=Fl;',
  '  c:=Col;',
  '  p:=Ptr;',
  '  s:=Str;',
  '  if c in Cols then ;',
  '  Typed:=Neg;',
  '  Typed:=Arr[Int];',
  '  DoIt;',
  '']);
  ConvertProgram;
  CheckSource('TestOptOmitConstants',
    LinesToStr([
    'this.TColor = {',
    '  "0": "red",',
    '  red: 0,',
    '  "1": "green",',
    '  green: 1',
    '};',
    'this.Str = "abc";',
    'this.Cols = rtl.createSet(this.TColor.red);',
    'this.Typed = 7;',
    'this.Arr = [2, -2, 5];',
    'var LocStr = "loc";',
    'this.DoIt = function (n) {',
    '  var Result = 0;',
    '  Result = 9 + 10 + 8;',
    '  if (LocStr === $mod.Str) ;',
    '  return Result;',
    '};',
    'this.d = 0.0;',
    'this.c = 0;',
    'this.p = null;',
    'this.s = "";',
    '']),
    LinesToStr([
    'if (true) $mod.d = 1.5;',
    '$mod.c = $mod.TColor.green;',
    '$mod.p = null;',
    '$mod.s = $mod.Str;',
    'if ($mod.c in $mod.Cols) ;',
    '$mod.Typed = -2;',
    '$mod.Typed = $mod.Arr[2];',
    '$mod.DoIt(2);',
    '']));
end;

procedure TTestOptimizations.TestOptOmitConstants_Members;
begin
  StartProgram(false,[supTObject]);
  Add([
  '{$optimization JSOmitConstants}',
  '{$modeswitch advancedrecords}',
  '{$modeswitch typehelpers}',
  'type',
  '  THelper = type helper for longint',
  '    procedure Run;',
  '  end;',
  '  TRec = record',
  '    const CR = 1;',
  '    var x: longint;',
  '  end;',
  '  TObject = class',
  '  public',
  '    const CA = 2;',
  '    const CS = ''a'';',
  '    const CT: longint = 3;',
  '  end;',
  'procedure THelper.Run;',
  'begin',
  'end;',
  'var',
  '  o: TObject;',
  '  r: TRec;',
  '  s: string;',
  'begin',
  '  r.x:=r.CR+TObject.CA+o.CT;',
  '  s:=o.CS;',
  '  TObject.CA.Run;',
  '  with o do CA.Run;',
  '']);
  ConvertProgram;
  CheckSource('TestOptOmitConstants_Members',
    LinesToStr([
    'rtl.createHelper(this, "THelper", null, function () {',
    '  this.Run = function () {',
    '  };',
    '});',
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '}, true);',
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.CS = "a";',
    '  this.CT = 3;',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '});',
    'this.o = null;',
    'this.r = this.TRec.$new();',
    'this.s = "";',
    '']),
    LinesToStr([
    '$mod.r.x = 1 + 2 + $mod.o.CT;',
    '$mod.s = $mod.o.CS;',
    '$mod.THelper.Run.call({',
    '  a: 2,',
    '  get: function () {',
    '      return this.a;',
    '    },',
    '  set: function (v) {',
    '      this.a = v;',
    '    }',
    '});',
    'var $with = $mod.o;',
    '$mod.THelper.Run.call({',
    '  a: 2,',
    '  get: function () {',
    '      return this.a;',
    '    },',
    '  set: function (v) {',
    '      this.a = v;',
    '    }',
    '});',
    '']));
end;

procedure TTestOptimizations.TestOptOmitConstants_Asm;
begin
  StartProgram(false);
  Add([
  '{$optimization JSOmitConstants}',
  'const',
  '  InBody = 1;',
  '  InProc = 2;',
  '  InMain = 3;',
  '  Quoted = 4;',
  '  inbodY2 = 5;',
  '  None = 6;',
  'function Pure: longint; assembler;',
  'asm',
  '  return $mod.InProc;',
  'end;',
  'function DoIt: longint;',
  'const Loc = 7;',
  'begin',
  '  Result:=InBody+InProc+InMain+Quoted+inbodY2+None+Loc;',
  '  if Result>0 then',
  '    asm',
  '    Result = $mod.InBody+Loc+$mod["Quoted"]+InBodY2;',
  '    end;',
  'end;',
  'begin',
  '  Pure;',
  '  DoIt;',
  '  asm',
  '  DoLog($mod.InMain);',
  '  end;',
  '']);
  ConvertProgram;
  CheckSource('TestOptOmitConstants_Asm',
    LinesToStr([
    'this.InBody = 1;',
    'this.InProc = 2;',
    'this.InMain = 3;',
    'this.Quoted = 4;',
    'this.Pure = function () {',
    '  return $mod.InProc;',
    '};',
    'var Loc = 7;',
    'this.DoIt = function () {',
    '  var Result = 0;',
    '  Result = 1 + 2 + 3 + 4 + 5 + 6 + 7;',
    '  if (Result > 0) Result = $mod.InBody+Loc+$mod["Quoted"]+InBodY2;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.Pure();',
    '$mod.DoIt();',
    'DoLog($mod.InMain);',
    '']));
end;

procedure TTestOptimizations.TestOptOmitConstants_Unit;
begin
  StartUnit(false,[supTObject]);
  Add([
  '{$optimization JSOmitConstants}',
  'interface',
  'const Pub = 1;',
  'type',
  '  TObject = class',
  '  private',
  '    const CPriv = 2;',
  '  public',
  '    const CPub = 3;',
  '    function Get: longint;',
  '  end;',
  'implementation',
  'const Impl = 4;',
  'function TObject.Get: longint;',
  'begin',
  '  Result:=Pub+CPriv+CPub+Impl;',
  'end;',
  '']);
  ConvertUnit;
  CheckSource('TestOptOmitConstants_Unit',
    LinesToStr([
    'this.Pub = 1;',
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.CPub = 3;',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.Get = function () {',
    '    var Result = 0;',
    '    Result = 1 + 2 + 3 + 4;',
    '    return Result;',
    '  };',
    '});',
    '']),
    '');
end;

procedure TTestOptimizations.TestOptOmitConstants_LibraryExport;
begin
  StartLibrary(false);
  Add([
  '{$optimization JSOmitConstants}',
  'const',
  '  Two = 2;',
  '  Three = 3;',
  'procedure Run(n: longint = Three);',
  'begin',
  'end;',
  'exports',
  '  Two, Run;',
  'begin',
  '  Run;',
  '']);
  ConvertLibrary;
  CheckSource('TestOptOmitConstants_LibraryExport',
    LinesToStr([
    'this.Two = 2;',
    'this.Run = function (n) {',
    '};',
    '']),
    LinesToStr([
    '$mod.Run(3);',
    '']));
end;

procedure TTestOptimizations.TestOptOmitConstants_Off;
begin
  StartProgram(false);
  Converter.Options:=Converter.Options+[coOmitConstants];
  Add([
  '{$optimization JSOmitConstants-}',
  'const Two = 2;',
  'var i: longint;',
  'begin',
  '  i:=Two;',
  '']);
  ConvertProgram;
  CheckSource('TestOptOmitConstants_Off',
    LinesToStr([
    'this.Two = 2;',
    'this.i = 0;',
    '']),
    LinesToStr([
    '$mod.i = 2;',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  'type',
  '  TInts = array of longint;',
  '  TStat = array[0..1] of longint;',
  '  TSet = set of byte;',
  '  TObject = class end;',
  'procedure DoIt(a: longint; const s: TStat; const m: TSet);',
  'var',
  '  i, j: longint;',
  '  k: longint = 3;',
  '  Str: string;',
  '  Arr: TInts;',
  '  Stat: TStat;',
  '  o: TObject;',
  '  n: TSet;',
  'begin',
  '  i:=a;',
  '  j:=i*2;',
  '  i:=j;',
  '  k:=k+i;',
  '  Str:=''a'';',
  '  Arr:=[i,j];',
  '  Stat:=s;',
  '  if a>1 then',
  '    o:=nil;',
  '  n:=m;',
  'end;',
  'function Get(a: longint): longint;',
  'var',
  '  i: longint;',
  'begin',
  '  Result:=a;',
  '  i:=Result+1;',
  '  Result:=Result+i;',
  'end;',
  'generic function Gen<T>(a: T): T;',
  'var',
  '  v: T;',
  'begin',
  '  v:=a;',
  '  Result:=v;',
  'end;',
  'var',
  '  st: TStat;',
  'begin',
  '  DoIt(1,st,[]);',
  '  Get(2);',
  '  specialize Gen<word>(3);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '});',
    'this.DoIt = function (a, s, m) {',
    '  var k = 3;',
    '  var o;',
    '  var i = a;',
    '  var j = i * 2;',
    '  i = j;',
    '  k = k + i;',
    '  var Str = "a";',
    '  var Arr = [i, j];',
    '  var Stat = s.slice(0);',
    '  if (a > 1) o = null;',
    '  var n = rtl.refSet(m);',
    '};',
    'this.Get = function (a) {',
    '  var Result = a;',
    '  var i = Result + 1;',
    '  Result = Result + i;',
    '  return Result;',
    '};',
    'this.st = rtl.arraySetLength(null, 0, 2);',
    'this.Gen$G1 = function (a) {',
    '  var v = a;',
    '  var Result = v;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1, $mod.st, {});',
    '$mod.Get(2);',
    '$mod.Gen$G1(3);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  'type',
  '  TRec = record x: longint; end;',
  'procedure Swap2(var a: longint);',
  'begin',
  'end;',
  'procedure DoIt(b: boolean);',
  'var',
  '  ReadFirst, Own, InIf, InTry, ByRef, InLoop, InWith, i: longint;',
  '  Rec, Rec2: TRec;',
  '  Base: longint;',
  '  Alias: longint absolute Base;',
  'begin',
  '  if ReadFirst=1 then ;',
  '  ReadFirst:=1;',
  '  Own:=Own+1;',
  '  if b then',
  '    InIf:=2;',
  '  InIf:=3;',
  '  try',
  '    InTry:=4;',
  '  finally',
  '    InTry:=5;',
  '  end;',
  '  Swap2(ByRef);',
  '  ByRef:=6;',
  '  for i:=1 to 2 do',
  '    InLoop:=i;',
  '  i:=7;',
  '  InLoop:=8;',
  '  with Rec do',
  '    InWith:=x;',
  '  InWith:=9;',
  '  Rec2:=Rec;',
  '  Base:=10;',
  '  Alias:=11;',
  'end;',
  'begin',
  '  DoIt(true);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_Keep',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'this.Swap2 = function (a) {',
    '};',
    'this.DoIt = function (b) {',
    '  var ReadFirst = 0;',
    '  var Own = 0;',
    '  var InIf;',
    '  var InTry = 0;',
    '  var ByRef = 0;',
    '  var InLoop = 0;',
    '  var InWith;',
    '  var Rec = $mod.TRec.$new();',
    '  var Rec2 = $mod.TRec.$new();',
    '  var Base = 0;',
    '  if (ReadFirst === 1) ;',
    '  ReadFirst = 1;',
    '  Own = Own + 1;',
    '  if (b) InIf = 2;',
    '  InIf = 3;',
    '  try {',
    '    InTry = 4;',
    '  } finally {',
    '    InTry = 5;',
    '  };',
    '  $mod.Swap2({',
    '    get: function () {',
    '        return ByRef;',
    '      },',
    '    set: function (v) {',
    '        ByRef = v;',
    '      }',
    '  });',
    '  ByRef = 6;',
    '  for (var i = 1; i <= 2; i++) InLoop = i;',
    '  i = 7;',
    '  InLoop = 8;',
    '  InWith = Rec.x;',
    '  InWith = 9;',
    '  Rec2.$assign(Rec);',
    '  Base = 10;',
    '  Base = 11;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(true);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_Exit;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  'function Plain(a: longint): longint;',
  'begin',
  '  if a>1 then exit;',
  '  Result:=a;',
  '  Result:=Result+1;',
  'end;',
  'function WithValue(a: longint): longint;',
  'begin',
  '  if a>1 then exit(3);',
  '  Result:=a;',
  '  Result:=Result+1;',
  'end;',
  'function InFinally(a: longint): longint;',
  'var',
  '  i: longint;',
  'begin',
  '  i:=a;',
  '  Result:=i;',
  '  try',
  '    if a>1 then exit;',
  '  finally',
  '    Result:=Result+i;',
  '  end;',
  'end;',
  'begin',
  '  Plain(1);',
  '  WithValue(1);',
  '  InFinally(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_Exit',
    LinesToStr([
    'this.Plain = function (a) {',
    '  var Result = 0;',
    '  if (a > 1) return Result;',
    '  Result = a;',
    '  Result = Result + 1;',
    '  return Result;',
    '};',
    'this.WithValue = function (a) {',
    '  if (a > 1) return 3;',
    '  var Result = a;',
    '  Result = Result + 1;',
    '  return Result;',
    '};',
    'this.InFinally = function (a) {',
    '  $exit: {',
    '    var i = a;',
    '    var Result = i;',
    '    try {',
    '      if (a > 1) break $exit;',
    '    } finally {',
    '      Result = Result + i;',
    '    };',
    '  };',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.Plain(1);',
    '$mod.WithValue(1);',
    '$mod.InFinally(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_NestedProc;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  'type',
  '  TFunc = reference to function: longint;',
  'function DoIt(a: longint): longint;',
  'var',
  '  Used, Own: longint;',
  '  function Sub: longint;',
  '  var',
  '    i: longint;',
  '  begin',
  '    i:=Used;',
  '    Used:=i+1;',
  '    Result:=i;',
  '  end;',
  'begin',
  '  Used:=a;',
  '  Own:=Sub;',
  '  Result:=Own+Used;',
  'end;',
  'function Anonymous(a: longint): longint;',
  'var',
  '  Early, Late: longint;',
  '  f, g: TFunc;',
  'begin',
  '  f:=function: longint',
  '    begin',
  '      Early:=Early+1;',
  '      Result:=Early;',
  '    end;',
  '  Early:=a;',
  '  Late:=a;',
  '  g:=function: longint',
  '    var',
  '      i: longint;',
  '    begin',
  '      i:=Late;',
  '      Result:=i;',
  '    end;',
  '  Result:=f()+g();',
  'end;',
  'begin',
  '  DoIt(1);',
  '  Anonymous(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_NestedProc',
    LinesToStr([
    'this.DoIt = function (a) {',
    '  var Used = 0;',
    '  function Sub() {',
    '    var i = Used;',
    '    Used = i + 1;',
    '    var Result = i;',
    '    return Result;',
    '  };',
    '  Used = a;',
    '  var Own = Sub();',
    '  var Result = Own + Used;',
    '  return Result;',
    '};',
    'this.Anonymous = function (a) {',
    '  var Early = 0;',
    '  var f = function () {',
    '    Early = Early + 1;',
    '    var Result = Early;',
    '    return Result;',
    '  };',
    '  Early = a;',
    '  var Late = a;',
    '  var g = function () {',
    '    var i = Late;',
    '    var Result = i;',
    '    return Result;',
    '  };',
    '  var Result = f() + g();',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '$mod.Anonymous(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_Asm;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  'procedure DoIt(a: longint);',
  'var',
  '  i: longint;',
  'begin',
  '  i:=a;',
  '  asm',
  '  i = 2;',
  '  end;',
  'end;',
  'procedure DoNested(a: longint);',
  'var',
  '  i: longint;',
  '  procedure Sub;',
  '  begin',
  '    asm',
  '    i = 2;',
  '    end;',
  '  end;',
  'begin',
  '  i:=a;',
  '  Sub;',
  'end;',
  'begin',
  '  DoIt(1);',
  '  DoNested(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_Asm',
    LinesToStr([
    'this.DoIt = function (a) {',
    '  var i = 0;',
    '  i = a;',
    '  i = 2;',
    '};',
    'this.DoNested = function (a) {',
    '  var i = 0;',
    '  function Sub() {',
    '    i = 2;',
    '  };',
    '  i = a;',
    '  Sub();',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '$mod.DoNested(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_COMInterface;
begin
  StartProgram(true,[supTInterfacedObject]);
  Add([
  '{$optimization JSInitVars}',
  '',
  '{$interfaces com}',
  'type',
  '  IBird = interface',
  '    procedure Fly;',
  '  end;',
  'procedure DoIt(a: IBird; n: longint);',
  'var',
  '  i: longint;',
  '  b: IBird;',
  'begin',
  '  i:=n;',
  '  b:=a;',
  '  if i>1 then b.Fly;',
  'end;',
  'begin',
  '  DoIt(nil,1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_COMInterface',
    LinesToStr([
    'rtl.createInterface(this, "IBird", "{43FBDEF6-BCEE-3E1B-AA85-F16786D85B07}", ["Fly"], pas.system.IUnknown);',
    'this.DoIt = function (a, n) {',
    '  var b = null;',
    '  rtl._AddRef(a);',
    '  try {',
    '    var i = n;',
    '    b = rtl.setIntfL(b, a);',
    '    if (i > 1) b.Fly();',
    '  } finally {',
    '    rtl._Release(a);',
    '    rtl._Release(b);',
    '  };',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(null, 1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_CombineVars;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  '{$optimization JSCombineVars}',
  '{$optimization JSDirectReturn}',
  '{$optimization JSShareRefs}',
  'procedure Fill(var a: longint);',
  'begin',
  'end;',
  'function DoIt(a: longint): longint;',
  'var',
  '  c, i, j, k, l: longint;',
  'begin',
  '  i:=a;',
  '  j:=i;',
  '  Fill(i);',
  '  Fill(i);',
  '  k:=j;',
  '  l:=k;',
  '  if l>1 then',
  '    c:=l;',
  '  Result:=c+i;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_CombineVars',
    LinesToStr([
    'this.Fill = function (a) {',
    '};',
    'this.DoIt = function (a) {',
    '  var c = 0, i = a, j = i, $ref = {',
    '    get: function () {',
    '        return i;',
    '      },',
    '    set: function (v) {',
    '        i = v;',
    '      }',
    '  };',
    '  $mod.Fill($ref);',
    '  $mod.Fill($ref);',
    '  var k = j, l = k;',
    '  if (l > 1) c = l;',
    '  return c + i;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_RangeCheck;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  '{$R+}',
  'function DoIt(a: longint): byte;',
  'var',
  '  b: byte;',
  'begin',
  '  b:=a;',
  '  Result:=b;',
  '  if a>1 then exit;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_RangeCheck',
    LinesToStr([
    'this.DoIt = function (a) {',
    '  rtl.rc(a, -2147483648, 2147483647);',
    '  var b = rtl.rc(a, 0, 255);',
    '  var Result = rtl.rc(b, 0, 255);',
    '  if (a > 1) return Result;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_ForLoop;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  'type',
  '  TRec = record x: longint; end;',
  '  TSet = set of 0..5;',
  'procedure Run(n: longint; const Arr: array of TRec; const s: TSet);',
  'var',
  '  ConstRange, OnlyLoops, Inner, InBranch, Later, OwnEnd, InSet: longint;',
  '  r: TRec;',
  'begin',
  '  for ConstRange:=1 to 3 do ;',
  '  n:=ConstRange;',
  '  for OnlyLoops:=1 to n do ;',
  '  for OnlyLoops:=n downto 1 do',
  '    for Inner:=OnlyLoops to n do ;',
  '  if n>1 then',
  '    for InBranch:=1 to n do ;',
  '  for Later:=1 to n do ;',
  '  if Later>1 then ;',
  '  for OwnEnd:=1 to OwnEnd do ;',
  '  for r in Arr do',
  '    n:=r.x;',
  '  for InSet in s do',
  '    n:=InSet;',
  'end;',
  'begin',
  '  Run(1,[],[]);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_ForLoop',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'this.Run = function (n, Arr, s) {',
    '  var Later = 0;',
    '  var OwnEnd = 0;',
    '  for (var ConstRange = 1; ConstRange <= 3; ConstRange++) ;',
    '  n = ConstRange;',
    '  for (var $l = 1, $end = n; $l <= $end; $l++) var OnlyLoops = $l;',
    '  for (var $l1 = n; $l1 >= 1; $l1--) {',
    '    OnlyLoops = $l1;',
    '    for (var $l2 = OnlyLoops, $end1 = n; $l2 <= $end1; $l2++) var Inner = $l2;',
    '  };',
    '  if (n > 1) for (var $l3 = 1, $end2 = n; $l3 <= $end2; $l3++) var InBranch = $l3;',
    '  for (var $l4 = 1, $end3 = n; $l4 <= $end3; $l4++) Later = $l4;',
    '  if (Later > 1) ;',
    '  for (var $l5 = 1, $end4 = OwnEnd; $l5 <= $end4; $l5++) OwnEnd = $l5;',
    '  for (var $in = Arr, $l6 = 0, $end5 = rtl.length($in) - 1; $l6 <= $end5; $l6++) {',
    '    var r = $in[$l6];',
    '    n = r.x;',
    '  };',
    '  if ($end5 >= 0) r = $mod.TRec.$clone(r);',
    '  for (var $l7 in s) {',
    '    var InSet = +$l7;',
    '    n = InSet;',
    '  };',
    '};',
    '']),
    LinesToStr([
    '$mod.Run(1, [], {});',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_Block;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  'procedure Run(n: longint);',
  'var',
  '  Single, TwoBlocks, ReadFirst, InTry, InHandler, InExcept, InUntil, AfterContinue: longint;',
  'begin',
  '  while n>0 do',
  '    begin',
  '    Single:=n;',
  '    n:=Single-1;',
  '    if ReadFirst>1 then ;',
  '    ReadFirst:=n;',
  '    end;',
  '  if n>1 then',
  '    begin',
  '    TwoBlocks:=1;',
  '    n:=TwoBlocks;',
  '    end',
  '  else',
  '    begin',
  '    TwoBlocks:=2;',
  '    n:=TwoBlocks;',
  '    end;',
  '  try',
  '    InTry:=n;',
  '    n:=InTry;',
  '    InHandler:=n;',
  '  except',
  '    n:=InHandler;',
  '    InExcept:=n;',
  '    n:=InExcept;',
  '  end;',
  '  repeat',
  '    InUntil:=n;',
  '    if n=1 then continue;',
  '    AfterContinue:=n;',
  '  until InUntil=AfterContinue;',
  'end;',
  'begin',
  '  Run(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_Block',
    LinesToStr([
    'this.Run = function (n) {',
    '  var TwoBlocks;',
    '  var ReadFirst = 0;',
    '  var InHandler = 0;',
    '  var AfterContinue = 0;',
    '  while (n > 0) {',
    '    var Single = n;',
    '    n = Single - 1;',
    '    if (ReadFirst > 1) ;',
    '    ReadFirst = n;',
    '  };',
    '  if (n > 1) {',
    '    TwoBlocks = 1;',
    '    n = TwoBlocks;',
    '  } else {',
    '    TwoBlocks = 2;',
    '    n = TwoBlocks;',
    '  };',
    '  try {',
    '    var InTry = n;',
    '    n = InTry;',
    '    InHandler = n;',
    '  } catch ($e) {',
    '    n = InHandler;',
    '    var InExcept = n;',
    '    n = InExcept;',
    '  };',
    '  do {',
    '    var InUntil = n;',
    '    if (n === 1) continue;',
    '    AfterContinue = n;',
    '  } while (!(InUntil === AfterContinue));',
    '};',
    '']),
    LinesToStr([
    '$mod.Run(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_BlockAnonymous;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  'type',
  '  TProc = reference to procedure;',
  'procedure Run(n: longint);',
  'var',
  '  Outer, OuterLoop: longint;',
  '  p: TProc;',
  'begin',
  '  p:=procedure',
  '    var',
  '      i, j: longint;',
  '    begin',
  '      Outer:=n;',
  '      n:=Outer;',
  '      for OuterLoop:=1 to n do ;',
  '      for i:=1 to n do',
  '        begin',
  '        j:=i;',
  '        n:=j;',
  '        end;',
  '    end;',
  '  p();',
  'end;',
  'begin',
  '  Run(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_BlockAnonymous',
    LinesToStr([
    'this.Run = function (n) {',
    '  var Outer = 0;',
    '  var OuterLoop = 0;',
    '  var p = function () {',
    '    Outer = n;',
    '    n = Outer;',
    '    for (var $l = 1, $end = n; $l <= $end; $l++) OuterLoop = $l;',
    '    for (var $l1 = 1, $end1 = n; $l1 <= $end1; $l1++) {',
    '      var i = $l1;',
    '      var j = i;',
    '      n = j;',
    '    };',
    '  };',
    '  p();',
    '};',
    '']),
    LinesToStr([
    '$mod.Run(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_ForLoopCombineVars;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  '',
  '{$optimization JSCombineVars}',
  'procedure Run(n: longint);',
  'var',
  '  i, j, k: longint;',
  'begin',
  '  for i:=1 to n do',
  '    begin',
  '    j:=i;',
  '    k:=j;',
  '    n:=k;',
  '    end;',
  'end;',
  'begin',
  '  Run(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_ForLoopCombineVars',
    LinesToStr([
    'this.Run = function (n) {',
    '  for (var $l = 1, $end = n; $l <= $end; $l++) {',
    '    var i = $l, j = i, k = j;',
    '    n = k;',
    '  };',
    '};',
    '']),
    LinesToStr([
    '$mod.Run(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_Branches;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  'type',
  '  TRec = record x: longint; end;',
  'procedure DoIt(n: longint; const r: TRec);',
  'var',
  '  InIf, InCase, InWith, InBegin, NoElse, Twice: longint;',
  '  Str: string;',
  'begin',
  '  if n=1 then',
  '    InIf:=1',
  '  else if n=2 then',
  '    begin',
  '    n:=3;',
  '    InIf:=n;',
  '    end',
  '  else',
  '    InIf:=4;',
  '  case n of',
  '  1: InCase:=InIf;',
  '  2: begin InCase:=5; InCase:=InCase+1; end;',
  '  else',
  '    InCase:=6;',
  '  end;',
  '  with r do',
  '    InWith:=x;',
  '  begin',
  '    InBegin:=InWith;',
  '  end;',
  '  if n=InBegin then',
  '    NoElse:=7;',
  '  NoElse:=InCase;',
  '  if n=NoElse then',
  '    begin',
  '    Twice:=8;',
  '    n:=Twice;',
  '    end;',
  '  if n=9 then',
  '    begin',
  '    Twice:=9;',
  '    n:=Twice;',
  '    end;',
  '  if n>1 then',
  '    Str:=''a''',
  '  else',
  '    Str:=''b'';',
  '  if Str=''c'' then ;',
  'end;',
  'var r: TRec;',
  'begin',
  '  DoIt(1,r);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_Branches',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'this.DoIt = function (n, r) {',
    '  var InIf;',
    '  var InCase;',
    '  var InWith;',
    '  var InBegin;',
    '  var NoElse;',
    '  var Twice;',
    '  var Str;',
    '  if (n === 1) {',
    '    InIf = 1}',
    '   else if (n === 2) {',
    '    n = 3;',
    '    InIf = n;',
    '  } else InIf = 4;',
    '  var $tmp = n;',
    '  if ($tmp === 1) {',
    '    InCase = InIf}',
    '   else if ($tmp === 2) {',
    '    InCase = 5;',
    '    InCase = InCase + 1;',
    '  } else {',
    '    InCase = 6;',
    '  };',
    '  InWith = r.x;',
    '  InBegin = InWith;',
    '  if (n === InBegin) NoElse = 7;',
    '  NoElse = InCase;',
    '  if (n === NoElse) {',
    '    Twice = 8;',
    '    n = Twice;',
    '  };',
    '  if (n === 9) {',
    '    Twice = 9;',
    '    n = Twice;',
    '  };',
    '  if (n > 1) {',
    '    Str = "a"}',
    '   else Str = "b";',
    '  if (Str === "c") ;',
    '};',
    'this.r = this.TRec.$new();',
    '']),
    LinesToStr([
    '$mod.DoIt(1, $mod.r);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_BranchesKeep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  'procedure Change(var a: longint);',
  'begin',
  'end;',
  'procedure DoIt(n: longint);',
  'var',
  '  NoElse, NoCaseElse, InCond, InValue, ByRef, InLoop, InTry: longint;',
  'begin',
  '  if n=1 then NoElse:=1;',
  '  case n of',
  '  1: NoCaseElse:=1;',
  '  2: NoCaseElse:=2;',
  '  end;',
  '  if InCond=1 then InCond:=2 else InCond:=3;',
  '  if n=2 then InValue:=InValue+1 else InValue:=3;',
  '  if n=3 then Change(ByRef) else ByRef:=4;',
  '  while n>4 do InLoop:=n;',
  '  try',
  '    InTry:=5;',
  '  except',
  '  end;',
  '  n:=NoElse+NoCaseElse+InCond+InValue+ByRef+InLoop+InTry;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_BranchesKeep',
    LinesToStr([
    'this.Change = function (a) {',
    '};',
    'this.DoIt = function (n) {',
    '  var NoElse = 0;',
    '  var NoCaseElse = 0;',
    '  var InCond = 0;',
    '  var InValue = 0;',
    '  var ByRef = 0;',
    '  var InLoop = 0;',
    '  var InTry = 0;',
    '  if (n === 1) NoElse = 1;',
    '  var $tmp = n;',
    '  if ($tmp === 1) {',
    '    NoCaseElse = 1}',
    '   else if ($tmp === 2) NoCaseElse = 2;',
    '  if (InCond === 1) {',
    '    InCond = 2}',
    '   else InCond = 3;',
    '  if (n === 2) {',
    '    InValue = InValue + 1}',
    '   else InValue = 3;',
    '  if (n === 3) {',
    '    $mod.Change({',
    '      get: function () {',
    '          return ByRef;',
    '        },',
    '      set: function (v) {',
    '          ByRef = v;',
    '        }',
    '    })}',
    '   else ByRef = 4;',
    '  while (n > 4) InLoop = n;',
    '  try {',
    '    InTry = 5;',
    '  } catch ($e) {',
    '  };',
    '  n = NoElse + NoCaseElse + InCond + InValue + ByRef + InLoop + InTry;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_BranchesExit;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  'function AllSet(n: longint): longint;',
  'begin',
  '  if n=1 then',
  '    Result:=1',
  '  else if n=2 then',
  '    begin',
  '    Result:=2;',
  '    exit;',
  '    end',
  '  else',
  '    exit(3);',
  '  Result:=Result+1;',
  'end;',
  'function NotSet(n: longint): longint;',
  'begin',
  '  if n=1 then',
  '    Result:=1;',
  'end;',
  'function PlainExit(n: longint): longint;',
  'begin',
  '  if n=1 then',
  '    Result:=1',
  '  else',
  '    exit;',
  '  Result:=Result+1;',
  'end;',
  'function Loop(n: longint): longint;',
  'var',
  '  i, j: longint;',
  'begin',
  '  Result:=0;',
  '  for i:=1 to n do',
  '    begin',
  '    if i=2 then',
  '      j:=i',
  '    else if i=3 then',
  '      continue',
  '    else',
  '      break;',
  '    Result:=Result+j;',
  '    end;',
  'end;',
  'begin',
  '  AllSet(1);',
  '  NotSet(1);',
  '  PlainExit(1);',
  '  Loop(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_BranchesExit',
    LinesToStr([
    'this.AllSet = function (n) {',
    '  var Result;',
    '  if (n === 1) {',
    '    Result = 1}',
    '   else if (n === 2) {',
    '    Result = 2;',
    '    return Result;',
    '  } else return 3;',
    '  Result = Result + 1;',
    '  return Result;',
    '};',
    'this.NotSet = function (n) {',
    '  var Result = 0;',
    '  if (n === 1) Result = 1;',
    '  return Result;',
    '};',
    'this.PlainExit = function (n) {',
    '  var Result = 0;',
    '  if (n === 1) {',
    '    Result = 1}',
    '   else return Result;',
    '  Result = Result + 1;',
    '  return Result;',
    '};',
    'this.Loop = function (n) {',
    '  var j;',
    '  var Result = 0;',
    '  for (var $l = 1, $end = n; $l <= $end; $l++) {',
    '    var i = $l;',
    '    if (i === 2) {',
    '      j = i}',
    '     else if (i === 3) {',
    '      continue}',
    '     else break;',
    '    Result = Result + j;',
    '  };',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.AllSet(1);',
    '$mod.NotSet(1);',
    '$mod.PlainExit(1);',
    '$mod.Loop(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_BranchesRepeat;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  'procedure DoIt(n: longint);',
  'var',
  '  InUntil, Skipped: longint;',
  'begin',
  '  repeat',
  '    if n=1 then InUntil:=1 else InUntil:=2;',
  '  until InUntil=1;',
  '  repeat',
  '    if n=2 then continue else Skipped:=3;',
  '  until Skipped=3;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_BranchesRepeat',
    LinesToStr([
    'this.DoIt = function (n) {',
    '  var InUntil;',
    '  var Skipped = 0;',
    '  do {',
    '    if (n === 1) {',
    '      InUntil = 1}',
    '     else InUntil = 2;',
    '  } while (!(InUntil === 1));',
    '  do {',
    '    if (n === 2) {',
    '      continue}',
    '     else Skipped = 3;',
    '  } while (!(Skipped === 3));',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_SetLength;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  'type',
  '  TInts = array of longint;',
  '  TMatrix = array of TInts;',
  'function DoIt(n: longint): TInts;',
  'var',
  '  a: TInts;',
  '  m: TMatrix;',
  '  s: string;',
  '  t: string = ''abc'';',
  '  b: TInts;',
  'begin',
  '  SetLength(Result,n);',
  '  SetLength(a,n);',
  '  a[0]:=Result[0];',
  '  SetLength(a,n+1);',
  '  SetLength(m,n,a[0]);',
  '  m[0]:=a;',
  '  SetLength(s,n);',
  '  s:=s+''d'';',
  '  SetLength(t,2);',
  '  t:=t+s;',
  '  if n>1 then',
  '    begin',
  '    SetLength(b,n);',
  '    Result:=b;',
  '    end;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_SetLength',
    LinesToStr([
    'this.DoIt = function (n) {',
    '  var Result = rtl.arraySetLength([], 0, n);',
    '  var a = rtl.arraySetLength([], 0, n);',
    '  a[0] = Result[0];',
    '  a = rtl.arraySetLength(a, 0, n + 1);',
    '  var m = rtl.arraySetLength([], 0, n, a[0]);',
    '  m[0] = rtl.arrayRef(a);',
    '  var s = rtl.strSetLength("", n);',
    '  s = s + "d";',
    '  var t = rtl.strSetLength("abc", 2);',
    '  t = t + s;',
    '  if (n > 1) {',
    '    var b = rtl.arraySetLength([], 0, n);',
    '    Result = rtl.arrayRef(b);',
    '  };',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_SetLengthKeep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSInitVars}',
  'type',
  '  TInts = array of longint;',
  'procedure DoIt(n: longint);',
  'var',
  '  InFor, InRepeat, InWhile, Own, InIf: TInts;',
  '  i: longint;',
  'begin',
  '  for i:=1 to n do',
  '    begin',
  '    SetLength(InFor,i);',
  '    InFor[0]:=i;',
  '    end;',
  '  repeat',
  '    SetLength(InRepeat,n);',
  '  until InRepeat[0]=0;',
  '  while n>1 do',
  '    if n>2 then',
  '      begin',
  '      SetLength(InWhile,n);',
  '      n:=InWhile[0];',
  '      end;',
  '  SetLength(Own,length(Own)+1);',
  '  if n=1 then',
  '    SetLength(InIf,1)',
  '  else',
  '    SetLength(InIf,2);',
  '  n:=length(InIf);',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_SetLengthKeep',
    LinesToStr([
    'this.DoIt = function (n) {',
    '  var InFor = [];',
    '  var InRepeat = [];',
    '  var InWhile = [];',
    '  var Own = [];',
    '  var InIf = [];',
    '  for (var $l = 1, $end = n; $l <= $end; $l++) {',
    '    var i = $l;',
    '    InFor = rtl.arraySetLength(InFor, 0, i);',
    '    InFor[0] = i;',
    '  };',
    '  do {',
    '    InRepeat = rtl.arraySetLength(InRepeat, 0, n);',
    '  } while (!(InRepeat[0] === 0));',
    '  while (n > 1) if (n > 2) {',
    '    InWhile = rtl.arraySetLength(InWhile, 0, n);',
    '    n = InWhile[0];',
    '  };',
    '  Own = rtl.arraySetLength(Own, 0, rtl.length(Own) + 1);',
    '  if (n === 1) {',
    '    InIf = rtl.arraySetLength(InIf, 0, 1)}',
    '   else InIf = rtl.arraySetLength(InIf, 0, 2);',
    '  n = rtl.length(InIf);',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptInitVars_Off;
begin
  Converter.Options:=Converter.Options+[coInitVars];
  StartProgram(false);
  Add([
  '{$optimization JSInitVars-}',
  'function DoIt(a: longint): longint;',
  'var',
  '  i: longint;',
  'begin',
  '  i:=a;',
  '  Result:=i;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptInitVars_Off',
    LinesToStr([
    'this.DoIt = function (a) {',
    '  var Result = 0;',
    '  var i = 0;',
    '  i = a;',
    '  Result = i;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptCompoundAssign;
begin
  StartProgram(false);
  Add([
  '{$optimization JSCompoundAssign}',
  '',
  'type',
  '  TInts = array of longint;',
  'procedure Run(Arr: TInts; i: longint; d: double; c: currency; s: string);',
  'begin',
  '  Arr[i]:=Arr[i]*2;',
  '  Arr[i]:=Arr[i]+i;',
  '  Arr[i]:=Arr[i]-(i-1);',
  '  Arr[i]:=Arr[i] mod 3;',
  '  Arr[i]:=Arr[i] and 7;',
  '  Arr[i]:=Arr[i] or 7;',
  '  Arr[i]:=Arr[i] xor 7;',
  '  Arr[i]:=Arr[i] shl 1;',
  '  Arr[i]:=Arr[i] shr 1;',
  '  Arr[i]:=3*Arr[i];',
  '  Arr[i]:=3+Arr[i];',
  '  d:=d/2;',
  '  c:=c+1;',
  '  s:=s+''a'';',
  'end;',
  'begin',
  '  Run(nil,0,1,1,'''');',
  '']);
  ConvertProgram;
  CheckSource('TestOptCompoundAssign',
    LinesToStr([
    'this.Run = function (Arr, i, d, c, s) {',
    '  Arr[i] *= 2;',
    '  Arr[i] += i;',
    '  Arr[i] -= i - 1;',
    '  Arr[i] %= 3;',
    '  Arr[i] &= 7;',
    '  Arr[i] |= 7;',
    '  Arr[i] ^= 7;',
    '  Arr[i] <<= 1;',
    '  Arr[i] >>>= 1;',
    '  Arr[i] *= 3;',
    '  Arr[i] += 3;',
    '  d /= 2;',
    '  c += 10000;',
    '  s += "a";',
    '};',
    '']),
    LinesToStr([
    '$mod.Run([], 0, 1, 10000, "");',
    '']));
end;

procedure TTestOptimizations.TestOptCompoundAssign_Paths;
begin
  StartProgram(false);
  Add([
  '{$optimization JSCompoundAssign}',
  '',
  'type',
  '  TObject = class end;',
  '  TRec = record x: longint; end;',
  '  TBird = class',
  '    Arr: array[1..5] of longint;',
  '    Recs: array of TRec;',
  '    Matrix: array of array of longint;',
  '    Next: TBird;',
  '    FSize: longint;',
  '    property Size: longint read FSize write FSize;',
  '    procedure Run(i: longint);',
  '  end;',
  'var',
  '  Global: array of longint;',
  'procedure TBird.Run(i: longint);',
  'begin',
  '  Arr[i]:=Arr[i]*2;',
  '  Next.Next.Arr[i]:=Next.Next.Arr[i]*2;',
  '  Recs[i+1].x:=Recs[i+1].x*2;',
  '  Matrix[i,3]:=Matrix[i,3]*2;',
  '  Size:=Size*2;',
  '  Global[-i]:=Global[-i]*2;',
  '  with Next do',
  '    FSize:=FSize*2;',
  'end;',
  'begin',
  '  TBird(nil).Run(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptCompoundAssign_Paths',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '});',
    'rtl.recNewT(this, "TRec", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'rtl.createClass(this, "TBird", this.TObject, function () {',
    '  this.$init = function () {',
    '    $mod.TObject.$init.call(this);',
    '    this.Arr = rtl.arraySetLength(null, 0, 5);',
    '    this.Recs = [];',
    '    this.Matrix = [];',
    '    this.Next = null;',
    '    this.FSize = 0;',
    '  };',
    '  this.$final = function () {',
    '    this.Arr = undefined;',
    '    this.Recs = undefined;',
    '    this.Matrix = undefined;',
    '    this.Next = undefined;',
    '    $mod.TObject.$final.call(this);',
    '  };',
    '  this.Run = function (i) {',
    '    this.Arr[i - 1] *= 2;',
    '    this.Next.Next.Arr[i - 1] *= 2;',
    '    this.Recs[i + 1].x *= 2;',
    '    this.Matrix[i][3] *= 2;',
    '    this.FSize *= 2;',
    '    $mod.Global[-i] *= 2;',
    '    var $with = this.Next;',
    '    $with.FSize *= 2;',
    '  };',
    '});',
    'this.Global = [];',
    '']),
    LinesToStr([
    'null.Run(1);',
    '']));
end;

procedure TTestOptimizations.TestOptCompoundAssign_Keep;
begin
  StartProgram(false);
  Add([
  '{$optimization JSCompoundAssign}',
  '',
  'type',
  '  TObject = class',
  '    FSize: longint;',
  '    Arr: array of longint;',
  '    function GetSize: longint;',
  '    procedure SetSize(Value: longint);',
  '    function GetNext: TObject;',
  '    property Size: longint read GetSize write SetSize;',
  '    property Next: TObject read GetNext;',
  '  end;',
  'function TObject.GetSize: longint;',
  'begin',
  '  Result:=1;',
  'end;',
  'procedure TObject.SetSize(Value: longint);',
  'begin',
  '  FSize:=Value;',
  'end;',
  'function TObject.GetNext: TObject;',
  'begin',
  '  Result:=Self;',
  'end;',
  'function GetIndex: longint;',
  'begin',
  '  Result:=1;',
  'end;',
  'procedure Run(o: TObject; i, j: longint; s: string; b: boolean);',
  'begin',
  '  o.Arr[GetIndex()]:=o.Arr[GetIndex()]*2;',
  '  o.Next.FSize:=o.Next.FSize*2;',
  '  o.Size:=o.Size*2;',
  '  o.Arr[i]:=o.Arr[j]*2;',
  '  o.Arr[i]:=5-o.Arr[i];',
  '  o.Arr[i]:=j*o.Arr[i];',
  '  o.Arr[i]:=o.Arr[i]+2-j;',
  '  o.Arr[i]:=o.Arr[i] div 2;',
  '  s:=''a''+s;',
  '  b:=b and (i>1);',
  'end;',
  'begin',
  '  Run(TObject(nil),1,2,'''',true);',
  '']);
  ConvertProgram;
  CheckSource('TestOptCompoundAssign_Keep',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.FSize = 0;',
    '    this.Arr = [];',
    '  };',
    '  this.$final = function () {',
    '    this.Arr = undefined;',
    '  };',
    '  this.GetSize = function () {',
    '    var Result = 0;',
    '    Result = 1;',
    '    return Result;',
    '  };',
    '  this.SetSize = function (Value) {',
    '    this.FSize = Value;',
    '  };',
    '  this.GetNext = function () {',
    '    var Result = null;',
    '    Result = this;',
    '    return Result;',
    '  };',
    '});',
    'this.GetIndex = function () {',
    '  var Result = 0;',
    '  Result = 1;',
    '  return Result;',
    '};',
    'this.Run = function (o, i, j, s, b) {',
    '  o.Arr[$mod.GetIndex()] = o.Arr[$mod.GetIndex()] * 2;',
    '  o.GetNext().FSize = o.GetNext().FSize * 2;',
    '  o.SetSize(o.GetSize() * 2);',
    '  o.Arr[i] = o.Arr[j] * 2;',
    '  o.Arr[i] = 5 - o.Arr[i];',
    '  o.Arr[i] = j * o.Arr[i];',
    '  o.Arr[i] = (o.Arr[i] + 2) - j;',
    '  o.Arr[i] = rtl.trunc(o.Arr[i] / 2);',
    '  s = "a" + s;',
    '  b = b && (i > 1);',
    '};',
    '']),
    LinesToStr([
    '$mod.Run(null, 1, 2, "", true);',
    '']));
end;

procedure TTestOptimizations.TestOptCompoundAssign_ExternalClass;
begin
  StartProgram(false);
  Add([
  '{$optimization JSCompoundAssign}',
  '',
  '{$modeswitch externalclass}',
  'type',
  '  TNode = class external name ''Node''',
  '    Next: TNode;',
  '    Value: longint;',
  '  end;',
  'procedure Run(Node: TNode);',
  'begin',
  '  Node.Value:=Node.Value*2;',
  '  Node.Next.Value:=Node.Next.Value*2;',
  'end;',
  'begin',
  '  Run(nil);',
  '']);
  ConvertProgram;
  CheckSource('TestOptCompoundAssign_ExternalClass',
    LinesToStr([
    'this.Run = function (Node) {',
    '  Node.Value *= 2;',
    '  Node.Next.Value = Node.Next.Value * 2;',
    '};',
    '']),
    LinesToStr([
    '$mod.Run(null);',
    '']));
end;

procedure TTestOptimizations.TestOptCompoundAssign_RangeCheck;
begin
  StartProgram(false);
  Add([
  '{$optimization JSCompoundAssign}',
  '',
  '{$R+}',
  'procedure Run(b: byte; d: double);',
  'begin',
  '  b:=b+1;',
  '  d:=d+1;',
  'end;',
  'begin',
  '  Run(1,1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptCompoundAssign_RangeCheck',
    LinesToStr([
    'this.Run = function (b, d) {',
    '  rtl.rc(b, 0, 255);',
    '  b = rtl.rc(b + 1, 0, 255);',
    '  d += 1;',
    '};',
    '']),
    LinesToStr([
    '$mod.Run(1, 1);',
    '']));
end;

procedure TTestOptimizations.TestOptCompoundAssign_Off;
begin
  Converter.Options:=Converter.Options+[coCompoundAssign];
  StartProgram(false);
  Add([
  '{$optimization JSCompoundAssign-}',
  '',
  'procedure Run(i: longint);',
  'begin',
  '  i:=i*2;',
  'end;',
  'begin',
  '  Run(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptCompoundAssign_Off',
    LinesToStr([
    'this.Run = function (i) {',
    '  i = i * 2;',
    '};',
    '']),
    LinesToStr([
    '$mod.Run(1);',
    '']));
end;

procedure TTestOptimizations.TestWPO_OmitLocalVar;
begin
  StartProgram(false);
  Add('var');
  Add('  a: longint;');
  Add('  b: longint;');
  Add('begin');
  Add('  b:=3;');
  ConvertProgram;
  CheckSource('TestWPO_OmitLocalVar',
    'this.b = 0;',
    '$mod.b = 3;');
end;

procedure TTestOptimizations.TestWPO_OmitLocalProc;
begin
  StartProgram(false);
  Add('procedure DoIt; begin end;');
  Add('procedure NoIt; begin end;');
  Add('begin');
  Add('  DoIt;');
  ConvertProgram;
  CheckSource('TestWPO_OmitLocalProc',
    LinesToStr([
    'this.DoIt = function () {',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestWPO_OmitLocalProcForward;
begin
  StartProgram(false);
  Add('procedure DoIt; forward;');
  Add('procedure NoIt; forward;');
  Add('procedure DoIt; begin end;');
  Add('procedure NoIt; begin end;');
  Add('begin');
  Add('  DoIt;');
  ConvertProgram;
  CheckSource('TestWPO_OmitLocalProcForward',
    LinesToStr([
    'this.DoIt = function () {',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestWPO_OmitProcLocalVar;
begin
  StartProgram(false);
  Add('function DoIt: longint;');
  Add('var');
  Add('  a: longint;');
  Add('  b: longint;');
  Add('begin');
  Add('  b:=3;');
  Add('  Result:=b;');
  Add('end;');
  Add('begin');
  Add('  DoIt;');
  ConvertProgram;
  CheckSource('TestWPO_OmitProcLocalVar',
    LinesToStr([
    'this.DoIt = function () {',
    '  var Result = 0;',
    '  var b = 0;',
    '  b = 3;',
    '  Result = b;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestWPO_OmitProcLocalConst;
begin
  StartProgram(false);
  Add('function DoIt: longint;');
  Add('const');
  Add('  a = 3;');
  Add('  b = 4;');
  Add('  c: longint = 5;');
  Add('  d: longint = 6;');
  Add('begin');
  Add('  Result:=b+d;');
  Add('end;');
  Add('begin');
  Add('  DoIt;');
  ConvertProgram;
  CheckSource('TestWPO_OmitProcLocalConst',
    LinesToStr([
    'var b = 4;',
    'var d = 6;',
    'this.DoIt = function () {',
    '  var Result = 0;',
    '  Result = 4 + d;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestWPO_OmitProcLocalType;
begin
  StartProgram(false);
  Add('function DoIt: longint;');
  Add('type');
  Add('  TEnum = (red, green);');
  Add('  TEnums = set of TEnum;');
  Add('begin');
  Add('  Result:=3;');
  Add('end;');
  Add('begin');
  Add('  DoIt;');
  ConvertProgram;
  CheckSource('TestWPO_OmitProcLocalType',
    LinesToStr([
    'this.DoIt = function () {',
    '  var Result = 0;',
    '  Result = 3;',
    '  return Result;',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestWPO_OmitProcLocalProc;
begin
  StartProgram(false);
  Add('procedure DoIt;');
  Add('  procedure SubProcA; begin end;');
  Add('  procedure SubProcB; begin end;');
  Add('begin');
  Add('  SubProcB;');
  Add('end;');
  Add('begin');
  Add('  DoIt;');
  ConvertProgram;
  CheckSource('TestWPO_OmitProcLocalProc',
    LinesToStr([
    'this.DoIt = function () {',
    '  function SubProcB() {',
    '  };',
    '  SubProcB();',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestWPO_OmitProcLocalForwardProc;
begin
  StartProgram(false);
  Add('procedure DoIt;');
  Add('  procedure SubProcA; forward;');
  Add('  procedure SubProcB; forward;');
  Add('  procedure SubProcA; begin end;');
  Add('  procedure SubProcB; begin end;');
  Add('begin');
  Add('  SubProcB;');
  Add('end;');
  Add('begin');
  Add('  DoIt;');
  ConvertProgram;
  CheckSource('TestWPO_OmitProcLocalForwardProc',
    LinesToStr([
    'this.DoIt = function () {',
    '  function SubProcB() {',
    '  };',
    '  SubProcB();',
    '};',
    '']),
    LinesToStr([
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestWPO_OmitRecordMember;
begin
  StartProgram(false);
  Add('type');
  Add('  TRec = record');
  Add('    a: longint;');
  Add('    b: longint;');
  Add('  end;');
  Add('var r: TRec;');
  Add('begin');
  Add('  r.a:=3;');
  ConvertProgram;
  CheckSource('TestWPO_OmitRecordMember',
    LinesToStr([
    'rtl.recNewT(this, "TRec", function () {',
    '  this.a = 0;',
    '  this.$eq = function (b) {',
    '    return this.a === b.a;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.a = s.a;',
    '    return this;',
    '  };',
    '});',
    'this.r = this.TRec.$new();',
    '']),
    LinesToStr([
    '$mod.r.a = 3;',
    '']));
end;

procedure TTestOptimizations.TestWPO_OmitNotUsedTObject;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class end;');
  Add('var o: TObject;');
  Add('begin');
  ConvertProgram;
  CheckSource('TestWPO_OmitNotUsedTObject',
    LinesToStr([
    '']),
    LinesToStr([
    '']));
end;

procedure TTestOptimizations.TestWPO_TObject;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class');
  Add('    procedure AfterConstruction; virtual;');
  Add('    procedure BeforeDestruction; virtual;');
  Add('  end;');
  Add('procedure TObject.AfterConstruction; begin end;');
  Add('procedure TObject.BeforeDestruction; begin end;');
  Add('var o: TObject;');
  Add('begin');
  Add('  o:=nil;');
  ConvertProgram;
  CheckSource('TestWPO_TObject',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.AfterConstruction = function () {',
    '  };',
    '  this.BeforeDestruction = function () {',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o = null;']));
end;

procedure TTestOptimizations.TestWPO_Class_Property;
begin
  StartProgram(false);
  Add([
  'type',
  '  TObject = class',
  '  private',
  '    const CA = 3;',
  '  private',
  '    FA: longint;',
  '    function GetA: longint;',
  '    procedure SetA(Value: longint);',
  '    function IsStoredA: boolean;',
  '    property A: longint read GetA write SetA stored IsStoredA default CA;',
  '  end;',
  'function tobject.geta: longint; begin end;',
  'procedure tobject.seta(value: longint); begin end;',
  'function tobject.isstoreda: boolean; begin end;',
  'var o: TObject;',
  'begin',
  '  o.A:=o.A;']);
  ConvertProgram;
  CheckSource('TestWPO_Class_TObject',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.GetA = function () {',
    '    var Result = 0;',
    '    return Result;',
    '  };',
    '  this.SetA = function (Value) {',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.SetA($mod.o.GetA());']));
end;

procedure TTestOptimizations.TestWPO_Class_PropertyPath;
begin
  StartProgram(false);
  Add([
  'type',
  '  TPoint = record x, y: longint; end;',
  '  TObject = class',
  '  private',
  '    FPos: TPoint;',
  '    FVals: array[1..2] of longint;',
  '    FUnused: array[1..2] of longint;',
  '    property X: longint read FPos.x write FPos.x;',
  '    property V: longint read FVals[2] write FVals[2];',
  '    property U: longint read FUnused[2] write FUnused[2];',
  '  end;',
  'var o: TObject;',
  'begin',
  '  o.X:=o.X;',
  '  o.V:=o.V;']);
  ConvertProgram;
  CheckSource('TestWPO_Class_PropertyPath',
    LinesToStr([
    'rtl.recNewT(this, "TPoint", function () {',
    '  this.x = 0;',
    '  this.$eq = function (b) {',
    '    return this.x === b.x;',
    '  };',
    '  this.$assign = function (s) {',
    '    this.x = s.x;',
    '    return this;',
    '  };',
    '});',
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.FPos = $mod.TPoint.$new();',
    '    this.FVals = rtl.arraySetLength(null, 0, 2);',
    '  };',
    '  this.$final = function () {',
    '    this.FPos = undefined;',
    '    this.FVals = undefined;',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.FPos.x = $mod.o.FPos.x;',
    '$mod.o.FVals[1] = $mod.o.FVals[1];']));
end;

procedure TTestOptimizations.TestWPO_Class_OmitField;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class');
  Add('    a: longint;');
  Add('    b: longint;');
  Add('  end;');
  Add('var o: TObject;');
  Add('begin');
  Add('  o.a:=3;');
  ConvertProgram;
  CheckSource('TestWPO_OmitClassField',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.a = 0;',
    '  };',
    '  this.$final = function () {',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.a = 3;']));
end;

procedure TTestOptimizations.TestWPO_Class_OmitMethod;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class');
  Add('    procedure ProcA;');
  Add('    procedure ProcB;');
  Add('  end;');
  Add('procedure TObject.ProcA; begin end;');
  Add('procedure TObject.ProcB; begin end;');
  Add('var o: TObject;');
  Add('begin');
  Add('  o.ProcB;');
  ConvertProgram;
  CheckSource('TestWPO_OmitClassMethod',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.ProcB = function () {',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.ProcB();']));
end;

procedure TTestOptimizations.TestWPO_Class_OmitClassMethod;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class');
  Add('    class procedure ProcA;');
  Add('    class procedure ProcB;');
  Add('  end;');
  Add('class procedure TObject.ProcA; begin end;');
  Add('class procedure TObject.ProcB; begin end;');
  Add('var o: TObject;');
  Add('begin');
  Add('  o.ProcB;');
  ConvertProgram;
  CheckSource('TestWPO_OmitClassMethod',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.ProcB = function () {',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.$class.ProcB();']));
end;

procedure TTestOptimizations.TestWPO_Class_OmitPropertyGetter1;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class');
  Add('    FFoo: boolean;');
  Add('    function GetFoo: boolean;');
  Add('    property Foo: boolean read FFoo;');
  Add('    property Foo2: boolean read GetFoo;');
  Add('    FBar: boolean;');
  Add('    function GetBar: boolean;');
  Add('    property Bar: boolean read FBar;');
  Add('    property Bar2: boolean read GetBar;');
  Add('  end;');
  Add('function TObject.GetFoo: boolean; begin Result:=FFoo; end;');
  Add('function TObject.GetBar: boolean; begin Result:=FBar; end;');
  Add('var o: TObject;');
  Add('begin');
  Add('  if o.Foo then;');
  ConvertProgram;
  CheckSource('TestWPO_OmitClassPropertyGetter1',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.FFoo = false;',
    '  };',
    '  this.$final = function () {',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    'if ($mod.o.FFoo);',
    '']));
end;

procedure TTestOptimizations.TestWPO_Class_OmitPropertyGetter2;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class');
  Add('    FFoo: boolean;');
  Add('    function GetFoo: boolean;');
  Add('    property Foo: boolean read FFoo;');
  Add('    property Foo2: boolean read GetFoo;');
  Add('  end;');
  Add('function TObject.GetFoo: boolean; begin Result:=FFoo; end;');
  Add('var o: TObject;');
  Add('begin');
  Add('  if o.Foo2 then;');
  ConvertProgram;
  CheckSource('TestWPO_OmitClassPropertyGetter2',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.FFoo = false;',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.GetFoo = function () {',
    '    var Result = false;',
    '    Result = this.FFoo;',
    '    return Result;',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    'if ($mod.o.GetFoo()) ;',
    '']));
end;

procedure TTestOptimizations.TestWPO_Class_OmitPropertySetter1;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class');
  Add('    FFoo: boolean;');
  Add('    procedure SetFoo(Value: boolean);');
  Add('    property Foo: boolean write FFoo;');
  Add('    property Foo2: boolean write SetFoo;');
  Add('    FBar: boolean;');
  Add('    procedure SetBar(Value: boolean);');
  Add('    property Bar: boolean write FBar;');
  Add('    property Bar2: boolean write SetBar;');
  Add('  end;');
  Add('procedure TObject.SetFoo(Value: boolean); begin FFoo:=Value; end;');
  Add('procedure TObject.SetBar(Value: boolean); begin FBar:=Value; end;');
  Add('var o: TObject;');
  Add('begin');
  Add('  o.Foo:=true;');
  ConvertProgram;
  CheckSource('TestWPO_OmitClassPropertySetter1',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.FFoo = false;',
    '  };',
    '  this.$final = function () {',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.FFoo = true;',
    '']));
end;

procedure TTestOptimizations.TestWPO_Class_OmitPropertySetter2;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class');
  Add('    FFoo: boolean;');
  Add('    procedure SetFoo(Value: boolean);');
  Add('    property Foo: boolean write FFoo;');
  Add('    property Foo2: boolean write SetFoo;');
  Add('  end;');
  Add('procedure TObject.SetFoo(Value: boolean); begin FFoo:=Value; end;');
  Add('var o: TObject;');
  Add('begin');
  Add('  o.Foo2:=true;');
  ConvertProgram;
  CheckSource('TestWPO_OmitClassPropertySetter2',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '    this.FFoo = false;',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.SetFoo = function (Value) {',
    '    this.FFoo = Value;',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.SetFoo(true);',
    '']));
end;

procedure TTestOptimizations.TestWPO_Class_KeepNewInstance;
begin
  StartProgram(false);
  Add([
  '{$modeswitch externalclass}',
  'type',
  '  TExt = class external name ''Object''',
  '  end;',
  '  TBird = class(TExt)',
  '  protected',
  '    class function NewInstance(fnname: string; const paramarray): TBird; virtual;',
  '  public',
  '    constructor Create;',
  '  end;',
  'class function TBird.NewInstance(fnname: string; const paramarray): TBird;',
  'begin',
  '  asm',
  '  Result = Object.create();',
  '  end;',
  'end;',
  'constructor TBird.Create;',
  'begin',
  '  inherited;',
  'end;',
  'begin',
  '  TBird.Create;',
  '']);
  ConvertProgram;
  CheckSource('TestWPO_Class_KeepNewInstance',
    LinesToStr([
    'rtl.createClassExt(this, "TBird", Object, "NewInstance", function () {',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.NewInstance = function (fnname, paramarray) {',
    '    var Result = null;',
    '    Result = Object.create();',
    '    return Result;',
    '  };',
    '  this.Create = function () {',
    '    return this;',
    '  };',
    '});',
    '']),
    LinesToStr([
    '$mod.TBird.$create("Create");',
    '']));
end;

procedure TTestOptimizations.TestWPO_CallInherited;
begin
  StartProgram(false);
  Add('type');
  Add('  TObject = class');
  Add('    procedure DoA;');
  Add('    procedure DoB;');
  Add('  end;');
  Add('  TMobile = class');
  Add('    procedure DoA;');
  Add('    procedure DoC;');
  Add('  end;');
  Add('procedure TObject.DoA; begin end;');
  Add('procedure TObject.DoB; begin end;');
  Add('procedure TMobile.DoA;');
  Add('begin');
  Add('  inherited;');
  Add('end;');
  Add('procedure TMobile.DoC;');
  Add('begin');
  Add('  inherited DoB;');
  Add('end;');
  Add('var o: TMobile;');
  Add('begin');
  Add('  o.DoA;');
  Add('  o.DoC;');
  ConvertProgram;
  CheckSource('TestWPO_CallInherited',
    LinesToStr([
    'rtl.createClass(this, "TObject", null, function () {',
    '  this.$init = function () {',
    '  };',
    '  this.$final = function () {',
    '  };',
    '  this.DoA = function () {',
    '  };',
    '  this.DoB = function () {',
    '  };',
    '});',
    ' rtl.createClass(this, "TMobile", this.TObject, function () {',
    '  this.DoA$1 = function () {',
    '    $mod.TObject.DoA.call(this);',
    '  };',
    '  this.DoC = function () {',
    '    $mod.TObject.DoB.call(this);',
    '  };',
    '});',
    'this.o = null;',
    '']),
    LinesToStr([
    '$mod.o.DoA$1();',
    '$mod.o.DoC();',
    '']));
end;

procedure TTestOptimizations.TestWPO_UseUnit;
var
  ActualSrc, ExpectedSrc: String;
begin
  AddModuleWithIntfImplSrc('unit1.pp',
    LinesToStr([
    'var i: longint;',
    'procedure DoIt;',
    '']),
    LinesToStr([
    'procedure DoIt; begin end;']));

  AddModuleWithIntfImplSrc('unit2.pp',
    LinesToStr([
    'var j: longint;',
    'procedure DoMore;',
    '']),
    LinesToStr([
    'procedure DoMore; begin end;']));

  StartProgram(true);
  Add('uses unit2;');
  Add('begin');
  Add('  j:=3;');
  ConvertProgram;
  ActualSrc:=ConvertJSModuleToString(JSModule);
  ExpectedSrc:=LinesToStr([
    'rtl.module("program", ["system", "unit2"], function () {',
    '  var $mod = this;',
    '  $mod.$main = function () {',
    '    pas.unit2.j = 3;',
    '  };',
    '});',
    '']);
  CheckDiff('TestWPO_UseUnit',ExpectedSrc,ActualSrc);
end;

procedure TTestOptimizations.TestWPO_RangeErrorConstructor;
begin
  AddModuleWithIntfImplSrc('sysutils.pp',
    LinesToStr([
    'type',
    '  TObject = class',
    '    constructor Create;',
    '    constructor Make;',
    '  end;',
    '  ERangeError = class',
    '  end;',
    '']),
    LinesToStr([
    'constructor TObject.Create;',
    'begin',
    'end;',
    'constructor TObject.Make;',
    'begin',
    'end;',
    '']));
  StartProgram(true);
  Add([
  'uses sysutils;',
  '{$R+}',
  'function DoIt(a: longint): byte;',
  'begin',
  '  Result:=a;',
  'end;',
  '{$R-}',
  'begin',
  '  DoIt(300);',
  '']);
  ConvertProgram;
  CheckUnit('sysutils.pp',
  LinesToStr([
  'rtl.module("sysutils", ["system"], function () {',
  '  var $mod = this;',
  '  rtl.createClass(this, "TObject", null, function () {',
  '    this.$init = function () {',
  '    };',
  '    this.$final = function () {',
  '    };',
  '    this.Create = function () {',
  '      return this;',
  '    };',
  '  });',
  '  rtl.createClass(this, "ERangeError", this.TObject, function () {',
  '  });',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_InvalidCastConstructor_As;
begin
  AddModuleWithIntfImplSrc('sysutils.pp',
    LinesToStr([
    'type',
    '  TObject = class',
    '    constructor Create;',
    '    constructor Make;',
    '  end;',
    '  EInvalidCast = class',
    '  end;',
    '  TBird = class',
    '    procedure Fly;',
    '  end;',
    '']),
    LinesToStr([
    'constructor TObject.Create;',
    'begin',
    'end;',
    'constructor TObject.Make;',
    'begin',
    'end;',
    'procedure TBird.Fly;',
    'begin',
    'end;',
    '']));
  StartProgram(true);
  Add([
  'uses sysutils;',
  'var',
  '  o: TObject;',
  '  b: TBird;',
  'begin',
  '  b:=o as TBird;',
  '']);
  ConvertProgram;
  CheckUnit('sysutils.pp',
  LinesToStr([
  'rtl.module("sysutils", ["system"], function () {',
  '  var $mod = this;',
  '  rtl.createClass(this, "TObject", null, function () {',
  '    this.$init = function () {',
  '    };',
  '    this.$final = function () {',
  '    };',
  '    this.Create = function () {',
  '      return this;',
  '    };',
  '  });',
  '  rtl.createClass(this, "EInvalidCast", this.TObject, function () {',
  '  });',
  '  rtl.createClass(this, "TBird", this.TObject, function () {',
  '  });',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_InvalidCastConstructor_ObjectChecks;
begin
  AddModuleWithIntfImplSrc('sysutils.pp',
    LinesToStr([
    'type',
    '  TObject = class',
    '    constructor Create;',
    '    constructor Make;',
    '  end;',
    '  EInvalidCast = class',
    '  end;',
    '  TBird = class',
    '    procedure Fly;',
    '  end;',
    '']),
    LinesToStr([
    'constructor TObject.Create;',
    'begin',
    'end;',
    'constructor TObject.Make;',
    'begin',
    'end;',
    'procedure TBird.Fly;',
    'begin',
    'end;',
    '']));
  StartProgram(true);
  Add([
  'uses sysutils;',
  '{$ObjectChecks on}',
  'procedure DoIt(o: TObject);',
  'var b: TBird;',
  'begin',
  '  b:=TBird(o);',
  'end;',
  '{$ObjectChecks off}',
  'begin',
  '  DoIt(nil);',
  '']);
  ConvertProgram;
  CheckUnit('sysutils.pp',
  LinesToStr([
  'rtl.module("sysutils", ["system"], function () {',
  '  var $mod = this;',
  '  rtl.createClass(this, "TObject", null, function () {',
  '    this.$init = function () {',
  '    };',
  '    this.$final = function () {',
  '    };',
  '    this.Create = function () {',
  '      return this;',
  '    };',
  '  });',
  '  rtl.createClass(this, "EInvalidCast", this.TObject, function () {',
  '  });',
  '  rtl.createClass(this, "TBird", this.TObject, function () {',
  '  });',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_InvalidCastConstructor_Asm;
begin
  AddModuleWithIntfImplSrc('sysutils.pp',
    LinesToStr([
    'type',
    '  TObject = class',
    '    constructor Create;',
    '    constructor Make;',
    '  end;',
    '  EInvalidCast = class',
    '  end;',
    '  TBird = class',
    '    procedure Fly;',
    '  end;',
    '']),
    LinesToStr([
    'constructor TObject.Create;',
    'begin',
    'end;',
    'constructor TObject.Make;',
    'begin',
    'end;',
    'procedure TBird.Fly;',
    'begin',
    'end;',
    '']));
  StartProgram(true);
  Add([
  'uses sysutils;',
  'var',
  '  b: TBird;',
  'begin',
  '  if b=nil then ;',
  '  asm',
  '  rtl.raiseE("EInvalidCast");',
  '  end;',
  '']);
  ConvertProgram;
  CheckUnit('sysutils.pp',
  LinesToStr([
  'rtl.module("sysutils", ["system"], function () {',
  '  var $mod = this;',
  '  rtl.createClass(this, "TObject", null, function () {',
  '    this.$init = function () {',
  '    };',
  '    this.$final = function () {',
  '    };',
  '    this.Create = function () {',
  '      return this;',
  '    };',
  '  });',
  '  rtl.createClass(this, "EInvalidCast", this.TObject, function () {',
  '  });',
  '  rtl.createClass(this, "TBird", this.TObject, function () {',
  '  });',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_InvalidCastConstructor_NotUsed;
begin
  AddModuleWithIntfImplSrc('sysutils.pp',
    LinesToStr([
    'type',
    '  TObject = class',
    '    constructor Create;',
    '    constructor Make;',
    '  end;',
    '  EInvalidCast = class',
    '  end;',
    '  TBird = class',
    '    procedure Fly;',
    '  end;',
    '']),
    LinesToStr([
    'constructor TObject.Create;',
    'begin',
    'end;',
    'constructor TObject.Make;',
    'begin',
    'end;',
    'procedure TBird.Fly;',
    'begin',
    'end;',
    '']));
  StartProgram(true);
  Add([
  'uses sysutils;',
  'var',
  '  o: TObject;',
  '  b: TBird;',
  'begin',
  '  b:=TBird(o);',
  '']);
  ConvertProgram;
  CheckUnit('sysutils.pp',
  LinesToStr([
  'rtl.module("sysutils", ["system"], function () {',
  '  var $mod = this;',
  '  rtl.createClass(this, "TObject", null, function () {',
  '    this.$init = function () {',
  '    };',
  '    this.$final = function () {',
  '    };',
  '  });',
  '  rtl.createClass(this, "TBird", this.TObject, function () {',
  '  });',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_IntOverflowConstructor;
begin
  AddModuleWithIntfImplSrc('sysutils.pp',
    LinesToStr([
    'type',
    '  TObject = class',
    '    constructor Create;',
    '    constructor Make;',
    '  end;',
    '  EIntOverflow = class',
    '  end;',
    'procedure Run;',
    '']),
    LinesToStr([
    'constructor TObject.Create;',
    'begin',
    'end;',
    'constructor TObject.Make;',
    'begin',
    'end;',
    'procedure Run;',
    'begin',
    'end;',
    '']));
  StartProgram(true);
  Add([
  'uses sysutils;',
  '{$Q+}',
  'function DoIt(a: longint): longint;',
  'begin',
  '  Result:=a+1;',
  'end;',
  '{$Q-}',
  'begin',
  '  DoIt(1);',
  '  Run;',
  '']);
  ConvertProgram;
  CheckUnit('sysutils.pp',
  LinesToStr([
  'rtl.module("sysutils", ["system"], function () {',
  '  var $mod = this;',
  '  rtl.createClass(this, "TObject", null, function () {',
  '    this.$init = function () {',
  '    };',
  '    this.$final = function () {',
  '    };',
  '    this.Create = function () {',
  '      return this;',
  '    };',
  '  });',
  '  rtl.createClass(this, "EIntOverflow", this.TObject, function () {',
  '  });',
  '  this.Run = function () {',
  '  };',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_IntOverflowConstructor_Section;
begin
  AddModuleWithIntfImplSrc('sysutils.pp',
    LinesToStr([
    'type',
    '  TObject = class',
    '    constructor Create;',
    '    constructor Make;',
    '  end;',
    '  EIntOverflow = class',
    '  end;',
    'procedure Run;',
    '']),
    LinesToStr([
    'constructor TObject.Create;',
    'begin',
    'end;',
    'constructor TObject.Make;',
    'begin',
    'end;',
    'procedure Run;',
    'begin',
    'end;',
    '']));
  StartProgram(true);
  Add([
  '{$Q+}',
  'uses sysutils;',
  'var i: longint;',
  '{$Q-}',
  'begin',
  '  i:=i+1;',
  '  Run;',
  '']);
  ConvertProgram;
  CheckUnit('sysutils.pp',
  LinesToStr([
  'rtl.module("sysutils", ["system"], function () {',
  '  var $mod = this;',
  '  rtl.createClass(this, "TObject", null, function () {',
  '    this.$init = function () {',
  '    };',
  '    this.$final = function () {',
  '    };',
  '    this.Create = function () {',
  '      return this;',
  '    };',
  '  });',
  '  rtl.createClass(this, "EIntOverflow", this.TObject, function () {',
  '  });',
  '  this.Run = function () {',
  '  };',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_IntOverflowConstructor_NotUsed;
begin
  AddModuleWithIntfImplSrc('sysutils.pp',
    LinesToStr([
    'type',
    '  TObject = class',
    '    constructor Create;',
    '    constructor Make;',
    '  end;',
    '  EIntOverflow = class',
    '  end;',
    'procedure Run;',
    '']),
    LinesToStr([
    'constructor TObject.Create;',
    'begin',
    'end;',
    'constructor TObject.Make;',
    'begin',
    'end;',
    'procedure Run;',
    'begin',
    'end;',
    '']));
  StartProgram(true);
  Add([
  'uses sysutils;',
  'function DoIt(a: longint): longint;',
  'begin',
  '  Result:=a+1;',
  'end;',
  'begin',
  '  DoIt(1);',
  '  Run;',
  '']);
  ConvertProgram;
  CheckUnit('sysutils.pp',
  LinesToStr([
  'rtl.module("sysutils", ["system"], function () {',
  '  var $mod = this;',
  '  this.Run = function () {',
  '  };',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_OmitConstants;
begin
  Converter.Options:=Converter.Options+[coOmitConstants];
  AddModuleWithIntfImplSrc('unit1.pp',
    LinesToStr([
    '{$optimization JSOmitConstants}',
    'const',
    '  Two = 2;',
    '  InProgAsm = 3;',
    '  Str = ''a'';',
    'function Get: longint;',
    '']),
    LinesToStr([
    'function Get: longint;',
    'begin',
    '  Result:=Two+InProgAsm+length(Str);',
    'end;',
    '']));
  StartProgram(true);
  Add([
  'uses unit1;',
  'var i: longint;',
  'begin',
  '  i:=Two+Get;',
  '  asm',
  '  DoLog(pas.unit1.InProgAsm);',
  '  end;',
  '']);
  ConvertProgram;
  CheckUnit('unit1.pp',
  LinesToStr([
  'rtl.module("unit1", ["system"], function () {',
  '  var $mod = this;',
  '  this.InProgAsm = 3;',
  '  this.Str = "a";',
  '  this.Get = function () {',
  '    var Result = 0;',
  '    Result = 2 + 3 + $mod.Str.length;',
  '    return Result;',
  '  };',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_ArrayOfConst_Use;
begin
  StartProgram(true,[supTVarRec]);
  Add([
  'procedure Say(arr: array of const);',
  'begin',
  'end;',
  'begin',
  '  Say([true]);']);
  ConvertProgram;
  CheckUnit('system.pp',
  LinesToStr([
  'rtl.module("system", [], function () {',
  '  var $mod = this;',
  '  rtl.recNewT(this, "TVarRec", function () {',
  '    this.VType = 0;',
  '    this.VJSValue = undefined;',
  '    this.$eq = function (b) {',
  '      return (this.VType === b.VType) && (this.VJSValue === b.VJSValue);',
  '    };',
  '    this.$assign = function (s) {',
  '      this.VType = s.VType;',
  '      this.VJSValue = s.VJSValue;',
  '      return this;',
  '    };',
  '  });',
  '  this.VarRecs = function () {',
  '    var Result = [];',
  '    var v = null;',
  '    v.VType = 1;',
  '    v.VJSValue = 2;',
  '    return Result;',
  '  };',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_ArrayOfConst_NotUsed;
begin
  StartProgram(true,[supTVarRec]);
  Add([
  'procedure Say(arr: array of const);',
  'begin',
  'end;',
  'begin']);
  ConvertProgram;
  CheckUnit('system.pp',
  LinesToStr([
  'rtl.module("system", [], function () {',
  '  var $mod = this;',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_Class_PropertyInOtherUnit;
begin
  AddModuleWithIntfImplSrc('unit1.pp',
    LinesToStr([
    'type',
    '  TObject = class',
    '  private',
    '    const CA = 3;',
    '  private',
    '    FOther: string;',
    '    FA: longint;',
    '    function GetA: longint;',
    '    procedure SetA(Value: longint);',
    '    function IsStoredA: boolean;',
    '  public',
    '    property A: longint read GetA write SetA stored IsStoredA default CA;',
    '  end;',
    '']),
    LinesToStr([
    'function TObject.geta: longint;',
    'begin',
    'end;',
    'procedure TObject.seta(value: longint);',
    'begin',
    '  FA:=Value;',
    'end;',
    'function TObject.isstoreda: boolean; begin end;',
    '']));
  StartProgram(true);
  Add([
  'uses unit1;',
  'var o: TObject;',
  'begin',
  '  o.A:=o.A;']);
  ConvertProgram;
  CheckUnit('unit1.pp',
  LinesToStr([
  'rtl.module("unit1", ["system"], function () {',
  '  var $mod = this;',
  '  rtl.createClass(this, "TObject", null, function () {',
  '    this.$init = function () {',
  '      this.FA = 0;',
  '    };',
  '    this.$final = function () {',
  '    };',
  '    this.GetA = function () {',
  '      var Result = 0;',
  '      return Result;',
  '    };',
  '    this.SetA = function (Value) {',
  '      this.FA = Value;',
  '    };',
  '  });',
  '});',
  '']));
end;

procedure TTestOptimizations.TestWPO_ProgramPublicDeclaration;
var
  ActualSrc, ExpectedSrc: String;
begin
  StartProgram(true);
  Add('var');
  Add('  vPublic: longint; public;');
  Add('  vPrivate: longint;');
  Add('procedure DoPublic; public; begin end;');
  Add('procedure DoPrivate; begin end;');
  Add('begin');
  ConvertProgram;
  ActualSrc:=ConvertJSModuleToString(JSModule);
  ExpectedSrc:=LinesToStr([
    'rtl.module("program", ["system"], function () {',
    '  var $mod = this;',
    '  this.vPublic = 0;',
    '  this.DoPublic =function(){',
    '  };',
    '  $mod.$main = function () {',
    '  };',
    '});',
    '']);
  CheckDiff('TestWPO_ProgramPublicDeclaration',ExpectedSrc,ActualSrc);
end;

procedure TTestOptimizations.TestWPO_ConstructorDefaultValueConst;
var
  ActualSrc, ExpectedSrc: String;
begin
  WithTypeInfo:=true;
  StartProgram(true);
  Add([
  'const gcBlack = 0;',
  'type',
  '  TColor = longint;',
  '  TObject = class',
  '  private',
  '    FColor: TColor;',
  '  public',
  '    property Color: TColor read FColor write FColor;',
  '    constructor Create(const AColor: TColor = gcBlack);',
  '  end;',
  'constructor TObject.Create(const AColor: TColor = gcBlack);',
  'begin',
  '  FColor := AColor;',
  'end;',
  'var T: TObject;',
  'begin',
  '  T := TObject.Create;',
  '']);
  ConvertProgram;
  ActualSrc:=ConvertJSModuleToString(JSModule);
  ExpectedSrc:=LinesToStr([
  'rtl.module("program",["system"],function () {',
  '  var $mod = this;',
  '  this.gcBlack = 0;',
  '  rtl.createClass(this,"TObject",null,function () {',
  '    this.$init = function () {',
  '      this.FColor = 0;',
  '    };',
  '    this.$final = function () {',
  '    };',
  '    this.Create = function (AColor) {',
  '      this.FColor = AColor;',
  '      return this;',
  '    };',
  '  });',
  '  this.T = null;',
  '  $mod.$main = function () {',
  '    $mod.T = $mod.TObject.$create("Create",[0]);',
  '  };',
  '});',
  '']);
  CheckDiff('TestWPO_ConstructorDefaultValueConst',ExpectedSrc,ActualSrc);
end;

procedure TTestOptimizations.TestWPO_RTTI_PublishedField;
var
  ActualSrc, ExpectedSrc: String;
begin
  WithTypeInfo:=true;
  StartProgram(true);
  Add([
  'type',
  '  TArrA = array of char;',
  '  TArrB = array of string;',
  '  TObject = class',
  '  public',
  '    PublicA: TArrA;',
  '  published',
  '    PublishedB: TArrB;',
  '  end;',
  'var',
  '  C: TObject;',
  'begin',
  '  C.PublicA:=nil;',
  '  if typeinfo(TObject)=nil then ;',
  '']);
  ConvertProgram;
  ActualSrc:=ConvertJSModuleToString(JSModule);
  ExpectedSrc:=LinesToStr([
    'rtl.module("program", ["system"], function () {',
    '  var $mod = this;',
    '  this.$rtti.$DynArray("TArrB", {',
    '    eltype: rtl.string',
    '  });',
    '  rtl.createClass(this, "TObject", null, function () {',
    '    this.$init = function () {',
    '      this.PublicA = [];',
    '      this.PublishedB = [];',
    '    };',
    '    this.$final = function () {',
    '      this.PublicA = undefined;',
    '      this.PublishedB = undefined;',
    '    };',
    '    var $r = this.$rtti;',
    '    $r.addField("PublishedB", $mod.$rtti["TArrB"], 4);',
    '  });',
    '  this.C = null;',
    '  $mod.$main = function () {',
    '    $mod.C.PublicA = [];',
    '    if ($mod.$rtti["TObject"] === null) ;',
    '  };',
    '});',
    '']);
  CheckDiff('TestWPO_RTTI_PublishedField',ExpectedSrc,ActualSrc);
end;

procedure TTestOptimizations.TestWPO_RTTI_TypeInfo;
var
  ActualSrc, ExpectedSrc: String;
begin
  WithTypeInfo:=true;
  StartProgram(true);
  Add('type');
  Add('  TArrA = array of char;');
  Add('  TArrB = array of string;');
  Add('var');
  Add('  A: TArrA;');
  Add('  B: TArrB;');
  Add('  p: pointer;');
  Add('begin');
  Add('  A:=nil;');
  Add('  p:=typeinfo(B);');
  ConvertProgram;
  ActualSrc:=ConvertJSModuleToString(JSModule);
  ExpectedSrc:=LinesToStr([
    'rtl.module("program", ["system"], function () {',
    '  var $mod = this;',
    '  this.$rtti.$DynArray("TArrB", {',
    '    eltype: rtl.string',
    '  });',
    '  this.A = [];',
    '  this.B = [];',
    '  this.p = null;',
    '  $mod.$main = function () {',
    '    $mod.A = [];',
    '    $mod.p = $mod.$rtti["TArrB"];',
    '  };',
    '});',
    '']);
  CheckDiff('TestWPO_RTTI_TypeInfo',ExpectedSrc,ActualSrc);
end;

procedure TTestOptimizations.TestWPO_RTTI_PrivateField;
var
  ActualSrc, ExpectedSrc: String;
begin
  WithTypeInfo:=true;
  StartProgram(true);
  Add([
  'type',
  '  TArrA = array of char;',
  '  TArrB = array of string;',
  '  TArrC = array of word;',
  '  {$RTTI explicit Fields([vcPrivate,vcProtected])}',
  '  TObject = class',
  '  private',
  '    PrivateA: TArrA;',
  '  protected',
  '    ProtectedB: TArrB;',
  '  public',
  '    PublicC: TArrC;',
  '  end;',
  'var',
  '  C: TObject;',
  'begin',
  '  if typeinfo(TObject)=nil then ;',
  '']);
  ConvertProgram;
  ActualSrc:=ConvertJSModuleToString(JSModule);
  ExpectedSrc:=LinesToStr([
    'rtl.module("program", ["system"], function () {',
    '  var $mod = this;',
    '  this.$rtti.$DynArray("TArrA", {',
    '    eltype: rtl.char',
    '  });',
    '  this.$rtti.$DynArray("TArrB", {',
    '    eltype: rtl.string',
    '  });',
    '  rtl.createClass(this, "TObject", null, function () {',
    '    this.$init = function () {',
    '      this.PrivateA = [];',
    '      this.ProtectedB = [];',
    '    };',
    '    this.$final = function () {',
    '      this.PrivateA = undefined;',
    '      this.ProtectedB = undefined;',
    '    };',
    '    var $r = this.$rtti;',
    '    $r.addField("PrivateA", $mod.$rtti["TArrA"], 0);',
    '    $r.addField("ProtectedB", $mod.$rtti["TArrB"], 1);',
    '  });',
    '  $mod.$main = function () {',
    '    if ($mod.$rtti["TObject"] === null) ;',
    '  };',
    '});',
    '']);
  CheckDiff('TestWPO_RTTI_PrivateField',ExpectedSrc,ActualSrc);
end;

procedure TTestOptimizations.TestOptShareRefs_InlineVar;
begin
  StartProgram(false);
  Add([
  '{$optimization JSShareRefs}',
  '{$modeswitch inlinevars}',
  'procedure Add(var a: longint; n: longint);',
  'begin',
  'end;',
  'procedure DoIt;',
  'begin',
  '  var i:=1;',
  '  Add(i,1);',
  '  Add(i,2);',
  'end;',
  'begin',
  '  DoIt;',
  '']);
  ConvertProgram;
  CheckSource('TestOptShareRefs_InlineVar',
    LinesToStr([ // statements
    'this.Add = function (a, n) {',
    '};',
    'this.DoIt = function () {',
    '  var i = 1;',
    '  var $ref = {',
    '    get: function () {',
    '        return i;',
    '      },',
    '    set: function (v) {',
    '        i = v;',
    '      }',
    '  };',
    '  $mod.Add($ref, 1);',
    '  $mod.Add($ref, 2);',
    '};',
    '']),
    LinesToStr([ // $mod.$main
    '$mod.DoIt();',
    '']));
end;

procedure TTestOptimizations.TestOptCombineVars_InlineVar;
begin
  StartProgram(false);
  Add([
  '{$optimization JSCombineVars}',
  '{$modeswitch inlinevars}',
  'procedure DoIt(n: longint);',
  'var a: longint;',
  'begin',
  '  var i:=n;',
  '  var j:=i+1;',
  '  a:=j;',
  '  begin',
  '    var k:=a;',
  '    var l: longint;',
  '    l:=k;',
  '  end;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptCombineVars_InlineVar',
    LinesToStr([ // statements
    'this.DoIt = function (n) {',
    '  var a = 0, i = n, j = i + 1;',
    '  a = j;',
    '  var k = a, l = 0;',
    '  l = k;',
    '};',
    '']),
    LinesToStr([ // $mod.$main
    '$mod.DoIt(1);',
    '']));
end;

procedure TTestOptimizations.TestOptOmitConstants_InlineConst;
begin
  StartProgram(false);
  Add([
  '{$optimization JSOmitConstants}',
  '{$modeswitch inlinevars}',
  'procedure DoIt(n: longint);',
  'begin',
  '  const a = 3;',
  '  const b = n+a;',
  '  n:=a+b;',
  'end;',
  'begin',
  '  DoIt(1);',
  '']);
  ConvertProgram;
  CheckSource('TestOptOmitConstants_InlineConst',
    LinesToStr([ // statements
    'this.DoIt = function (n) {',
    '  var b = n + 3;',
    '  n = 3 + b;',
    '};',
    '']),
    LinesToStr([ // $mod.$main
    '$mod.DoIt(1);',
    '']));
end;

Initialization
  RegisterTests([TTestOptimizations]);
end.

