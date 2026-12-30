{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2019  Mattias Gaertner  mattias@freepascal.org

    Pascal to Javascript converter class.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************

Abstract:
  Extends the FCL Pascal use analyzer for the language subset of pas2js.

Works:
- Array of Const marks function System.VarRecs()
- TPascalDescendantOfExt.Create marks class method NewInstance
- Collects the identifiers in asm blocks and in the precompiled JS of procedures

}
{$IFNDEF FPC_DOTTEDUNITS}
unit Pas2jsUseAnalyzer;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{$inline on}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes,
  Pascal.UseAnalyzer, Pascal.Tree, Pascal.Resolver,
  Pas2Js.Compiler.Transpiler;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes,
  PasUseAnalyzer, PasTree, PasResolver,
  FPPas2Js;
{$ENDIF FPC_DOTTEDUNITS}

type

  { TPas2JSAnalyzer }

  TPas2JSAnalyzer = class(TPasAnalyzer)
  private
    FJSNames: TPasResHashList; // case sensitive identifiers found in JavaScript
    FExportedElements: TPasAnalyzerKeySet; // tree of TPasElement
    procedure AddJSName(const aName: string);
  protected
    procedure AddJSNames(const JS: string); virtual;
    procedure AddPrecompiledNames(ImplJS: TPas2JSPrecompiledJS); virtual;
    procedure AddAsmNames(El: TPasImplAsmStatement); virtual;
    procedure CreateTree; override;
    function UseModule(aModule: TPasModule; Mode: TPAUseMode): boolean; override;
    procedure UseImplBlock(Block: TPasImplBlock; Mark: boolean); override;
    procedure UseImplElement(El: TPasImplElement); override;
    procedure UseProcedure(Proc: TPasProcedure); override;
    procedure UseExportSymbol(El: TPasExportSymbol); override;
  public
    // Releases the collected names.
    destructor Destroy; override;
    procedure UseExpr(El: TPasExpr); override;
    procedure UseConstructor(Proc: TPasConstructor; PosEl: TPasElement); virtual;
    // Returns true if El can be accessed by JSName from JavaScript or from another unit.
    function IsNameUsed(El: TPasElement; const JSName: string): boolean; virtual;
  end;

implementation

{ TPas2JSAnalyzer }

procedure TPas2JSAnalyzer.AddJSName(const aName: string);
begin
  if FJSNames.Find(aName)=nil then
    FJSNames.Add(aName,Self);
end;

procedure TPas2JSAnalyzer.AddJSNames(const JS: string);
// adds all words of JS, including words in strings and comments
const
  WordChars = ['a'..'z','A'..'Z','0'..'9','_','$',#128..#255];
var
  p, StartP, l: integer;
begin
  l:=length(JS);
  p:=1;
  while p<=l do
    if JS[p] in WordChars then
      begin
      StartP:=p;
      repeat
        inc(p);
      until (p>l) or not (JS[p] in WordChars);
      AddJSName(copy(JS,StartP,p-StartP));
      end
    else
      inc(p);
end;

procedure TPas2JSAnalyzer.AddPrecompiledNames(ImplJS: TPas2JSPrecompiledJS);
begin
  if ImplJS<>nil then
    AddJSNames(ImplJS.BodyJS);
end;

procedure TPas2JSAnalyzer.AddAsmNames(El: TPasImplAsmStatement);
begin
  if El.Tokens<>nil then
    AddJSNames(El.Tokens.Text);
end;

procedure TPas2JSAnalyzer.CreateTree;
begin
  inherited CreateTree;
  FJSNames.Free;
  FJSNames:=TPasResHashList.Create;
  FExportedElements.Free;
  FExportedElements:=CreatePasElementSet;
end;

function TPas2JSAnalyzer.UseModule(aModule: TPasModule; Mode: TPAUseMode
  ): boolean;

  procedure AddBlockNames(Block: TPasImplBlock);
  begin
    if (Block<>nil) and (Block.CustomData is TPas2JSInitialFinalizationScope) then
      AddPrecompiledNames(TPas2JSInitialFinalizationScope(Block.CustomData).ImplJS);
  end;

begin
  Result:=inherited UseModule(aModule,Mode);
  if not Result then exit;
  AddBlockNames(aModule.InitializationSection);
  AddBlockNames(aModule.FinalizationSection);
end;

procedure TPas2JSAnalyzer.UseImplBlock(Block: TPasImplBlock; Mark: boolean);
begin
  if Block is TPasImplAsmStatement then
    AddAsmNames(TPasImplAsmStatement(Block));
  inherited UseImplBlock(Block,Mark);
end;

procedure TPas2JSAnalyzer.UseImplElement(El: TPasImplElement);
begin
  if El is TPasImplAsmStatement then
    AddAsmNames(TPasImplAsmStatement(El));
  inherited UseImplElement(El);
end;

procedure TPas2JSAnalyzer.UseProcedure(Proc: TPasProcedure);
var
  IsNew: boolean;
  Scope: TPas2JSProcedureScope;
begin
  if Proc=nil then exit;
  IsNew:=not PAElementExists(Proc);
  inherited UseProcedure(Proc);
  if not IsNew or not PAElementExists(Proc) then exit;
  Scope:=Proc.CustomData as TPas2JSProcedureScope;
  if Scope.ImplProc<>nil then
    Scope:=Scope.ImplProc.CustomData as TPas2JSProcedureScope;
  AddPrecompiledNames(Scope.ImplJS);
end;

procedure TPas2JSAnalyzer.UseExportSymbol(El: TPasExportSymbol);
var
  Decl: TPasElement;
  ResolvedEl: TPasResolverResult;
begin
  inherited UseExportSymbol(El);
  Decl:=nil;
  if El.CustomData is TResolvedReference then
    Decl:=TResolvedReference(El.CustomData).Declaration
  else if El.NameExpr<>nil then
    begin
    Resolver.ComputeElement(El.NameExpr,ResolvedEl,[rcConstant]);
    Decl:=ResolvedEl.IdentEl;
    end;
  if (Decl<>nil) and not FExportedElements.ContainsItem(Decl) then
    FExportedElements.Add(Decl,false);
end;

destructor TPas2JSAnalyzer.Destroy;
begin
  inherited Destroy;
  {$IFDEF pas2js}
  FJSNames:=nil;
  {$ELSE}
  FJSNames.Free;
  {$ENDIF}
  FExportedElements.Free;
end;

procedure TPas2JSAnalyzer.UseExpr(El: TPasExpr);

  procedure CheckArgs(Args: TFPList);
  var
    i: Integer;
    ArgType: TPasType;
    ModScope: TPas2JSModuleScope;
    aMod: TPasModule;
    SystemVarRecs: TPasFunction;
  begin
    if Args=nil then exit;
    for i:=0 to Args.Count-1 do
      begin
      ArgType:=TPasArgument(Args[i]).ArgType;
      if ArgType=nil then continue;
      if (ArgType.ClassType=TPasArrayType)
          and (TPasArrayType(ArgType).ElType=nil) then
        begin
        // array of const
        aMod:=El.GetModule;
        ModScope:=NoNil(aMod.CustomData) as TPas2JSModuleScope;
        SystemVarRecs:=ModScope.SystemVarRecs;
        if SystemVarRecs=nil then
          RaiseNotSupported(20190216104347,El);
        MarkImplScopeRef(El,SystemVarRecs,psraRead);
        UseProcedure(SystemVarRecs);
        break;
        end;
      end;
  end;

var
  Ref: TResolvedReference;
  Decl: TPasElement;
begin
  if El=nil then exit;
  inherited UseExpr(El);

  Ref:=nil;
  if El.CustomData is TResolvedReference then
    begin
    // this is a reference -> mark target
    Ref:=TResolvedReference(El.CustomData);
    Decl:=Ref.Declaration;
    if Decl is TPasProcedure then
      begin
      CheckArgs(TPasProcedure(Decl).ProcType.Args);
      if Decl.ClassType=TPasConstructor then
        UseConstructor(TPasConstructor(Decl),El);
      end
    else if Decl.ClassType=TPasProperty then
      CheckArgs(Resolver.GetPasPropertyArgs(TPasProperty(Decl)));
    end;
end;

procedure TPas2JSAnalyzer.UseConstructor(Proc: TPasConstructor;
  PosEl: TPasElement);
var
  ClassScope: TPas2JSClassScope;
begin
  if Proc.Parent.ClassType=TPasClassType then
    begin
    ClassScope:=TPasClassType(Proc.Parent).CustomData as TPas2JSClassScope;
    repeat
      if ClassScope.NewInstanceFunction<>nil then
        begin
        UseProcedure(ClassScope.NewInstanceFunction);
        break;
        end;
      ClassScope:=ClassScope.AncestorScope as TPas2JSClassScope;
    until ClassScope=nil;
    end;
  if PosEl=nil then ;
end;

function TPas2JSAnalyzer.IsNameUsed(El: TPasElement; const JSName: string
  ): boolean;
begin
  if IsExport(El) or FExportedElements.ContainsItem(El) then
    exit(true);
  if (ScopeModule<>nil)
      and ((El.GetModule<>ScopeModule) or not IsModuleInternal(El)) then
    exit(true);
  Result:=FJSNames.Find(JSName)<>nil;
end;

end.

