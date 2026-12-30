{%MainUnit pasresolver.pp}
{ **********************************************************************

    This file is part of the Free Component Library
    Copyright (c) 2026  Mattias Gaertner  mattias@freepascal.org

    Pascal resolver - inline variables and constants (modeswitch InlineVars)

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 ********************************************************************** }

{ Scopes:
  The names of a "var a,b: T" statement are visible from the declaration to the
  end of its statement list. Every declaration statement has its own scope.
  The scopes are pushed twice: while parsing, because types, headers of with, for
  and on, and anonymous procedures are resolved immediately, and a second time
  by ResolveImplBlock, which resolves the other statements at the end of the
  procedure. That way a statement never sees a name declared behind it.

  Types:
  The type of "var a:=Expr" is inferred, following the rules of the compiler
  units pinlvar and ninfer. It is stored in TPasInlineVarData, while
  TPasVariable.VarType stays nil. Use GetVariableType to get the type. }

{ TPasForVarScope }

class function TPasForVarScope.IsStoredInElement: boolean;
begin
  Result:=false;
end;

class function TPasForVarScope.FreeOnPop: boolean;
begin
  Result:=false; // owned by the TPasForLoopScope
end;

{ TPasForLoopScope }

destructor TPasForLoopScope.Destroy;
begin
  FreeAndNil(VarScope);
  inherited Destroy;
end;

{ TPasResolver }

class function TPasResolver.IsInlineVar(El: TPasElement): boolean;
// true if El is an inline variable or constant or the variable of a "for var" loop
begin
  Result:=(El is TPasVariable) and (El.Parent<>nil)
    and ((El.Parent.ClassType=TPasInlineVarDeclStatement)
      or (El.Parent.ClassType=TPasImplForLoop));
end;

class function TPasResolver.IsRunTimeConst(El: TPasElement): boolean;
// true if El is an inline constant, which is a readonly variable, so it cannot
// be used in a constant expression
begin
  Result:=(El is TPasConst) and IsInlineVar(El)
    and ((TPasConst(El).VarType<>nil)
      or not (El.CustomData is TPasInlineVarData)
      or TPasInlineVarData(El.CustomData).IsRunTimeConst);
end;

class function TPasResolver.GetVariableType(El: TPasVariable): TPasType;
// the declared type or the inferred type of an inline variable
begin
  Result:=El.VarType;
  if (Result=nil) and (El.CustomData is TPasInlineVarData) then
    Result:=TPasInlineVarData(El.CustomData).InferredType;
end;

procedure TPasResolver.InsertInlineVarScope(Scope: TPasInlineVarScope);
// Push Scope onto the stack, but below the "with" scopes opened since the last
// inline scope, so that a member of a "with" hides an inline variable.
var
  i, j: Integer;
begin
  PushScope(Scope);
  i:=FScopeCount-1;
  while (i>0) and ((FScopes[i-1] is TPasWithScope)
      or (FScopes[i-1] is TPasWithExprScope)
      or (FScopes[i-1] is TPasExceptOnScope)) do
    dec(i);
  if i=FScopeCount-1 then
    exit;
  for j:=FScopeCount-1 downto i+1 do
    FScopes[j]:=FScopes[j-1];
  FScopes[i]:=Scope;
  FTopScope:=FScopes[FScopeCount-1];
end;

procedure TPasResolver.RemoveInlineVarScopes(Container: TPasImplElement);
// remove the inline scopes of the statement list or loop Container
var
  i, j: Integer;
  Scope: TPasScope;
  ScopeContainer: TPasElement;
begin
  i:=FScopeCount-1;
  while i>=0 do
    begin
    Scope:=FScopes[i];
    if Scope is TPasInlineVarScope then
      begin
      if Scope is TPasForVarScope then
        ScopeContainer:=Scope.Element
      else
        ScopeContainer:=Scope.Element.Parent;
      if ScopeContainer=Container then
        begin
        for j:=i to FScopeCount-2 do
          FScopes[j]:=FScopes[j+1];
        dec(FScopeCount);
        FScopes[FScopeCount]:=nil;
        end;
      end
    else if (Scope is TPasWithScope) or (Scope is TPasWithExprScope)
        or (Scope is TPasExceptOnScope) then
      // continue
    else
      break;
    dec(i);
    end;
  if FScopeCount>0 then
    FTopScope:=FScopes[FScopeCount-1]
  else
    FTopScope:=nil;
end;

function TPasResolver.GetInlineModeSwitches(El: TPasElement): TModeSwitches;
// the mode of the procedure of El, which can differ from the mode of the parser,
// when El is part of a specialization
begin
  while El<>nil do
    begin
    if El.CustomData is TPasProcedureScope then
      exit(TPasProcedureScope(El.CustomData).ModeSwitches);
    El:=El.Parent;
    end;
  Result:=CurrentParser.CurrentModeswitches;
end;

function TPasResolver.InDeferredWith: boolean;
// true if inside a "with" over a value of a generic template type
// -> its statements are resolved by the specialization
var
  i: Integer;
  Scope: TPasScope;
begin
  for i:=FScopeCount-1 downto 0 do
    begin
    Scope:=FScopes[i];
    if Scope is TPasWithExprScope then
      begin
      if wesfDeferredTemplate in TPasWithExprScope(Scope).Flags then
        exit(true);
      end
    else if (Scope is TPasSectionScope) or (Scope is TPasInitialFinalizationScope) then
      break;
    end;
  Result:=false;
end;

function TPasResolver.IsMemberVisibleHere(El: TPasElement): boolean;
var
  Context, Owner: TPasElement;
begin
  Result:=true;
  if not (El.Visibility in [visPrivate,visProtected,visStrictPrivate,visStrictProtected]) then
    exit;
  Owner:=El.Parent;
  if (El.Visibility in [visPrivate,visProtected]) and (El.GetModule=RootElement) then
    exit;
  Context:=GetVisibilityContext;
  case El.Visibility of
  visPrivate:
    Result:=false;
  visStrictPrivate:
    Result:=(Context<>nil) and ((Context=Owner) or Context.HasParent(Owner));
  else
    Result:=false;
    while Context<>nil do
      begin
      if (Context is TPasMembersType) and (Owner is TPasType)
          and (CheckClassIsClass(TPasType(Context),TPasType(Owner))<>cIncompatible) then
        exit(true);
      Context:=Context.Parent;
      end;
  end;
end;

procedure TPasResolver.CheckInlineVarDuplicate(El: TPasVariable);
// El is not yet in any scope
// A declaration in an enclosing statement list and in the procedure is a
// duplicate, just as if the inline variable were a normal local variable.
var
  aName: string;
  AllowDuplicates: boolean;

  procedure CheckDuplicate(Identifier: TPasIdentifier);
  begin
    if Identifier=nil then exit;
    RaiseMsg(20261230100000,nDuplicateIdentifier,sDuplicateIdentifier,
             [El.Name,GetElementSourcePosStr(Identifier.Element)],El);
  end;

  procedure CheckDuplicateEl(DuplEl: TPasElement);
  begin
    RaiseMsg(20261230100100,nDuplicateIdentifier,sDuplicateIdentifier,
             [El.Name,GetElementSourcePosStr(DuplEl)],El);
  end;

  procedure CheckMember(Identifier: TPasIdentifier);
  begin
    if (Identifier<>nil) and IsMemberVisibleHere(Identifier.Element) then
      CheckDuplicate(Identifier);
  end;

  procedure CheckLabels(Body: TProcedureBody);
  var
    i: Integer;
    Decl: TPasElement;
  begin
    if Body=nil then exit;
    for i:=0 to Body.Declarations.Count-1 do
      begin
      Decl:=TPasElement(Body.Declarations[i]);
      if (Decl.ClassType=TPasLabels)
          and (TPasLabels(Decl).Labels.IndexOf(aName)>=0) then
        CheckDuplicateEl(Decl);
      end;
  end;

  procedure CheckProc(ProcScope: TPasProcedureScope);
  var
    Proc, DeclProc: TPasProcedure;
    i: Integer;
    Arg: TPasArgument;
    ClassScope: TPasClassScope;
  begin
    CheckDuplicate(ProcScope.FindLocalIdentifier(aName));
    Proc:=ProcScope.Element as TPasProcedure;
    CheckLabels(Proc.Body);
    // the implementation can omit the parameters
    DeclProc:=ProcScope.DeclarationProc;
    if (DeclProc<>nil) and (Proc.ProcType.Args.Count=0) then
      for i:=0 to DeclProc.ProcType.Args.Count-1 do
        begin
        Arg:=TPasArgument(DeclProc.ProcType.Args[i]);
        if SameText(Arg.Name,aName) then
          CheckDuplicateEl(Arg);
        end;
    if AllowDuplicates then exit;
    // a function's own name is its result
    if (Proc is TPasFunction)
        and SameText(copy(Proc.Name,LastDelimiter('.',Proc.Name)+1,length(Proc.Name)),aName) then
      CheckDuplicateEl(Proc);
    if ProcScope.ClassRecScope is TPasClassScope then
      begin
      ClassScope:=TPasClassScope(ProcScope.ClassRecScope);
      while ClassScope<>nil do
        begin
        CheckMember(ClassScope.FindLocalIdentifier(aName));
        ClassScope:=ClassScope.AncestorScope;
        end;
      end
    else if ProcScope.ClassRecScope<>nil then
      CheckMember(ProcScope.ClassRecScope.FindLocalIdentifier(aName));
  end;

  procedure CheckSection(SectionScope: TPasSectionScope);
  var
    Identifier: TPasIdentifier;
  begin
    Identifier:=SectionScope.FindLocalIdentifier(aName);
    if Identifier=nil then exit;
    if (Identifier.Kind=pikNamespace) or (Identifier.Element is TPasModule)
        or (Identifier.Element is TPasUsesUnit) then
      exit; // the name of a unit can be hidden
    CheckDuplicate(Identifier);
  end;

var
  i: Integer;
  Scope: TPasScope;
  Module: TPasModule;
begin
  if FSpecializingInlineVars then
    exit; // was checked in the generic
  aName:=El.Name;
  AllowDuplicates:=msDuplicateNames in GetInlineModeSwitches(El);
  for i:=FScopeCount-1 downto 0 do
    begin
    Scope:=FScopes[i];
    if (Scope is TPasInlineVarScope) or (Scope is TPasExceptOnScope) then
      CheckDuplicate(TPasIdentifierScope(Scope).FindLocalIdentifier(aName))
    else if Scope is TPasWithExprScope then
      begin
      if (not AllowDuplicates) and (TPasWithExprScope(Scope).Scope<>nil) then
        CheckMember(TPasWithExprScope(Scope).Scope.FindIdentifier(aName));
      end
    else if Scope is TPasProcedureScope then
      begin
      CheckProc(TPasProcedureScope(Scope));
      break;
      end
    else if Scope is TPasSectionScope then
      begin
      CheckSection(TPasSectionScope(Scope));
      if Scope.Element is TImplementationSection then
        begin
        Module:=RootElement;
        if (Module.InterfaceSection<>nil)
            and (Module.InterfaceSection.CustomData is TPasSectionScope) then
          CheckSection(TPasSectionScope(Module.InterfaceSection.CustomData));
        end;
      break;
      end;
    end;
end;

procedure TPasResolver.BeginInlineVars(El: TPasInlineVarDeclStatement);
// the names of El are visible from here
var
  Scope: TPasInlineVarScope;
  i: Integer;
  Decl: TPasElement;
begin
  Scope:=TPasInlineVarScope(CreateScope(El,TPasInlineVarScope));
  for i:=0 to El.Declarations.Count-1 do
    begin
    Decl:=TPasElement(El.Declarations[i]);
    if not (Decl is TPasVariable) then
      continue; // e.g. TPasAttributes
    if Scope.FindLocalIdentifier(Decl.Name)<>nil then
      RaiseMsg(20261230100200,nDuplicateIdentifier,sDuplicateIdentifier,
        [Decl.Name,GetElementSourcePosStr(Scope.FindLocalIdentifier(Decl.Name).Element)],Decl);
    CheckInlineVarDuplicate(TPasVariable(Decl));
    Scope.AddIdentifier(Decl.Name,Decl,pikSimple);
    end;
  InsertInlineVarScope(Scope);
end;

function TPasResolver.AddInlineVarData(El: TPasVariable): TPasInlineVarData;
begin
  if El.CustomData is TPasInlineVarData then
    exit(TPasInlineVarData(El.CustomData));
  Result:=TPasInlineVarData.Create;
  AddResolveData(El,Result,lkModule);
end;

procedure TPasResolver.FinishInlineVar(El: TPasVariable);
var
  Data: TPasInlineVarData;
  LeftResolved: TPasResolverResult;
  Value: TResEvalValue;
  VarType: TPasType;
begin
  Data:=AddInlineVarData(El);
  Data.IsRunTimeConst:=true;
  VarType:=El.VarType;
  if VarType<>nil then
    begin
    CheckUseAsType(VarType,20261230100300,El);
    if VarType.Parent=El then
      FinishSubElementType(El,VarType);
    end;
  if El.Expr=nil then
    exit;
  if InDeferredWith then
    exit; // resolved by the specialization
  ResolveExpr(El.Expr,rraRead);
  if VarType=nil then
    begin
    if (El is TPasConst)
        and not (msDelphi in GetInlineModeSwitches(El)) then
      begin
      Value:=nil;
      if not (El.Expr is TProcedureExpr) then
        Value:=Eval(El.Expr,[]);
      Data.IsRunTimeConst:=(Value=nil) and not IsTemplateConstExpr(El.Expr);
      ReleaseEvalValue(Value);
      if not Data.IsRunTimeConst then
        exit; // a constant without a type
      end;
    VarType:=InferInlineVarType(El.Expr,El);
    Data.InferredType:=VarType;
    if (El.Expr is TParamsExpr) and (TParamsExpr(El.Expr).Kind=pekSet)
        and (VarType is TPasArrayType) then
      begin
      CheckInferredArray(TParamsExpr(El.Expr),TPasArrayType(VarType).ElType);
      MarkArrayExprRecursive(El.Expr,TPasArrayType(VarType));
      end;
    exit;
    end;
  ComputeElement(VarType,LeftResolved,[rcType]);
  LeftResolved.IdentEl:=El;
  LeftResolved.Flags:=[rrfReadable,rrfWritable];
  CheckAssignExpr(LeftResolved,El.Expr);
end;

function TPasResolver.IsTemplateConstExpr(Expr: TPasExpr): boolean;
// true if Expr depends on a generic parameter and is a constant once it is
// specialized, e.g. a constant parameter, SizeOf(T) or Default(T)

  function IsConstExpr(E: TPasExpr; out UsesTemplate: boolean): boolean;
  var
    C: TClass;
    Ref: TPasElement;
    RightUses: boolean;
    ParamResolved: TPasResolverResult;
  begin
    Result:=false;
    UsesTemplate:=false;
    if E=nil then exit;
    C:=E.ClassType;
    if C=TPrimitiveExpr then
      begin
      if TPrimitiveExpr(E).Kind<>pekIdent then
        exit(true);
      if not (E.CustomData is TResolvedReference) then exit;
      Ref:=TResolvedReference(E.CustomData).Declaration;
      if Ref is TPasGenericTemplateType then
        begin
        UsesTemplate:=true;
        Result:=TPasGenericTemplateType(Ref).IsConst;
        end
      else if Ref is TPasEnumValue then
        Result:=true
      else if Ref is TPasConst then
        begin
        if (TPasConst(Ref).VarType<>nil) or IsRunTimeConst(Ref) then exit;
        Result:=IsConstExpr(TPasConst(Ref).Expr,UsesTemplate);
        end;
      end
    else if C=TBoolConstExpr then
      Result:=true
    else if C=TUnaryExpr then
      begin
      if TUnaryExpr(E).OpCode in [eopAdd,eopSubtract,eopNot] then
        Result:=IsConstExpr(TUnaryExpr(E).Operand,UsesTemplate);
      end
    else if C=TBinaryExpr then
      begin
      if TBinaryExpr(E).OpCode in [eopNone,eopSubIdent,eopAs,eopIs,eopIsNot] then exit;
      if not IsConstExpr(TBinaryExpr(E).left,UsesTemplate) then exit;
      if not IsConstExpr(TBinaryExpr(E).right,RightUses) then exit;
      UsesTemplate:=UsesTemplate or RightUses;
      Result:=true;
      end
    else if C=TParamsExpr then
      begin
      if (TParamsExpr(E).Kind<>pekFuncParams) or (length(TParamsExpr(E).Params)<>1) then exit;
      if not IsSizeIntrinsic(TParamsExpr(E)) and not IsDefaultIntrinsic(TParamsExpr(E)) then exit;
      ComputeElement(TParamsExpr(E).Params[0],ParamResolved,[rcNoImplicitProc]);
      UsesTemplate:=(ParamResolved.LoTypeEl<>nil) and IsGenericTemplType(ParamResolved);
      Result:=UsesTemplate;
      end;
  end;

var
  UsesTemplate: boolean;
begin
  Result:=IsConstExpr(Expr,UsesTemplate) and UsesTemplate;
end;

function TPasResolver.IsDefaultIntrinsic(Params: TParamsExpr): boolean;
var
  Decl: TPasElement;
begin
  Result:=false;
  if Params.Kind<>pekFuncParams then exit;
  if not (Params.Value.CustomData is TResolvedReference) then exit;
  Decl:=TResolvedReference(Params.Value.CustomData).Declaration;
  Result:=(Decl.CustomData is TResElDataBuiltInProc)
    and (TResElDataBuiltInProc(Decl.CustomData).BuiltIn=bfDefault);
end;

function TPasResolver.IsSizeIntrinsic(Params: TParamsExpr): boolean;
// an intrinsic whose constant result is typed like a literal
var
  Ref: TPasElement;
begin
  Result:=false;
  if Params.Kind<>pekFuncParams then exit;
  if not (Params.Value.CustomData is TResolvedReference) then exit;
  Ref:=TResolvedReference(Params.Value.CustomData).Declaration;
  if not (Ref.CustomData is TResElDataBuiltInProc) then exit;
  Result:=SameText(Ref.Name,'SizeOf') or SameText(Ref.Name,'BitSizeOf')
    or SameText(Ref.Name,'Length');
end;

procedure TPasResolver.RaiseInlineVarType(Id: TMaxPrecInt; ErrorEl: TPasElement);
begin
  RaiseMsg(Id,nInlineVarTypeCannotBeInferred,sInlineVarTypeCannotBeInferred,[],ErrorEl);
end;

procedure TPasResolver.CheckInferredArray(Params: TParamsExpr; ElType: TPasType);
// check the elements of an array constructor against the inferred type
var
  i: Integer;
  Param: TPasExpr;
  ElResolved: TPasResolverResult;
begin
  for i:=0 to length(Params.Params)-1 do
    begin
    Param:=Params.Params[i];
    if (Param is TParamsExpr) and (TParamsExpr(Param).Kind=pekSet)
        and (ElType is TPasArrayType) then
      CheckInferredArray(TParamsExpr(Param),TPasArrayType(ElType).ElType)
    else
      begin
      ComputeElement(ElType,ElResolved,[rcType]);
      ElResolved.Flags:=[rrfReadable,rrfWritable];
      CheckAssignExpr(ElResolved,Param);
      end;
    end;
end;

function TPasResolver.HasRangeParam(Params: TParamsExpr): boolean;
// true for e.g. ['a'..'c'], which is a set and never an array
var
  i: Integer;
begin
  for i:=0 to length(Params.Params)-1 do
    if (Params.Params[i] is TBinaryExpr) and (Params.Params[i].Kind=pekRange) then
      exit(true);
  Result:=false;
end;

function TPasResolver.CreateInferredArrayType(ElType: TPasType; El: TPasVariable): TPasType;
begin
  Result:=TPasArrayType(CreateOwnedElement(TPasArrayType,'',El));
  Result.SourceFilename:=El.SourceFilename;
  Result.SourceLinenumber:=El.SourceLinenumber;
  TPasArrayType(Result).ElType:=ElType;
end;

function TPasResolver.InferFuncRefType(Expr: TProcedureExpr; El: TPasVariable): TPasType;
// the type "reference to" with the signature of the anonymous function

  function New(AClass: TPTreeElement; const aName: string; aParent: TPasElement): TPasElement;
  begin
    Result:=CreateOwnedElement(AClass,aName,aParent);
    Result.SourceFilename:=El.SourceFilename;
    Result.SourceLinenumber:=El.SourceLinenumber;
  end;

var
  ProcType, RefType: TPasProcedureType;
  i: Integer;
  Arg, RefArg: TPasArgument;
  ResultEl: TPasResultElement;
begin
  if not (msFunctionReferences in GetInlineModeSwitches(El)) then
    RaiseInlineVarType(20261230100400,Expr);
  ProcType:=Expr.Proc.ProcType;
  if ProcType is TPasFunctionType then
    begin
    RefType:=TPasFunctionType(New(TPasFunctionType,'',El));
    ResultEl:=TPasResultElement(New(TPasResultElement,'Result',RefType));
    ResultEl.ResultType:=TPasFunctionType(ProcType).ResultEl.ResultType;
    TPasFunctionType(RefType).ResultEl:=ResultEl;
    end
  else
    RefType:=TPasProcedureType(New(TPasProcedureType,'',El));
  RefType.IsReferenceTo:=true;
  RefType.CallingConvention:=ProcType.CallingConvention;
  RefType.VarArgsType:=ProcType.VarArgsType;
  for i:=0 to ProcType.Args.Count-1 do
    begin
    Arg:=TPasArgument(ProcType.Args[i]);
    RefArg:=TPasArgument(New(TPasArgument,Arg.Name,RefType));
    RefArg.Access:=Arg.Access;
    RefArg.ArgType:=Arg.ArgType;
    RefType.Args.Add(RefArg);
    end;
  Result:=RefType;
end;

function TPasResolver.GetInferBaseType(bt: TResolverBaseType): TPasType;
// the type of a constant of an inline declaration
begin
  Result:=FBaseTypes[bt];
  if Result<>nil then exit;
  // not every target has all types
  case bt of
  btExtended: Result:=FBaseTypes[BaseTypeExtended];
  {$ifdef HasInt64}
  btInt64: Result:=FBaseTypes[btIntDouble];
  btQWord: Result:=FBaseTypes[btUIntDouble];
  {$endif}
  btWideChar: Result:=FBaseTypes[btChar];
  btUnicodeString: Result:=FBaseTypes[btString];
  end;
end;

function TPasResolver.IsUntypedConstText(Expr: TPasExpr): boolean;
// true if Expr is a char or string constant without explicit typecast

  function IsConstCharIndex(Params: TParamsExpr): boolean;
  // e.g. 'abc'[1]
  begin
    Result:=(Params.Kind=pekArrayParams) and (length(Params.Params)=1)
      and IsUntypedConstText(Params.Value);
  end;

var
  Ref: TPasElement;
begin
  Result:=false;
  if Expr=nil then exit;
  if Expr.ClassType=TPrimitiveExpr then
    case TPrimitiveExpr(Expr).Kind of
    pekString,pekStringMultiLine:
      Result:=true;
    pekIdent:
      if Expr.CustomData is TResolvedReference then
        begin
        Ref:=TResolvedReference(Expr.CustomData).Declaration;
        Result:=(Ref is TPasConst) and (TPasConst(Ref).VarType=nil)
          and not IsRunTimeConst(Ref)
          and IsUntypedConstText(TPasConst(Ref).Expr);
        end;
    end
  else if Expr.ClassType=TBinaryExpr then
    begin
    if TBinaryExpr(Expr).OpCode=eopAdd then
      Result:=IsUntypedConstText(TBinaryExpr(Expr).left)
        and IsUntypedConstText(TBinaryExpr(Expr).right)
    else if TBinaryExpr(Expr).OpCode=eopSubIdent then
      // e.g. unit1.c
      Result:=IsUntypedConstText(TBinaryExpr(Expr).right);
    end
  else if Expr.ClassType=TParamsExpr then
    Result:=IsConstCharIndex(TParamsExpr(Expr));
end;

function TPasResolver.IsConstReal(Expr: TPasExpr; out HasOwnType: boolean): boolean;
// true if Expr is a constant number
// HasOwnType: true if a part has an explicit typecast
var
  Ref: TPasElement;
  RightTyped: boolean;
  Value: TResEvalValue;
  ValueResolved: TPasResolverResult;
begin
  Result:=false;
  HasOwnType:=false;
  if Expr=nil then exit;
  if Expr.ClassType=TPrimitiveExpr then
    case TPrimitiveExpr(Expr).Kind of
    pekNumber:
      Result:=true;
    pekIdent:
      if Expr.CustomData is TResolvedReference then
        begin
        Ref:=TResolvedReference(Expr.CustomData).Declaration;
        if (Ref is TPasConst) and (TPasConst(Ref).VarType=nil) and not IsRunTimeConst(Ref) then
          Result:=IsConstReal(TPasConst(Ref).Expr,HasOwnType);
        end;
    end
  else if Expr.ClassType=TUnaryExpr then
    begin
    if TUnaryExpr(Expr).OpCode in [eopAdd,eopSubtract] then
      Result:=IsConstReal(TUnaryExpr(Expr).Operand,HasOwnType);
    end
  else if Expr.ClassType=TBinaryExpr then
    begin
    if TBinaryExpr(Expr).OpCode=eopSubIdent then
      exit(IsConstReal(TBinaryExpr(Expr).right,HasOwnType));
    if TBinaryExpr(Expr).OpCode=eopNone then
      exit;
    Result:=IsConstReal(TBinaryExpr(Expr).left,HasOwnType)
      and IsConstReal(TBinaryExpr(Expr).right,RightTyped);
    HasOwnType:=HasOwnType or (Result and RightTyped);
    end
  else if (Expr.ClassType=TParamsExpr) and (TParamsExpr(Expr).Kind=pekFuncParams) then
    begin
    ComputeElement(TParamsExpr(Expr).Value,ValueResolved,[rcNoImplicitProc]);
    if ValueResolved.IdentEl is TPasType then
      begin
      // typecast
      HasOwnType:=true;
      if length(TParamsExpr(Expr).Params)=1 then
        Result:=IsConstReal(TParamsExpr(Expr).Params[0],RightTyped);
      end
    else
      begin
      Value:=Eval(Expr,[]);
      Result:=Value<>nil;
      ReleaseEvalValue(Value);
      end;
    end;
end;

function TPasResolver.GetInferIntOfType(bt: TResolverBaseType): TPRInferInt;
begin
  Result:=Default(TPRInferInt);
  Result.Kind:=bt;
  if bt=btUIntMax then
    begin
    Result.MinVal:=0;
    Result.MaxVal:=High(TMaxPrecInt);
    end
  else if not GetIntegerRange(bt,Result.MinVal,Result.MaxVal) then
    RaiseInternalError(20261230100500,BaseTypeNames[bt]);
end;

function TPasResolver.GetInferIntOfValue(Value: TMaxPrecInt; IsUInt: boolean): TPRInferInt;
// a constant without type: the smallest type that can hold Value
// IsUInt: Value is the bit pattern of a number above High(Int64)
var
  bt: TResolverBaseType;
begin
  if IsUInt then
    bt:=btUIntMax
  else if Value>=0 then
    begin
    if Value<=High(ShortInt) then
      bt:=btShortInt
    else if Value<=High(Byte) then
      bt:=btByte
    else if Value<=High(SmallInt) then
      bt:=btSmallInt
    else if Value<=High(Word) then
      bt:=btWord
    else if Value<=High(LongInt) then
      bt:=btLongint
    else if Value<=High(LongWord) then
      bt:=btLongWord
    else
      bt:=btIntMax;
    end
  else if Value>=Low(ShortInt) then
    bt:=btShortInt
  else if Value>=Low(SmallInt) then
    bt:=btSmallInt
  else if Value>=Low(LongInt) then
    bt:=btLongint
  else
    bt:=btIntMax;
  Result:=GetInferIntOfType(bt);
  Result.IsConst:=true;
  Result.IsUntyped:=true;
  Result.Value:=Value;
  Result.ValueIsUInt:=IsUInt;
end;

function TPasResolver.GetInferIntClass(const Int: TPRInferInt): TResolverBaseType;
// the type an operand is computed in: LongInt, unless its values need another
begin
  if Int.Kind=btUIntMax then
    Result:=btUIntMax
  else if (Int.MinVal<Low(LongInt)) or (Int.MaxVal>High(LongWord)) then
    Result:=btIntMax
  else if Int.MaxVal<=High(LongInt) then
    Result:=btLongint
  else if Int.MinVal>=0 then
    Result:=btLongWord
  else
    Result:=btIntMax;
end;

function TPasResolver.GetInferIntOperand(const Int, Other: TPRInferInt): TPRInferInt;
// the type of the operand Int beside Other:
// a constant without type takes the type of the other operand if it fits
var
  Fits: Boolean;
begin
  Result:=Int;
  if not Int.IsUntyped then exit;
  if Int.ValueIsUInt then
    Fits:=Other.Kind=btUIntMax
  else if Other.Kind=btUIntMax then
    Fits:=Int.Value>=0
  else
    Fits:=(Int.Value>=Other.MinVal) and (Int.Value<=Other.MaxVal);
  if not Fits then exit;
  Result.Kind:=Other.Kind;
  Result.MinVal:=Other.MinVal;
  Result.MaxVal:=Other.MaxVal;
end;

function TPasResolver.GetInferIntCommonClass(const Left, Right: TPRInferInt): TResolverBaseType;
// the type an operation on Left and Right is computed in
var
  LeftClass, RightClass: TResolverBaseType;
begin
  LeftClass:=GetInferIntClass(Left);
  RightClass:=GetInferIntClass(Right);
  if (LeftClass=btUIntMax) or (RightClass=btUIntMax) then
    Result:=btUIntMax
  else if (LeftClass=btIntMax) or (RightClass=btIntMax) then
    Result:=btIntMax
  else if LeftClass=RightClass then
    Result:=LeftClass
  else if (Left.MinVal<0) or (Right.MinVal<0) then
    // LongWord and a signed type
    Result:=btIntMax
  else
    Result:=btLongWord;
end;

function TPasResolver.GetInferIntBitwise(OpCode: TExprOpCode; const Left,
  Right: TPRInferInt): TResolverBaseType;
// the type of "and", "or" and "xor"

  function IsSmall(const Int: TPRInferInt): boolean;
  begin
    Result:=Int.Kind in [btByte,btShortInt,btWord,btSmallInt];
  end;

  function GetUnion: TResolverBaseType;
  // the smallest type for the values of both, keeping the sign if equal
  var
    MinVal, MaxVal: TMaxPrecInt;
    LeftSigned, RightSigned: Boolean;
  begin
    MinVal:=Min(Left.MinVal,Right.MinVal);
    MaxVal:=Max(Left.MaxVal,Right.MaxVal);
    if (MinVal>=Low(ShortInt)) and (MaxVal<=High(ShortInt)) then
      Result:=btShortInt
    else if (MinVal>=0) and (MaxVal<=High(Byte)) then
      Result:=btByte
    else if (MinVal>=Low(SmallInt)) and (MaxVal<=High(SmallInt)) then
      Result:=btSmallInt
    else if (MinVal>=0) and (MaxVal<=High(Word)) then
      Result:=btWord
    else
      Result:=btLongint;
    LeftSigned:=Left.MinVal<0;
    RightSigned:=Right.MinVal<0;
    if (LeftSigned=RightSigned)
        and (LeftSigned<>(Result in btAllSignedInteger)) then
      case Result of
      btShortInt: Result:=btByte;
      btByte: Result:=btSmallInt;
      btSmallInt: Result:=btWord;
      btWord: Result:=btLongint;
      btLongint: Result:=btLongWord;
      end;
  end;

var
  L, R: TPRInferInt;
begin
  L:=GetInferIntOperand(Left,Right);
  R:=GetInferIntOperand(Right,Left);
  if (Left.IsConst and Right.IsConst) or not (IsSmall(L) and IsSmall(R)) then
    Result:=GetInferIntCommonClass(L,R)
  else
    Result:=GetUnion;
  if (OpCode=eopAnd) and (Result=btIntMax)
      and (GetInferIntClass(L) in [btLongint,btLongWord])
      and (GetInferIntClass(R) in [btLongint,btLongWord]) then
    // "and" with a LongWord leaves no other bits
    Result:=btLongWord;
end;

function TPasResolver.InferInt(Expr: TPasExpr; out Int: TPRInferInt): boolean;
// Returns false if Expr is no integer.

  function IsIntResult(const R: TPasResolverResult): boolean;
  begin
    Result:=(rrfReadable in R.Flags) and (R.BaseType in btAllInteger)
      {$ifdef HasInt64}and (R.BaseType<>btComp){$endif};
  end;

  function EvalInt(E: TPasExpr; out Value: TMaxPrecInt; out IsUInt: boolean): boolean;
  var
    EvalValue: TResEvalValue;
  begin
    Result:=false;
    Value:=0;
    IsUInt:=false;
    EvalValue:=Eval(E,[]);
    if EvalValue=nil then exit;
    case EvalValue.Kind of
    revkInt:
      begin
      Value:=TResEvalInt(EvalValue).Int;
      Result:=true;
      end;
    {$ifdef HasInt64}
    revkUInt:
      begin
      {$push}{$R-}
      Value:=TMaxPrecInt(TResEvalUInt(EvalValue).UInt);
      {$pop}
      IsUInt:=TResEvalUInt(EvalValue).UInt>TMaxPrecUInt(High(TMaxPrecInt));
      Result:=true;
      end;
    {$endif}
    end;
    ReleaseEvalValue(EvalValue);
  end;

  procedure SetTyped(const R: TPasResolverResult);
  // Expr has its own type
  begin
    Int:=Default(TPRInferInt);
    if not IntegerStorageOf(R,Int.Kind,Int.MinVal,Int.MaxVal) then
      Int:=GetInferIntOfType(GetActualBaseType(R.BaseType));
    Int.TypeEl:=R.HiTypeEl;
  end;

  function ShiftConst(const Left: TPRInferInt; LeftClass: TResolverBaseType;
    OpCode: TExprOpCode; Count: TMaxPrecInt): TPRInferInt;
  // the bits are shifted in the type of the left operand
  var
    Value: TMaxPrecInt;
  begin
    {$push}{$R-}{$Q-}
    if LeftClass in [btLongint,btLongWord] then
      begin
      Value:=Left.Value and $ffffffff;
      Count:=Count and 31;
      if OpCode=eopShl then
        Value:=(Value shl Count) and $ffffffff
      else
        Value:=Value shr Count;
      if (LeftClass=btLongint) and (Value>High(LongInt)) then
        dec(Value,TMaxPrecInt($100000000));
      Result:=GetInferIntOfValue(Value,false);
      end
    else
      begin
      Result:=GetInferIntOfType(LeftClass);
      Result.IsConst:=true;
      Count:=Count and 63;
      if OpCode=eopShl then
        Result.Value:=Left.Value shl Count
      else
        Result.Value:=Left.Value shr Count;
      Result.ValueIsUInt:=(LeftClass=btUIntMax) and (Result.Value<0);
      end;
    {$pop}
  end;

  procedure SetConstOperation(aClass: TResolverBaseType; KeepClass: boolean);
  // Expr is an operation on constants, computed in the type aClass
  var
    Value: TMaxPrecInt;
    IsUInt: boolean;
  begin
    if not EvalInt(Expr,Value,IsUInt) then
      begin
      Int:=GetInferIntOfType(aClass);
      Int.TypeEl:=GetInferBaseType(aClass);
      end
    else if KeepClass and (aClass in [btIntMax,btUIntMax]) then
      begin
      Int:=GetInferIntOfType(aClass);
      Int.IsConst:=true;
      Int.Value:=Value;
      Int.ValueIsUInt:=IsUInt;
      Int.TypeEl:=GetInferBaseType(aClass);
      end
    else
      Int:=GetInferIntOfValue(Value,IsUInt);
  end;

var
  C: TClass;
  R: TPasResolverResult;
  Left, Right: TPRInferInt;
  Bin: TBinaryExpr;
  aClass: TResolverBaseType;
  Decl: TPasElement;
begin
  Result:=false;
  Int:=Default(TPRInferInt);
  ComputeElement(Expr,R,GetInferFlags(Expr));
  if not IsIntResult(R) then exit;
  Result:=true;

  C:=Expr.ClassType;
  if C=TPrimitiveExpr then
    begin
    if TPrimitiveExpr(Expr).Kind=pekNumber then
      begin
      if EvalInt(Expr,Left.Value,Left.ValueIsUInt) then
        begin
        Int:=GetInferIntOfValue(Left.Value,Left.ValueIsUInt);
        exit;
        end;
      end
    else if (TPrimitiveExpr(Expr).Kind=pekIdent)
        and (Expr.CustomData is TResolvedReference) then
      begin
      Decl:=TResolvedReference(Expr.CustomData).Declaration;
      if (Decl is TPasConst) and (TPasConst(Decl).VarType=nil)
          and (TPasConst(Decl).Expr<>nil) and not IsRunTimeConst(Decl) then
        begin
        // a named constant is as its value
        Result:=InferInt(TPasConst(Decl).Expr,Int);
        if Result and Int.IsUntyped and not Int.ValueIsUInt
            and (Int.Value=High(LongInt)) then
          begin
          // MaxInt is a LongInt
          Int.IsUntyped:=false;
          Int.TypeEl:=GetInferBaseType(btLongint);
          end;
        exit;
        end;
      end;
    end
  else if C=TBinaryExpr then
    begin
    Bin:=TBinaryExpr(Expr);
    case Bin.OpCode of
    eopSubIdent:
      if (R.IdentEl is TPasConst) then
        begin
        // e.g. unit1.c
        Result:=InferInt(Bin.right,Int);
        exit;
        end;
    eopAdd,eopSubtract,eopMultiply,eopDiv,eopMod,eopPower,eopAnd,eopOr,eopXor,eopShl,eopShr:
      if (R.IdentEl=nil) and InferInt(Bin.left,Left) and InferInt(Bin.right,Right) then
        begin
        if Bin.OpCode in [eopShl,eopShr] then
          begin
          aClass:=GetInferIntClass(Left);
          if Left.IsConst and Right.IsConst then
            begin
            Int:=ShiftConst(Left,aClass,Bin.OpCode,Right.Value);
            if Int.TypeEl=nil then
              Int.TypeEl:=GetInferBaseType(Int.Kind);
            exit;
            end;
          end
        else if Bin.OpCode=eopPower then
          aClass:=btIntMax
        else if Bin.OpCode in [eopAnd,eopOr,eopXor] then
          aClass:=GetInferIntBitwise(Bin.OpCode,Left,Right)
        else
          aClass:=GetInferIntCommonClass(GetInferIntOperand(Left,Right),
                                         GetInferIntOperand(Right,Left));
        if Left.IsConst and Right.IsConst then
          SetConstOperation(aClass,true)
        else
          begin
          Int:=GetInferIntOfType(aClass);
          Int.TypeEl:=GetInferBaseType(aClass);
          end;
        exit;
        end;
    end;
    end
  else if C=TUnaryExpr then
    begin
    if (TUnaryExpr(Expr).OpCode in [eopAdd,eopSubtract,eopNot])
        and InferInt(TUnaryExpr(Expr).Operand,Left) then
      begin
      aClass:=GetInferIntClass(Left);
      case TUnaryExpr(Expr).OpCode of
      eopAdd:
        if Left.IsConst then
          begin
          Int:=Left;
          exit;
          end;
      eopSubtract:
        begin
        if (aClass=btLongWord) or (Left.IsConst and Left.ValueIsUInt) then
          aClass:=btIntMax;
        if Left.IsConst then
          begin
          SetConstOperation(aClass,false);
          exit;
          end;
        end;
      eopNot:
        begin
        if not Left.IsConst then
          begin
          // keeps the type of the operand
          Int:=Left;
          exit;
          end;
        {$push}{$R-}{$Q-}
        if aClass=btLongWord then
          Int:=GetInferIntOfValue((not Left.Value) and $ffffffff,false)
        else if aClass=btLongint then
          Int:=GetInferIntOfValue(not Left.Value,false)
        else
          begin
          Int:=GetInferIntOfType(aClass);
          Int.IsConst:=true;
          Int.Value:=not Left.Value;
          Int.ValueIsUInt:=(aClass=btUIntMax) and (Int.Value<0);
          Int.TypeEl:=GetInferBaseType(aClass);
          end;
        {$pop}
        exit;
        end;
      end;
      Int:=GetInferIntOfType(aClass);
      Int.TypeEl:=GetInferBaseType(aClass);
      exit;
      end;
    end
  else if (C=TParamsExpr) and IsSizeIntrinsic(TParamsExpr(Expr)) then
    begin
    if EvalInt(Expr,Left.Value,Left.ValueIsUInt) then
      begin
      Int:=GetInferIntOfValue(Left.Value,Left.ValueIsUInt);
      exit;
      end;
    end;

  // a variable, function result, typecast, ...
  SetTyped(R);
  if (C=TParamsExpr)
      and not IsDefaultIntrinsic(TParamsExpr(Expr)) // Default(T) has the type T
      and EvalInt(Expr,Left.Value,Left.ValueIsUInt) then
    begin
    Int.IsConst:=true;
    Int.Value:=Left.Value;
    Int.ValueIsUInt:=Left.ValueIsUInt;
    end;
end;

function TPasResolver.GetInferIntType(const Int: TPRInferInt): TPasType;
// the type an integer expression gives a declaration
begin
  if Int.IsUntyped
      or (Int.IsConst and (Int.Kind in [btByte,btShortInt,btWord,btSmallInt])) then
    // a constant is at least a LongInt
    Result:=GetInferBaseType(GetInferIntClass(Int))
  else if Int.TypeEl<>nil then
    Result:=Int.TypeEl
  else
    Result:=GetInferBaseType(Int.Kind);
end;

function TPasResolver.GetInferFlags(El: TPasElement): TPasResolverComputeFlags;
begin
  Result:=[rcSetReferenceFlags];
  if not (msTPProcVar in GetInlineModeSwitches(El)) then
    Include(Result,rcNoImplicitProcType);
end;

function TPasResolver.InferArrayElType(Params: TParamsExpr; El: TPasVariable): TPasType;
// the common type of the elements of an array constructor

var
  Items: TPasExprArray; // the elements and the bounds of the ranges

  procedure CollectItems;
  var
    i, Cnt: Integer;
    Param: TPasExpr;
  begin
    Items:=nil;
    SetLength(Items,2*length(Params.Params));
    Cnt:=0;
    for i:=0 to length(Params.Params)-1 do
      begin
      Param:=Params.Params[i];
      if (Param is TBinaryExpr) and (Param.Kind=pekRange) then
        begin
        Items[Cnt]:=TBinaryExpr(Param).left;
        inc(Cnt);
        Param:=TBinaryExpr(Param).right;
        end;
      Items[Cnt]:=Param;
      inc(Cnt);
      end;
    SetLength(Items,Cnt);
  end;

  function IsTextElement(const R: TPasResolverResult): boolean;
  begin
    Result:=(rrfReadable in R.Flags) and (R.BaseType in btAllStringAndChars);
  end;

  function CombineReal(OldType, NewType: TPasType): TPasType;
  const
    btRealSizes = [btSingle,btDouble,btExtended,btCExtended];

    function GetSize(bt: TResolverBaseType): integer;
    begin
      case bt of
      btSingle: Result:=4;
      btDouble: Result:=8;
      else Result:=10;
      end;
    end;

  var
    OldResolved, NewResolved: TPasResolverResult;
  begin
    if (OldType=nil) or IsSameType(OldType,NewType,prraNone) then
      exit(NewType);
    ComputeElement(OldType,OldResolved,[rcType]);
    ComputeElement(NewType,NewResolved,[rcType]);
    if (OldResolved.BaseType in btRealSizes) and (NewResolved.BaseType in btRealSizes) then
      begin
      if GetSize(OldResolved.BaseType)>GetSize(NewResolved.BaseType) then
        Result:=OldType
      else
        Result:=NewType;
      end
    else
      Result:=GetInferBaseType(btExtended);
  end;

  function InferNumbers: TPasType;
  // returns nil if an element is no number
  var
    i: Integer;
    R: TPasResolverResult;
    Int, FoundInt: TPRInferInt;
    IntType, FoundType, RealType: TPasType;
    HasSigned, Mixed, TypedInt, TypedReal, HasOwnType: Boolean;
    aClass, FoundClass: TResolverBaseType;
    Param: TPasExpr;
  begin
    Result:=nil;
    FoundInt:=Default(TPRInferInt);
    FoundType:=nil;
    RealType:=nil;
    HasSigned:=false;
    Mixed:=false;
    TypedInt:=false;
    TypedReal:=false;
    for i:=0 to length(Items)-1 do
      begin
      Param:=Items[i];
      ComputeElement(Param,R,GetInferFlags(Param));
      if not (rrfReadable in R.Flags) then
        exit;
      if InferInt(Param,Int) then
        begin
        if not Int.IsUntyped then
          TypedInt:=true;
        // a constant does not adapt to the type of the other elements
        IntType:=GetInferIntType(Int);
        if Int.IsUntyped or (Int.IsConst and (Int.Kind in [btByte,btShortInt,btWord,btSmallInt])) then
          Int:=GetInferIntOfType(GetInferIntClass(Int));
        if Int.MinVal<0 then
          HasSigned:=true;
        if FoundType=nil then
          begin
          FoundType:=IntType;
          FoundInt:=Int;
          end
        else if not IsSameType(FoundType,IntType,prraNone) then
          begin
          Mixed:=true;
          aClass:=GetInferIntClass(Int);
          FoundClass:=GetInferIntClass(FoundInt);
          if (FoundClass<>aClass) and (FoundClass<>btUIntMax)
              and ((aClass=btUIntMax) or (FoundClass=btLongint)
                or ((FoundClass=btLongWord) and (aClass=btIntMax))) then
            begin
            FoundType:=IntType;
            FoundInt:=Int;
            end;
          end;
        end
      else if (R.BaseType in btAllFloats{$ifdef HasInt64}+[btComp]{$endif}) then
        begin
        if not IsConstReal(Param,HasOwnType) or HasOwnType then
          begin
          TypedReal:=true;
          RealType:=CombineReal(RealType,R.HiTypeEl);
          end
        else
          RealType:=CombineReal(RealType,GetInferBaseType(btExtended));
        end
      else
        exit;
      end;

    if TypedReal and not TypedInt then
      Result:=RealType
    else if RealType<>nil then
      Result:=GetInferBaseType(btExtended)
    else if Mixed then
      begin
      aClass:=GetInferIntClass(FoundInt);
      if (aClass=btLongWord) and HasSigned then
        aClass:=btIntMax;
      Result:=GetInferBaseType(aClass);
      end
    else
      Result:=FoundType;
  end;

  function InferTexts: TPasType;
  // returns nil if an element is no char or string
  var
    i: Integer;
    R: TPasResolverResult;
    ParamType: TPasType;
    IsWide, HasString, SameTypes: Boolean;
    bt: TResolverBaseType;
  begin
    Result:=nil;
    IsWide:=false;
    HasString:=false;
    SameTypes:=true;
    for i:=0 to length(Items)-1 do
      begin
      ComputeElement(Items[i],R,GetInferFlags(Params));
      if not IsTextElement(R) then
        exit(nil);
      ParamType:=InferInlineVarType(Items[i],El);
      ComputeElement(ParamType,R,[rcType]);
      bt:=GetActualBaseType(R.BaseType);
      if bt in [btWideChar,btWideString,btUnicodeString] then
        IsWide:=true;
      if R.BaseType in btAllStrings then
        begin
        if not HasString then
          begin
          HasString:=true;
          SameTypes:=true;
          Result:=ParamType;
          continue;
          end;
        end
      else if HasString then
        continue;
      if Result=nil then
        Result:=ParamType
      else if not IsSameType(Result,ParamType,prraNone) then
        SameTypes:=false;
      end;
    if HasString then
      begin
      ComputeElement(Result,R,[rcType]);
      if IsWide and not (GetActualBaseType(R.BaseType) in [btWideString,btUnicodeString]) then
        Result:=GetInferBaseType(btUnicodeString)
      else if not SameTypes then
        begin
        if IsWide then
          Result:=GetInferBaseType(btUnicodeString)
        else
          Result:=GetInferBaseType(btString);
        end;
      end
    else if not SameTypes then
      begin
      if IsWide then
        Result:=GetInferBaseType(btWideChar)
      else
        Result:=GetInferBaseType(btChar);
      end;
  end;

var
  R: TPasResolverResult;
  First: TPasExpr;
begin
  CollectItems;
  if length(Items)=0 then
    RaiseInlineVarType(20261230100600,Params);
  First:=Items[0];
  if (First is TProcedureExpr) or ((First is TParamsExpr) and (TParamsExpr(First).Kind=pekSet)) then
    exit(InferInlineVarType(First,El));
  Result:=InferNumbers;
  if Result<>nil then exit;
  Result:=InferTexts;
  if Result<>nil then exit;
  Result:=InferInlineVarType(First,El);
  if length(Items)=1 then exit;
  // e.g. a common ancestor
  ComputeElement(Params,R,[]);
  if (R.BaseType in [btArrayLit,btArrayOrSet]) and (R.SubType=btContext)
      and (R.HiTypeEl is TPasMembersType) then
    Result:=R.HiTypeEl;
end;

function TPasResolver.InferInlineVarType(Expr: TPasExpr; El: TPasVariable): TPasType;
// the type "var El:=Expr" gives El
var
  R: TPasResolverResult;
  Int: TPRInferInt;
  LoType: TPasType;
  HasOwnType: boolean;
  Proc: TPasElement;
  ClassScope: TPasClassScope;
  ProcExpr: TPasExpr;
  Value: TResEvalValue;
  IsWide: Boolean;
begin
  Result:=nil;
  if Expr is TProcedureExpr then
    exit(InferFuncRefType(TProcedureExpr(Expr),El));
  if (Expr is TParamsExpr) and (TParamsExpr(Expr).Kind=pekSet)
      and not HasRangeParam(TParamsExpr(Expr)) then
    exit(CreateInferredArrayType(InferArrayElType(TParamsExpr(Expr),El),El));

  if (Expr is TUnaryExpr) and (TUnaryExpr(Expr).OpCode=eopAddress) then
    begin
    ProcExpr:=GetRightMostExpr(TUnaryExpr(Expr).Operand);
    Proc:=nil;
    if ProcExpr.CustomData is TResolvedReference then
      Proc:=TResolvedReference(ProcExpr.CustomData).Declaration;
    if Proc is TPasProcedure then
      begin
      ComputeElement(Expr,R,[rcSetReferenceFlags]);
      if msTPProcVar in GetInlineModeSwitches(El) then
        exit(GetInferBaseType(btPointer)); // an untyped address
      if IsOverloadedProc(TPasProcedure(Proc)) then
        RaiseInlineVarType(20261230100700,Expr);
      exit(TPasProcedure(Proc).ProcType);
      end;
    end;

  ComputeElement(Expr,R,GetInferFlags(Expr));
  if IsGenericTemplType(R) then
    exit(R.HiTypeEl); // inferred by the specialization
  LoType:=R.LoTypeEl;

  if (R.IdentEl is TPasType) and not (rrfReadable in R.Flags) then
    begin
    // a type
    if (LoType is TPasClassType) and (TPasClassType(LoType).ObjKind=okClass)
        and (LoType.CustomData is TPasClassScope) then
      begin
      ClassScope:=TPasClassScope(LoType.CustomData);
      if ClassScope.CanonicalClassOf<>nil then
        exit(ClassScope.CanonicalClassOf);
      end;
    RaiseInlineVarType(20261230100800,Expr);
    end;
  if not (rrfReadable in R.Flags)
      or (R.BaseType in [btNone,btModule,btUntyped,btProc,btBuiltInProc,btArrayProperty]) then
    RaiseInlineVarType(20261230100900,Expr);

  if InferInt(Expr,Int) then
    exit(GetInferIntType(Int));

  if R.BaseType in btAllStringAndChars then
    begin
    if not IsUntypedConstText(Expr) then
      exit(R.HiTypeEl);
    if R.BaseType in btAllStrings then
      exit(GetInferBaseType(btString));
    // a char constant
    IsWide:=false;
    Value:=Eval(Expr,[]);
    if Value<>nil then
      IsWide:=ExprEvaluator.StringToOrd(Value,nil)>255;
    ReleaseEvalValue(Value);
    if IsWide then
      exit(GetInferBaseType(btWideChar))
    else
      exit(GetInferBaseType(btChar));
    end;

  if R.BaseType in btAllFloats then
    begin
    if IsConstReal(Expr,HasOwnType) then
      begin
      if (not HasOwnType)
          or ((msDelphi in GetInlineModeSwitches(El)) and (R.BaseType<>btCurrency)) then
        exit(GetInferBaseType(btExtended));
      end
    else if (Expr is TBinaryExpr) and (TBinaryExpr(Expr).OpCode=eopDivide)
        and InferInt(TBinaryExpr(Expr).left,Int) and InferInt(TBinaryExpr(Expr).right,Int) then
      exit(GetInferBaseType(btExtended));
    exit(R.HiTypeEl);
    end;

  case R.BaseType of
  btNil,btPointer:
    exit(GetInferBaseType(btPointer));
  btSet:
    begin
    if R.IdentEl is TPasVariable then
      Result:=GetVariableType(TPasVariable(R.IdentEl))
    else if R.IdentEl is TPasArgument then
      Result:=TPasArgument(R.IdentEl).ArgType;
    if (Result<>nil) and (ResolveAliasType(Result) is TPasSetType) then
      exit;
    exit(CreateInferredSetType(R,El));
    end;
  btArrayLit,btArrayOrSet:
    begin
    // e.g. [a]+[b]
    if R.SubType in [btNone,btUntyped,btArrayLit,btArrayOrSet] then
      RaiseInlineVarType(20261230101000,Expr);
    if R.BaseType=btArrayOrSet then
      exit(CreateInferredSetType(R,El));
    if R.HiTypeEl=nil then
      RaiseInlineVarType(20261230101100,Expr);
    exit(CreateInferredArrayType(R.HiTypeEl,El));
    end;
  btRange:
    RaiseInlineVarType(20261230101200,Expr);
  end;
  Result:=R.HiTypeEl;
  if Result=nil then
    RaiseInlineVarType(20261230101300,Expr);
end;

function TPasResolver.CreateInferredSetType(const R: TPasResolverResult;
  El: TPasVariable): TPasType;
var
  ElType: TPasType;
begin
  ElType:=R.HiTypeEl;
  if ElType=nil then
    ElType:=R.LoTypeEl;
  if (ElType<>nil) and (R.BaseType=btArrayOrSet) and (R.SubType in btAllInteger) then
    // a set of LongInt is not possible
    ElType:=FBaseTypes[btByte];
  if ElType=nil then
    RaiseInlineVarType(20261230101400,El);
  if ResolveAliasType(ElType) is TPasSetType then
    exit(ElType);
  if (ElType is TPasEnumType) and (ElType.CustomData is TPasEnumTypeScope)
      and (TPasEnumTypeScope(ElType.CustomData).CanonicalSet<>nil) then
    exit(TPasEnumTypeScope(ElType.CustomData).CanonicalSet);
  Result:=TPasSetType(CreateOwnedElement(TPasSetType,'',El));
  Result.SourceFilename:=El.SourceFilename;
  Result.SourceLinenumber:=El.SourceLinenumber;
  TPasSetType(Result).EnumType:=ElType;
end;

function TPasResolver.IsOverloadedProc(Proc: TPasProcedure): boolean;
// true if there is another procedure with the same name in the same scope
var
  Scope: TPasIdentifierScope;
  Identifier: TPasIdentifier;
  First: TPasProcedure;
  CurProc: TPasProcedure;
begin
  Result:=false;
  if (Proc.Parent=nil) then exit;
  if Proc.Parent is TProcedureBody then
    begin
    if not (Proc.Parent.Parent.CustomData is TPasIdentifierScope) then exit;
    Scope:=TPasIdentifierScope(Proc.Parent.Parent.CustomData);
    end
  else if Proc.Parent.CustomData is TPasIdentifierScope then
    Scope:=TPasIdentifierScope(Proc.Parent.CustomData)
  else
    exit;
  First:=nil;
  Identifier:=Scope.FindLocalIdentifier(Proc.Name);
  while Identifier<>nil do
    begin
    if Identifier.Element is TPasProcedure then
      begin
      CurProc:=TPasProcedure(Identifier.Element);
      if (CurProc.CustomData is TPasProcedureScope)
          and (TPasProcedureScope(CurProc.CustomData).DeclarationProc<>nil) then
        // the implementation of a forward declaration
      else if First=nil then
        First:=CurProc
      else
        exit(true);
      end;
    Identifier:=Identifier.NextSameIdentifier;
    end;
end;

function TPasResolver.InferForVarType(Loop: TPasImplForLoop): TPasType;
// the type of i in "for var i:=StartExpr to EndExpr do"
var
  Left, Right: TPRInferInt;
  R: TPasResolverResult;
  EndType: TPasType;
begin
  if InferInt(Loop.StartExpr,Left) and InferInt(Loop.EndExpr,Right) then
    exit(GetInferBaseType(GetInferIntCommonClass(GetInferIntOperand(Left,Right),
                                           GetInferIntOperand(Right,Left))));
  Result:=InferInlineVarType(Loop.StartExpr,Loop.Variable);
  ComputeElement(Result,R,[rcType]);
  if (R.BaseType in btAllChars) and (GetActualBaseType(R.BaseType)<>btWideChar) then
    begin
    // a wide bound makes the variable wide
    ComputeElement(Loop.EndExpr,R,GetInferFlags(Loop));
    if not (R.BaseType in btAllChars) then exit;
    EndType:=InferInlineVarType(Loop.EndExpr,Loop.Variable);
    ComputeElement(EndType,R,[rcType]);
    if GetActualBaseType(R.BaseType)=btWideChar then
      Result:=EndType;
    end;
end;

function TPasResolver.InferForInVarType(Loop: TPasImplForLoop): TPasType;
// the type of v in "for var v in StartExpr do"
var
  InResolved, VarResolved: TPasResolverResult;
  Expr: TPasExpr;
  LoType: TPasType;
begin
  Result:=nil;
  Expr:=Loop.StartExpr;
  if (Expr is TParamsExpr) and (TParamsExpr(Expr).Kind=pekSet) then
    exit(InferArrayElType(TParamsExpr(Expr),Loop.Variable));
  ComputeElement(Expr,InResolved,GetInferFlags(Expr));
  if IsGenericTemplType(InResolved) then
    exit(InResolved.HiTypeEl); // inferred by the specialization
  LoType:=InResolved.LoTypeEl;
  if InResolved.IdentEl is TPasType then
    begin
    // e.g. for var v in TEnum do
    if LoType is TPasSetType then
      Result:=TPasSetType(LoType).EnumType
    else if (LoType is TPasArrayType) and (length(TPasArrayType(LoType).Ranges)=1) then
      begin
      ComputeElement(TPasArrayType(LoType).Ranges[0],InResolved,[rcType]);
      Result:=InResolved.HiTypeEl;
      end
    else
      Result:=InResolved.HiTypeEl;
    end
  else if rrfReadable in InResolved.Flags then
    begin
    VarResolved:=Default(TPasResolverResult);
    if CheckForInClassOrRec(Loop,VarResolved,InResolved) then
      exit(GetPasPropertyType((Loop.CustomData as TPasForLoopScope).Current));
    case InResolved.BaseType of
    btSet,btArrayLit,btArrayOrSet:
      begin
      Result:=InResolved.HiTypeEl;
      if Result=nil then
        Result:=LoType;
      if (Result<>nil) and (ResolveAliasType(Result) is TPasSetType) then
        Result:=TPasSetType(ResolveAliasType(Result)).EnumType;
      end;
    btContext:
      if LoType is TPasArrayType then
        Result:=GetArrayElType(TPasArrayType(LoType));
    btString:
      Result:=GetInferBaseType(btChar);
    btWideString,btUnicodeString:
      if IsUntypedConstText(Expr) then
        Result:=GetInferBaseType(btChar)
      else
        Result:=GetInferBaseType(btWideChar);
    btChar,{$ifdef FPC_HAS_CPSTRING}btAnsiChar,{$endif}btWideChar:
      Result:=GetInferBaseType(btChar); // a string constant of one char
    {$ifdef FPC_HAS_CPSTRING}
    btAnsiString,btShortString,btRawByteString:
      Result:=GetInferBaseType(btAnsiChar);
    {$endif}
    end;
    end;
  if Result=nil then
    RaiseInlineVarType(20261230101500,Expr);
end;

procedure TPasResolver.FinishForVar(Loop: TPasImplForLoop);
// "for var v ..." The bounds or the collection do not see the variable
var
  LoopScope: TPasForLoopScope;
  El: TPasVariable;
  Data: TPasInlineVarData;
begin
  LoopScope:=Loop.CustomData as TPasForLoopScope;
  El:=Loop.Variable;
  Data:=AddInlineVarData(El);
  if not InDeferredWith then
    begin
    ResolveExpr(Loop.StartExpr,rraRead);
    if Loop.EndExpr<>nil then
      ResolveExpr(Loop.EndExpr,rraRead);
    end;
  if El.VarType<>nil then
    begin
    CheckUseAsType(El.VarType,20261230101600,El);
    if El.VarType.Parent=El then
      FinishSubElementType(El,El.VarType);
    end
  else if InDeferredWith then
    // inferred by the specialization
  else if Loop.LoopType=ltIn then
    Data.InferredType:=InferForInVarType(Loop)
  else
    Data.InferredType:=InferForVarType(Loop);
  // Delphi: "in [..]" iterates over the elements of an array
  LoopScope.ForInArray:=(Loop.LoopType=ltIn)
    and (msDelphi in GetInlineModeSwitches(El))
    and IsArrayConstructor(Loop.StartExpr);

  CheckInlineVarDuplicate(El);
  LoopScope.VarScope:=TPasForVarScope.Create;
  LoopScope.VarScope.Element:=Loop;
  LoopScope.VarScope.AddIdentifier(El.Name,El,pikSimple);
  // Note: a member of a "with" can hide the name, so do not search it
  CreateReference(El,Loop.VariableName,rraReadAndAssign);
end;

function TPasResolver.IsArrayConstructor(Expr: TPasExpr): boolean;
// true if Expr is [a,b,...] without a range
begin
  Result:=(Expr is TParamsExpr) and (TParamsExpr(Expr).Kind=pekSet)
    and not HasRangeParam(TParamsExpr(Expr));
end;
