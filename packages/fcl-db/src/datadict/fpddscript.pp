{
    Data dictionary create and drop scripts in dependency order.
    Copyright (c) 2026 by Michael Van Canneyt, member of the Free Pascal development team.
    See the file COPYING.FPC, included in this distribution, for details about the copyright.
 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddscript;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, Data.Db, Data.Dict.Base;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, db, fpdatadict;
{$ENDIF FPC_DOTTEDUNITS}

Type
  // Kinds of objects included in a script
  TDDScriptOption = (soSchemas, soDomains, soUserTypes, soSequences, soExceptions, soTables,
                     soConstraints, soIndexes, soForeignKeys, soViews, soProcedures, soTriggers,
                     soComments, soRoles, soGrants, soSequenceValues);
  TDDScriptOptions = Set of TDDScriptOption;

  // Kind of a script statement
  TDDScriptStatementKind = (skDDL, skProcedural, skComment);

  // Implemented by SQL engines whose scripts end each procedural statement with a line of its own
  IDDProceduralTerminator = interface ['{7D6EE330-53CE-4B05-831B-F3689CB14E5F}']
    // Line written after a procedural statement in a script, e.g. / for Oracle
    function ProceduralTerminatorLine : String;
  end;

  // Command that changes the statement terminator around procedural statements: SET TERM or DELIMITER (MySQL client)
  TDDSetTermStyle = (tsSetTerm, tsDelimiter);

  // Called for a view, procedure or trigger written in another dialect.
  // ASQL holds the generated statement; set AHandled to use ASQL as the translation.
  TDDTranslateSourceEvent = Procedure(Sender : TObject; AObject : TDDObjectDef; const ASourceDialect : String;
                                      var ASQL : String; var AHandled : Boolean) of object;

  { TDDScriptStatement }

  TDDScriptStatement = Class(TCollectionItem)
  private
    FKind: TDDScriptStatementKind;
    FSourceObject: TPersistent;
    FSQL: String;
  Public
    // Statement text without terminator
    Property SQL : String Read FSQL Write FSQL;
    // DDL statement, procedural statement or comment block
    Property Kind : TDDScriptStatementKind Read FKind Write FKind;
    // Dictionary object the statement was generated for
    Property SourceObject : TPersistent Read FSourceObject Write FSourceObject;
  end;

  { TDDScriptStatements }

  TDDScriptStatements = Class(TCollection)
  private
    function GetStatement(AIndex : Integer): TDDScriptStatement;
  Public
    Constructor Create;
    // Add a statement; returns Nil and adds nothing when ASQL is empty
    Function AddStatement(const ASQL : String; AKind : TDDScriptStatementKind; ASource : TPersistent) : TDDScriptStatement;
    // Indexed access to the statements
    Property Statements[AIndex : Integer] : TDDScriptStatement Read GetStatement; default;
  end;

  { TDDScriptBuilder }

  TDDScriptBuilder = Class(TComponent)
  private
    FDictionary: TFPDataDictionary;
    FEngine: TFPDDSQLEngine;
    FOnTranslateSource: TDDTranslateSourceEvent;
    FOptions: TDDScriptOptions;
    FSetTermTerminator: String;
    FSetTermStyle: TDDSetTermStyle;
    FStatements : TDDScriptStatements;
    procedure CheckSetup;
    procedure Add(const ASQL : String; ASource : TPersistent; AKind : TDDScriptStatementKind = skDDL);
    procedure AddSource(const ASQL : String; AObject : TDDObjectDef; const ASourceDialect : String; AKind : TDDScriptStatementKind);
    procedure AddNotCreated(AObject : TPersistent; const AKind, AName, AReason : String);
    procedure AddProcedural(AObject : TDDObjectDef; const ASourceDialect : String; AKind : TDDScriptStatementKind);
    procedure AddComment(AObjectType : TObjectType; const AName, AComment : String; ASource : TPersistent);
    function ForeignDialect(const ASourceDialect : String) : Boolean;
    function SameDialectGrants : Boolean;
    function IsIdentitySequence(ASequence : TDDSequenceDef) : Boolean;
    procedure CreateTableStatement(ATable : TDDTableDef);
    procedure AddCreateComments;
    procedure BuildCreate;
    procedure BuildDrop;
    procedure FormatScript(AScript : TStrings);
    procedure FillStatementList(AList : TStrings);
  Public
    Constructor Create(AOwner : TComponent); override;
    Destructor Destroy; override;
    // Views in an order where every view comes after the views its source refers to
    Procedure SortViews(AList : TFPList);
    // Fill AList with the create statements, one per item, without terminators; Objects hold the source objects
    Procedure CreateStatements(AList : TStrings);
    // Fill AList with the drop statements, one per item, without terminators; Objects hold the source objects
    Procedure DropStatements(AList : TStrings);
    // Fill AScript with the create script, with statement terminators and SET TERM where needed
    Procedure CreateScript(AScript : TStrings);
    // Fill AScript with the drop script, with statement terminators and SET TERM where needed
    Procedure DropScript(AScript : TStrings);
    // Statements of the last CreateStatements, DropStatements, CreateScript or DropScript call
    Property Statements : TDDScriptStatements Read FStatements;
  Published
    // Dictionary to generate the script for
    Property Dictionary : TFPDataDictionary Read FDictionary Write FDictionary;
    // SQL engine of the target dialect
    Property Engine : TFPDDSQLEngine Read FEngine Write FEngine;
    // Kinds of objects in the script
    Property Options : TDDScriptOptions Read FOptions Write FOptions;
    // Terminator used inside SET TERM blocks
    Property SetTermTerminator : String Read FSetTermTerminator Write FSetTermTerminator;
    // Command written around procedural statements when the engine needs SET TERM
    Property SetTermStyle : TDDSetTermStyle Read FSetTermStyle Write FSetTermStyle default tsSetTerm;
    // Hook to translate views, procedures and triggers written in another dialect
    Property OnTranslateSource : TDDTranslateSourceEvent Read FOnTranslateSource Write FOnTranslateSource;
  end;

Const
  AllScriptOptions = [Low(TDDScriptOption)..High(TDDScriptOption)];
  DefaultScriptOptions = AllScriptOptions-[soSequenceValues];

// True if AText contains AName as a whole identifier, case insensitive
Function DDSourceRefersTo(const AText, AName : String) : Boolean;

implementation

Resourcestring
  SErrNoDictionary = 'Script builder: no data dictionary set';
  SErrNoEngine     = 'Script builder: no SQL engine set';
  SUntranslated    = 'WARNING: %s %s is written in dialect %s and was not translated to %s.';
  SNotCreated      = 'WARNING: %s %s is not created: %s';
  SNoExpressionIndexes = '%s has no expression indexes';

Const
  IdentChars = ['A'..'Z','a'..'z','0'..'9','_','$'];

Function DDSourceRefersTo(const AText, AName : String) : Boolean;

Var
  lText,lName : String;
  P,lStart,lEnd : Integer;

begin
  Result:=False;
  if AName='' then
    Exit;
  lText:=UpperCase(AText);
  lName:=UpperCase(AName);
  P:=Pos(lName,lText);
  While (P>0) and not Result do
    begin
    lStart:=P-1;
    lEnd:=P+Length(lName);
    Result:=((lStart<1) or not (lText[lStart] in IdentChars))
            and ((lEnd>Length(lText)) or not (lText[lEnd] in IdentChars));
    if not Result then
      P:=Pos(lName,lText,P+1);
    end;
end;


{ TDDScriptStatements }

constructor TDDScriptStatements.Create;

begin
  Inherited Create(TDDScriptStatement);
end;


function TDDScriptStatements.GetStatement(AIndex : Integer): TDDScriptStatement;

begin
  Result:=TDDScriptStatement(Items[AIndex]);
end;


function TDDScriptStatements.AddStatement(const ASQL: String; AKind: TDDScriptStatementKind; ASource: TPersistent
  ): TDDScriptStatement;

begin
  Result:=Nil;
  if Trim(ASQL)='' then
    Exit;
  Result:=Add as TDDScriptStatement;
  Result.SQL:=ASQL;
  Result.Kind:=AKind;
  Result.SourceObject:=ASource;
end;


{ TDDScriptBuilder }

constructor TDDScriptBuilder.Create(AOwner: TComponent);

begin
  inherited Create(AOwner);
  FStatements:=TDDScriptStatements.Create;
  FOptions:=DefaultScriptOptions;
  FSetTermTerminator:='^';
end;


destructor TDDScriptBuilder.Destroy;

begin
  FreeAndNil(FStatements);
  inherited Destroy;
end;


procedure TDDScriptBuilder.CheckSetup;

begin
  if FDictionary=Nil then
    Raise EDataDict.Create(SErrNoDictionary);
  if FEngine=Nil then
    Raise EDataDict.Create(SErrNoEngine);
end;


procedure TDDScriptBuilder.Add(const ASQL: String; ASource: TPersistent; AKind: TDDScriptStatementKind);

Var
  S : String;

begin
  S:=Trim(ASQL);
  if (AKind=skDDL) and (FEngine.StatementTerminator<>'') then
    While (S<>'') and (Copy(S,Length(S)-Length(FEngine.StatementTerminator)+1,Length(FEngine.StatementTerminator))
                       =FEngine.StatementTerminator) do
      S:=TrimRight(Copy(S,1,Length(S)-Length(FEngine.StatementTerminator)));
  FStatements.AddStatement(S,AKind,ASource);
end;


function TDDScriptBuilder.ForeignDialect(const ASourceDialect: String): Boolean;

begin
  Result:=(ASourceDialect<>'') and not SameText(ASourceDialect,FEngine.DialectName);
end;


// Kind of a view, procedure or trigger for messages.
function ObjectKindName(AObject : TDDObjectDef) : String;

begin
  if AObject is TDDViewDef then
    Result:='view'
  else if AObject is TDDTriggerDef then
    Result:='trigger'
  else if (AObject is TDDProcedureDef) and (TDDProcedureDef(AObject).Kind=pkFunction) then
    Result:='function'
  else if AObject is TDDProcedureDef then
    Result:='procedure'
  else
    Result:='object';
end;


procedure TDDScriptBuilder.AddSource(const ASQL: String; AObject: TDDObjectDef; const ASourceDialect: String;
  AKind: TDDScriptStatementKind);

Var
  S,lDialect : String;
  lHandled : Boolean;

begin
  S:=ASQL;
  lDialect:=ASourceDialect;
  if lDialect='' then
    lDialect:=FDictionary.SourceDialect;
  if not ForeignDialect(lDialect) then
    Add(S,AObject,AKind)
  else
    begin
    lHandled:=False;
    if Assigned(FOnTranslateSource) then
      FOnTranslateSource(Self,AObject,lDialect,S,lHandled);
    if lHandled or (AObject is TDDViewDef) then
      Add(S,AObject,AKind)
    else
      Add('/* '+Format(SUntranslated,[ObjectKindName(AObject),AObject.ObjectName,
                                      lDialect,FEngine.DialectName])
          +LineEnding+StringReplace(S,'*/','* /',[rfReplaceAll])+LineEnding+'*/',AObject,skComment);
    end;
end;


procedure TDDScriptBuilder.AddNotCreated(AObject: TPersistent; const AKind, AName, AReason: String);

begin
  Add('/* '+StringReplace(Format(SNotCreated,[AKind,AName,AReason]),'*/','* /',[rfReplaceAll])+' */',AObject,skComment);
end;


procedure TDDScriptBuilder.AddProcedural(AObject: TDDObjectDef; const ASourceDialect: String;
  AKind: TDDScriptStatementKind);

Var
  S : String;

begin
  try
    if AObject is TDDViewDef then
      S:=FEngine.CreateViewSQL(TDDViewDef(AObject))
    else if AObject is TDDProcedureDef then
      S:=FEngine.CreateProcedureSQL(TDDProcedureDef(AObject))
    else if AObject is TDDTriggerDef then
      S:=FEngine.CreateTriggerSQL(TDDTriggerDef(AObject))
    else
      S:='';
  except
    on E : EDataDict do
      begin
      AddNotCreated(AObject,ObjectKindName(AObject),AObject.ObjectName,E.Message);
      Exit;
      end;
  end;
  AddSource(S,AObject,ASourceDialect,AKind);
end;


// True if the index is on an expression instead of fields.
function IsExpressionIndex(AIndex : TDDIndexDef) : Boolean;

begin
  Result:=(ixExpression in AIndex.Options) or ((AIndex.Expression<>'') and (Trim(AIndex.Fields)=''));
end;


procedure TDDScriptBuilder.AddComment(AObjectType: TObjectType; const AName, AComment: String; ASource: TPersistent);

begin
  if (AComment<>'') and FEngine.SupportsComments then
    Add(FEngine.CreateCommentSQL(AObjectType,AName,AComment),ASource);
end;


function TDDScriptBuilder.SameDialectGrants: Boolean;

begin
  Result:=not ForeignDialect(FDictionary.SourceDialect);
end;


function TDDScriptBuilder.IsIdentitySequence(ASequence: TDDSequenceDef): Boolean;

Var
  TD : TDDTableDef;
  FD : TDDFieldDef;

begin
  Result:=False;
  if (ASequence.OwnedByTable='') or (ASequence.OwnedByField='') then
    Exit;
  TD:=FDictionary.Tables.FindTable(ASequence.OwnedByTable);
  if TD=Nil then
    Exit;
  FD:=TD.Fields.FindField(ASequence.OwnedByField);
  Result:=Assigned(FD) and (FD.IdentityKind in [ikByDefault,ikAlways]);
end;


procedure TDDScriptBuilder.CreateTableStatement(ATable: TDDTableDef);

Var
  KF : TFPDDFieldList;
  I : Integer;
  lDDL,lProcedural : TStringList;

begin
  KF:=TFPDDFieldList.Create(False);
  try
    if Assigned(ATable.PrimaryIndexDef) then
      ATable.Fields.FillFieldList(ATable.PrimaryIndexDef.Fields,KF)
    else
      For I:=0 to ATable.Fields.Count-1 do
        if pfInKey in ATable.Fields[I].ProviderFlags then
          KF.Add(ATable.Fields[I]);
    FEngine.TableDef:=ATable;
    Add(FEngine.CreateCreateSQL(KF),ATable);
  finally
    KF.Free;
  end;
  lDDL:=TStringList.Create;
  lProcedural:=TStringList.Create;
  try
    FEngine.CreateTableExtraSQLStrings(ATable,lDDL,lProcedural);
    For I:=0 to lDDL.Count-1 do
      Add(lDDL[I],ATable);
    For I:=0 to lProcedural.Count-1 do
      Add(lProcedural[I],ATable,skProcedural);
  finally
    lProcedural.Free;
    lDDL.Free;
  end;
end;


// Name of a dictionary object with its schema, as Schema.Name.
function DDObjectPath(const ASchema, AName : String) : String;

begin
  if ASchema<>'' then
    Result:=ASchema+'.'+AName
  else
    Result:=AName;
end;


procedure TDDScriptBuilder.AddCreateComments;

Var
  I,J : Integer;
  TD : TDDTableDef;
  lTable : String;

begin
  For I:=0 to FDictionary.Schemas.Count-1 do
    With FDictionary.Schemas[I] do
      AddComment(otSchemaDef,SchemaName,Comment,FDictionary.Schemas[I]);
  For I:=0 to FDictionary.Domains.Count-1 do
    With FDictionary.Domains[I] do
      AddComment(otDomainDef,DDObjectPath(SchemaName,DomainName),Comment,FDictionary.Domains[I]);
  For I:=0 to FDictionary.UserTypes.Count-1 do
    With FDictionary.UserTypes[I] do
      AddComment(otUserTypeDef,DDObjectPath(SchemaName,TypeName),Comment,FDictionary.UserTypes[I]);
  For I:=0 to FDictionary.Sequences.Count-1 do
    With FDictionary.Sequences[I] do
      if not IsIdentitySequence(FDictionary.Sequences[I]) then
        AddComment(otSequenceDef,DDObjectPath(SchemaName,SequenceName),Comment,FDictionary.Sequences[I]);
  For I:=0 to FDictionary.Exceptions.Count-1 do
    With FDictionary.Exceptions[I] do
      AddComment(otExceptionDef,ExceptionName,Comment,FDictionary.Exceptions[I]);
  For I:=0 to FDictionary.Tables.Count-1 do
    begin
    TD:=FDictionary.Tables[I];
    lTable:=DDObjectPath(TD.SchemaName,TD.TableName);
    AddComment(otTable,lTable,TD.Comment,TD);
    For J:=0 to TD.Fields.Count-1 do
      AddComment(otField,lTable+'.'+TD.Fields[J].FieldName,TD.Fields[J].Comment,TD.Fields[J]);
    if soConstraints in FOptions then
      begin
      For J:=0 to TD.CheckConstraints.Count-1 do
        With TD.CheckConstraints[J] do
          AddComment(otCheckConstraintDef,lTable+'.'+ConstraintName,Comment,TD.CheckConstraints[J]);
      For J:=0 to TD.UniqueConstraints.Count-1 do
        With TD.UniqueConstraints[J] do
          AddComment(otUniqueConstraintDef,lTable+'.'+ConstraintName,Comment,TD.UniqueConstraints[J]);
      end;
    if soForeignKeys in FOptions then
      For J:=0 to TD.ForeignKeys.Count-1 do
        With TD.ForeignKeys[J] do
          AddComment(otForeignKeyDef,lTable+'.'+KeyName,Comment,TD.ForeignKeys[J]);
    if soIndexes in FOptions then
      For J:=0 to TD.Indexes.Count-1 do
        With TD.Indexes[J] do
          AddComment(otIndexDef,DDObjectPath(TD.SchemaName,IndexName),Comment,TD.Indexes[J]);
    end;
  if soViews in FOptions then
    For I:=0 to FDictionary.Views.Count-1 do
      With FDictionary.Views[I] do
        AddComment(otViewDef,DDObjectPath(SchemaName,ViewName),Comment,FDictionary.Views[I]);
  if soProcedures in FOptions then
    For I:=0 to FDictionary.Procedures.Count-1 do
      With FDictionary.Procedures[I] do
        AddComment(otProcedureDef,DDObjectPath(SchemaName,ProcedureName),Comment,FDictionary.Procedures[I]);
  if soTriggers in FOptions then
    For I:=0 to FDictionary.Triggers.Count-1 do
      With FDictionary.Triggers[I] do
        AddComment(otTriggerDef,TriggerName,Comment,FDictionary.Triggers[I]);
  if soRoles in FOptions then
    For I:=0 to FDictionary.Roles.Count-1 do
      With FDictionary.Roles[I] do
        AddComment(otRoleDef,RoleName,Comment,FDictionary.Roles[I]);
end;


procedure TDDScriptBuilder.SortViews(AList: TFPList);

Var
  lViews : TFPList;
  lDone : Array of Boolean;
  I : Integer;

  // Add view AIndex after the views it refers to; AVisiting guards against cycles.
  procedure Visit(AIndex : Integer; AVisiting : TFPList);

  Var
    J : Integer;
    V : TDDViewDef;

  begin
    if lDone[AIndex] or (AVisiting.IndexOf(lViews[AIndex])<>-1) then
      Exit;
    V:=TDDViewDef(lViews[AIndex]);
    AVisiting.Add(V);
    For J:=0 to lViews.Count-1 do
      if (J<>AIndex) and DDSourceRefersTo(V.Source,TDDViewDef(lViews[J]).ViewName) then
        Visit(J,AVisiting);
    AVisiting.Remove(V);
    if not lDone[AIndex] then
      begin
      lDone[AIndex]:=True;
      AList.Add(V);
      end;
  end;

Var
  lVisiting : TFPList;

begin
  AList.Clear;
  lViews:=TFPList.Create;
  lVisiting:=TFPList.Create;
  try
    For I:=0 to FDictionary.Views.Count-1 do
      lViews.Add(FDictionary.Views[I]);
    SetLength(lDone,lViews.Count);
    For I:=0 to lViews.Count-1 do
      lDone[I]:=False;
    For I:=0 to lViews.Count-1 do
      Visit(I,lVisiting);
  finally
    lVisiting.Free;
    lViews.Free;
  end;
end;


procedure TDDScriptBuilder.BuildCreate;

Var
  I,J : Integer;
  TD : TDDTableDef;
  lList : TFPList;
  lOptions : TSQLEngineOptions;
  lProc : TDDProcedureDef;
  lTrig : TDDTriggerDef;
  lView : TDDViewDef;

begin
  CheckSetup;
  FStatements.Clear;
  lOptions:=FEngine.Options;
  FEngine.Options:=FEngine.Options-[eoAddTerminator];
  try
    if soSchemas in FOptions then
      For I:=0 to FDictionary.Schemas.Count-1 do
        Add(FEngine.CreateSchemaSQL(FDictionary.Schemas[I]),FDictionary.Schemas[I]);
    if soDomains in FOptions then
      For I:=0 to FDictionary.Domains.Count-1 do
        Add(FEngine.CreateDomainSQL(FDictionary.Domains[I]),FDictionary.Domains[I]);
    if soUserTypes in FOptions then
      For I:=0 to FDictionary.UserTypes.Count-1 do
        Add(FEngine.CreateUserTypeSQL(FDictionary.UserTypes[I]),FDictionary.UserTypes[I]);
    if soSequences in FOptions then
      For I:=0 to FDictionary.Sequences.Count-1 do
        if not IsIdentitySequence(FDictionary.Sequences[I]) then
          Add(FEngine.CreateSequenceSQL(FDictionary.Sequences[I]),FDictionary.Sequences[I]);
    if soExceptions in FOptions then
      For I:=0 to FDictionary.Exceptions.Count-1 do
        Add(FEngine.CreateExceptionSQL(FDictionary.Exceptions[I]),FDictionary.Exceptions[I]);
    if soTables in FOptions then
      For I:=0 to FDictionary.Tables.Count-1 do
        CreateTableStatement(FDictionary.Tables[I]);
    if soConstraints in FOptions then
      For I:=0 to FDictionary.Tables.Count-1 do
        begin
        TD:=FDictionary.Tables[I];
        For J:=0 to TD.UniqueConstraints.Count-1 do
          Add(FEngine.CreateUniqueConstraintSQL(TD.UniqueConstraints[J]),TD.UniqueConstraints[J]);
        For J:=0 to TD.CheckConstraints.Count-1 do
          Add(FEngine.CreateCheckConstraintSQL(TD.CheckConstraints[J]),TD.CheckConstraints[J]);
        end;
    if soIndexes in FOptions then
      For I:=0 to FDictionary.Tables.Count-1 do
        begin
        TD:=FDictionary.Tables[I];
        FEngine.TableDef:=TD;
        For J:=0 to TD.Indexes.Count-1 do
          if not (ixPrimary in TD.Indexes[J].Options)
             and ((TD.Indexes[J].ConstraintName='')
                  or not ((soConstraints in FOptions) or (soForeignKeys in FOptions))) then
            if IsExpressionIndex(TD.Indexes[J]) and not FEngine.SupportsExpressionIndexes then
              AddNotCreated(TD.Indexes[J],'index',TD.Indexes[J].IndexName,
                            Format(SNoExpressionIndexes,[FEngine.DialectName]))
            else
              Add(FEngine.CreateIndexSQL(TD.Indexes[J]),TD.Indexes[J]);
        end;
    if soForeignKeys in FOptions then
      For I:=0 to FDictionary.Tables.Count-1 do
        begin
        TD:=FDictionary.Tables[I];
        FEngine.TableDef:=TD;
        For J:=0 to TD.ForeignKeys.Count-1 do
          Add(FEngine.CreateForeignKeySQL(TD.ForeignKeys[J]),TD.ForeignKeys[J]);
        end;
    if soViews in FOptions then
      begin
      lList:=TFPList.Create;
      try
        SortViews(lList);
        For I:=0 to lList.Count-1 do
          begin
          lView:=TDDViewDef(lList[I]);
          AddProcedural(lView,lView.SourceDialect,skDDL);
          end;
      finally
        lList.Free;
      end;
      end;
    if soProcedures in FOptions then
      For I:=0 to FDictionary.Procedures.Count-1 do
        begin
        lProc:=FDictionary.Procedures[I];
        AddProcedural(lProc,lProc.SourceDialect,skProcedural);
        end;
    if soTriggers in FOptions then
      For I:=0 to FDictionary.Triggers.Count-1 do
        begin
        lTrig:=FDictionary.Triggers[I];
        AddProcedural(lTrig,lTrig.SourceDialect,skProcedural);
        end;
    if soComments in FOptions then
      AddCreateComments;
    if soRoles in FOptions then
      For I:=0 to FDictionary.Roles.Count-1 do
        Add(FEngine.CreateRoleSQL(FDictionary.Roles[I]),FDictionary.Roles[I]);
    if (soGrants in FOptions) and SameDialectGrants then
      For I:=0 to FDictionary.Grants.Count-1 do
        Add(FEngine.CreateGrantSQL(FDictionary.Grants[I]),FDictionary.Grants[I]);
    if soSequenceValues in FOptions then
      For I:=0 to FDictionary.Sequences.Count-1 do
        With FDictionary.Sequences[I] do
          if (CurrentValue<>0) and not IsIdentitySequence(FDictionary.Sequences[I]) then
            Add(FEngine.SetSequenceValueSQL(FDictionary.Sequences[I],CurrentValue),FDictionary.Sequences[I]);
  finally
    FEngine.Options:=lOptions;
  end;
end;


procedure TDDScriptBuilder.BuildDrop;

Var
  I,J : Integer;
  TD : TDDTableDef;
  lList : TFPList;
  lOptions : TSQLEngineOptions;

begin
  CheckSetup;
  FStatements.Clear;
  lOptions:=FEngine.Options;
  FEngine.Options:=FEngine.Options-[eoAddTerminator];
  try
    if (soGrants in FOptions) and SameDialectGrants then
      For I:=FDictionary.Grants.Count-1 downto 0 do
        Add(FEngine.RevokeGrantSQL(FDictionary.Grants[I]),FDictionary.Grants[I]);
    if soRoles in FOptions then
      For I:=FDictionary.Roles.Count-1 downto 0 do
        Add(FEngine.DropRoleSQL(FDictionary.Roles[I]),FDictionary.Roles[I]);
    if soTriggers in FOptions then
      For I:=FDictionary.Triggers.Count-1 downto 0 do
        Add(FEngine.DropTriggerSQL(FDictionary.Triggers[I]),FDictionary.Triggers[I]);
    if soProcedures in FOptions then
      For I:=FDictionary.Procedures.Count-1 downto 0 do
        Add(FEngine.DropProcedureSQL(FDictionary.Procedures[I]),FDictionary.Procedures[I]);
    if soViews in FOptions then
      begin
      lList:=TFPList.Create;
      try
        SortViews(lList);
        For I:=lList.Count-1 downto 0 do
          Add(FEngine.DropViewSQL(TDDViewDef(lList[I])),TDDViewDef(lList[I]));
      finally
        lList.Free;
      end;
      end;
    if soForeignKeys in FOptions then
      For I:=FDictionary.Tables.Count-1 downto 0 do
        begin
        TD:=FDictionary.Tables[I];
        FEngine.TableDef:=TD;
        For J:=TD.ForeignKeys.Count-1 downto 0 do
          Add(FEngine.DropForeignKeySQL(TD.ForeignKeys[J]),TD.ForeignKeys[J]);
        end;
    if soTables in FOptions then
      For I:=FDictionary.Tables.Count-1 downto 0 do
        Add(FEngine.DropTableSQL(FDictionary.Tables[I]),FDictionary.Tables[I]);
    if soExceptions in FOptions then
      For I:=FDictionary.Exceptions.Count-1 downto 0 do
        Add(FEngine.DropExceptionSQL(FDictionary.Exceptions[I]),FDictionary.Exceptions[I]);
    if soSequences in FOptions then
      For I:=FDictionary.Sequences.Count-1 downto 0 do
        if not IsIdentitySequence(FDictionary.Sequences[I]) then
          Add(FEngine.DropSequenceSQL(FDictionary.Sequences[I]),FDictionary.Sequences[I]);
    if soUserTypes in FOptions then
      For I:=FDictionary.UserTypes.Count-1 downto 0 do
        Add(FEngine.DropUserTypeSQL(FDictionary.UserTypes[I]),FDictionary.UserTypes[I]);
    if soDomains in FOptions then
      For I:=FDictionary.Domains.Count-1 downto 0 do
        Add(FEngine.DropDomainSQL(FDictionary.Domains[I]),FDictionary.Domains[I]);
    if soSchemas in FOptions then
      For I:=FDictionary.Schemas.Count-1 downto 0 do
        Add(FEngine.DropSchemaSQL(FDictionary.Schemas[I]),FDictionary.Schemas[I]);
  finally
    FEngine.Options:=lOptions;
  end;
end;


procedure TDDScriptBuilder.FormatScript(AScript: TStrings);

Var
  I : Integer;
  lTerm,lLine,S : String;
  lInSetTerm : Boolean;
  lStatement : TDDScriptStatement;
  lTerminator : IDDProceduralTerminator;

  // Append AText with terminator ATerm unless it already ends with it.
  procedure AddTerminated(const AText, ATerm : String);
  begin
    if (ATerm<>'') and (Copy(AText,Length(AText)-Length(ATerm)+1,Length(ATerm))<>ATerm) then
      AScript.AddText(AText+ATerm)
    else
      AScript.AddText(AText);
  end;

  // Add the command that switches the terminator from AFrom to ATo.
  procedure AddSetTerm(const ATo, AFrom : String);
  begin
    if FSetTermStyle=tsDelimiter then
      AScript.Add('DELIMITER '+ATo)
    else
      AScript.Add('SET TERM '+ATo+' '+AFrom);
  end;

begin
  AScript.Clear;
  lTerm:=FEngine.StatementTerminator;
  lLine:='';
  if Supports(FEngine,IDDProceduralTerminator,lTerminator) then
    lLine:=lTerminator.ProceduralTerminatorLine;
  lInSetTerm:=False;
  For I:=0 to FStatements.Count-1 do
    begin
    lStatement:=FStatements[I];
    S:=lStatement.SQL;
    case lStatement.Kind of
      skComment :
        AScript.AddText(S);
      skProcedural :
        if FEngine.NeedsSetTerm then
          begin
          if not lInSetTerm then
            begin
            AddSetTerm(FSetTermTerminator,lTerm);
            lInSetTerm:=True;
            end;
          AddTerminated(S,FSetTermTerminator);
          end
        else if lLine<>'' then
          begin
          AScript.AddText(S);
          AScript.Add(lLine);
          end
        else
          AddTerminated(S,lTerm);
    else
      begin
      if lInSetTerm then
        begin
        AddSetTerm(lTerm,FSetTermTerminator);
        lInSetTerm:=False;
        end;
      AddTerminated(S,lTerm);
      end;
    end;
    end;
  if lInSetTerm then
    AddSetTerm(lTerm,FSetTermTerminator);
end;


procedure TDDScriptBuilder.FillStatementList(AList: TStrings);

Var
  I : Integer;

begin
  AList.Clear;
  For I:=0 to FStatements.Count-1 do
    if FStatements[I].Kind<>skComment then
      AList.AddObject(FStatements[I].SQL,FStatements[I].SourceObject);
end;


procedure TDDScriptBuilder.CreateStatements(AList: TStrings);

begin
  BuildCreate;
  FillStatementList(AList);
end;


procedure TDDScriptBuilder.DropStatements(AList: TStrings);

begin
  BuildDrop;
  FillStatementList(AList);
end;


procedure TDDScriptBuilder.CreateScript(AScript: TStrings);

begin
  BuildCreate;
  FormatScript(AScript);
end;


procedure TDDScriptBuilder.DropScript(AScript: TStrings);

begin
  BuildDrop;
  FormatScript(AScript);
end;

end.
