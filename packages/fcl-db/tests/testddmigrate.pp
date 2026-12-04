{
  Data dictionary migration tests: statement order, options, narrowing,
  skipped changes and capability fallbacks of TDDMigrationGenerator, with a
  test SQL engine of predictable output, plus a live PostgreSQL migration.
}
unit TestDDMigrate;

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, toolsunit, sqldbtoolsunit,
  fpdatadict, fpdddiff, fpddmigrate, fpddscript, fpddsqldb, fpddpq, fpddsqlite3;

type

  { TMigTestEngine }

  // SQL engine producing one short, predictable statement per method
  TMigTestEngine = class(TFPDDSQLEngine)
  private
    FCanAlterType: Boolean;
    FCanAlterNull: Boolean;
    FNoChecks: Boolean;
    FNoExceptions: Boolean;
    FNoSchemas: Boolean;
    FNoDomains: Boolean;
  protected
    function GetCanAlterFieldType: Boolean; override;
    function GetCanAlterNullability: Boolean; override;
    function GetSupportsSchemas: Boolean; override;
    function GetSupportsDomains: Boolean; override;
  public
    constructor Create; override;
    function CreateCreateSQL(KeyFields: TFPDDFieldList): String; override;
    function CreateIndexSQL(Index: TDDIndexDef): String; override;
    function CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String; override;
    function CreateSequenceSQL(Sequence: TDDSequenceDef): String; override;
    function CreateDomainSQL(Domain: TDDDomainDef): String; override;
    function CreateCheckConstraintSQL(ACheck: TDDCheckConstraintDef): String; override;
    function CreateUniqueConstraintSQL(AUnique: TDDUniqueConstraintDef): String; override;
    function CreateViewSQL(AView: TDDViewDef): String; override;
    function CreateTriggerSQL(ATrigger: TDDTriggerDef): String; override;
    function CreateProcedureSQL(AProc: TDDProcedureDef): String; override;
    function CreateExceptionSQL(AException: TDDExceptionDef): String; override;
    function CreateSchemaSQL(ASchema: TDDSchemaDef): String; override;
    function CreateRoleSQL(ARole: TDDRoleDef): String; override;
    function CreateUserTypeSQL(AUserType: TDDUserTypeDef): String; override;
    function CreateCommentSQL(AObjectType: TObjectType; const AObjectName, AComment: String): String; override;
    function CreateGrantSQL(AGrant: TDDGrantDef): String; override;
    function RevokeGrantSQL(AGrant: TDDGrantDef): String; override;
    function DropTableSQL(ATable: TDDTableDef): String; override;
    function DropIndexSQL(AIndex: TDDIndexDef): String; override;
    function DropForeignKeySQL(AForeignKey: TDDForeignKeyDef): String; override;
    function DropConstraintSQL(const ATableName, AConstraintName: String): String; override;
    function DropViewSQL(AView: TDDViewDef): String; override;
    function DropTriggerSQL(ATrigger: TDDTriggerDef): String; override;
    function DropProcedureSQL(AProc: TDDProcedureDef): String; override;
    function DropSequenceSQL(ASequence: TDDSequenceDef): String; override;
    function DropDomainSQL(ADomain: TDDDomainDef): String; override;
    function DropExceptionSQL(AException: TDDExceptionDef): String; override;
    function DropSchemaSQL(ASchema: TDDSchemaDef): String; override;
    function DropRoleSQL(ARole: TDDRoleDef): String; override;
    function DropUserTypeSQL(AUserType: TDDUserTypeDef): String; override;
    function AddFieldSQL(AField: TDDFieldDef): String; override;
    function DropFieldSQL(AField: TDDFieldDef): String; override;
    function AlterFieldTypeSQL(AField: TDDFieldDef): String; override;
    function AlterFieldNullSQL(AField: TDDFieldDef): String; override;
    function AlterFieldDefaultSQL(AField: TDDFieldDef): String; override;
    function RenameFieldSQL(AField: TDDFieldDef; const ANewName: String): String; override;
    function RenameTableSQL(ATable: TDDTableDef; const ANewName: String): String; override;
    property CanAlterType: Boolean read FCanAlterType write FCanAlterType;
    property CanAlterNull: Boolean read FCanAlterNull write FCanAlterNull;
    property NoChecks: Boolean read FNoChecks write FNoChecks;
    property NoExceptions: Boolean read FNoExceptions write FNoExceptions;
    property NoSchemas: Boolean read FNoSchemas write FNoSchemas;
    property NoDomains: Boolean read FNoDomains write FNoDomains;
  end;

  { TMigRebuildEngine }

  // Test engine that rebuilds tables through IDDTableRebuilder
  TMigRebuildEngine = class(TMigTestEngine, IDDTableRebuilder)
  public
    function RebuildTableSQL(aCurrent, aDesired: TDDTableDef; aSQL: TStrings): Boolean;
  end;

  { TMigFirebirdEngine }

  // Test engine reporting the Firebird dialect name
  TMigFirebirdEngine = class(TMigTestEngine)
  public
    class function DialectName: String; override;
  end;

  { TTestDDMigrate }

  TTestDDMigrate = class(TTestCase)
  private
    FEngine: TMigTestEngine;
    FGenerator: TDDMigrationGenerator;
    FDesired, FCurrent: TFPDataDictionary;
    FSQL: TStringList;
    FEventCalls: Integer;
    procedure UseEngine(aEngine: TMigTestEngine);
    procedure Generate;
    function IndexOfSQL(const aSQL: String): Integer;
    procedure AssertSQL(const aSQL: String);
    procedure AssertNoSQL(const aSQL: String);
    procedure AssertOrder(const aStatements: array of String);
    procedure AssertSkipped(aObjectType: TObjectType; const aName: String; aReason: TDDSkipReason; const aText: String = '');
    procedure AssertNoSkipped;
    function SQLText: String;
    procedure DoRebuild(Sender: TObject; aCurrent, aDesired: TDDTableDef; aSQL: TStrings; var aHandled: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestNoDifferences;
    procedure TestCreateTable;
    procedure TestStatementOrder;
    procedure TestPhaseObjects;
    procedure TestDropTablesInForeignKeyOrder;
    procedure TestDropTablesInCycle;
    procedure TestDropColumnNotAllowed;
    procedure TestDropColumnAllowed;
    procedure TestDropTableNotAllowed;
    procedure TestKeepIndexes;
    procedure TestKeepObjects;
    procedure TestDropObjects;
    procedure TestChangedIndex;
    procedure TestChangedForeignKey;
    procedure TestChangedConstraints;
    procedure TestBackingIndexIgnored;
    procedure TestPrimaryKeyChange;
    procedure TestNarrowingBlocked;
    procedure TestNarrowingAllowed;
    procedure TestWidening;
    procedure TestNarrowingRules;
    procedure TestFieldNullAndDefault;
    procedure TestFieldIdentityNeedsRebuild;
    procedure TestClientPropertiesIgnored;
    procedure TestCannotAlterTypeNoRebuild;
    procedure TestCannotAlterNullNoRebuild;
    procedure TestRebuildInterface;
    procedure TestSQLiteRebuild;
    procedure TestRebuildEvent;
    procedure TestRebuildBlockedByNarrowing;
    procedure TestRebuildBlockedByDropColumn;
    procedure TestUnsupportedConstraintSkipped;
    procedure TestUnsupportedConstraintRebuilt;
    procedure TestUnsupportedObjectSkipped;
    procedure TestNoSchemas;
    procedure TestChangedViewDropCreate;
    procedure TestChangedViewReplace;
    procedure TestReplaceStructuralChange;
    procedure TestReplaceDefaults;
    procedure TestDependentViews;
    procedure TestViewOnAlteredTable;
    procedure TestTriggerOnChangedProcedure;
    procedure TestChangedException;
    procedure TestGrantsOfRecreatedView;
    procedure TestChangedGrant;
    procedure TestComments;
    procedure TestCommentOnly;
    procedure TestChangedSequenceSkipped;
    procedure TestGenerateFromDictionaries;
    procedure TestNoDomains;
  end;

  { TTestDDMigrateLive }

  // Migration executed on the test database
  TTestDDMigrateLive = class(TTestCase)
  private
    function Connector: TSQLDBConnector;
  published
    procedure TestPostgreSQLMigration;
  end;

implementation

uses
  testdddiff, testddutils;

{ TMigTestEngine }

constructor TMigTestEngine.Create;

begin
  inherited Create;
  FCanAlterType:=True;
  FCanAlterNull:=True;
end;


function TMigTestEngine.GetCanAlterFieldType: Boolean;

begin
  Result:=FCanAlterType;
end;


function TMigTestEngine.GetCanAlterNullability: Boolean;

begin
  Result:=FCanAlterNull;
end;


function TMigTestEngine.GetSupportsSchemas: Boolean;

begin
  Result:=not FNoSchemas;
end;


function TMigTestEngine.GetSupportsDomains: Boolean;

begin
  Result:=not FNoDomains;
end;


function TMigTestEngine.CreateCreateSQL(KeyFields: TFPDDFieldList): String;

begin
  Result:='CREATE TABLE '+TableDef.TableName;
end;


function TMigTestEngine.CreateIndexSQL(Index: TDDIndexDef): String;

begin
  Result:='CREATE INDEX '+Index.IndexName+' ON '+TableDef.TableName;
end;


function TMigTestEngine.CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String;

begin
  Result:='ADD FK '+TableDef.TableName+'.'+ForeignKey.KeyName;
end;


function TMigTestEngine.CreateSequenceSQL(Sequence: TDDSequenceDef): String;

begin
  Result:='CREATE SEQUENCE '+Sequence.SequenceName;
end;


function TMigTestEngine.CreateDomainSQL(Domain: TDDDomainDef): String;

begin
  Result:='CREATE DOMAIN '+Domain.DomainName;
end;


function TMigTestEngine.CreateCheckConstraintSQL(ACheck: TDDCheckConstraintDef): String;

begin
  if FNoChecks then
    Result:=''
  else
    Result:='ADD CHECK '+ObjectTableName(ACheck)+'.'+ACheck.ConstraintName;
end;


function TMigTestEngine.CreateUniqueConstraintSQL(AUnique: TDDUniqueConstraintDef): String;

begin
  Result:='ADD UNIQUE '+ObjectTableName(AUnique)+'.'+AUnique.ConstraintName;
end;


function TMigTestEngine.CreateViewSQL(AView: TDDViewDef): String;

begin
  Result:='CREATE VIEW '+AView.ViewName;
end;


function TMigTestEngine.CreateTriggerSQL(ATrigger: TDDTriggerDef): String;

begin
  Result:='CREATE TRIGGER '+ATrigger.TriggerName;
end;


function TMigTestEngine.CreateProcedureSQL(AProc: TDDProcedureDef): String;

begin
  Result:='CREATE PROCEDURE '+AProc.ProcedureName;
end;


function TMigTestEngine.CreateExceptionSQL(AException: TDDExceptionDef): String;

begin
  if FNoExceptions then
    Result:=''
  else
    Result:='CREATE EXCEPTION '+AException.ExceptionName;
end;


function TMigTestEngine.CreateSchemaSQL(ASchema: TDDSchemaDef): String;

begin
  Result:='CREATE SCHEMA '+ASchema.SchemaName;
end;


function TMigTestEngine.CreateRoleSQL(ARole: TDDRoleDef): String;

begin
  Result:='CREATE ROLE '+ARole.RoleName;
end;


function TMigTestEngine.CreateUserTypeSQL(AUserType: TDDUserTypeDef): String;

begin
  Result:='CREATE TYPE '+AUserType.TypeName;
end;


function TMigTestEngine.CreateCommentSQL(AObjectType: TObjectType; const AObjectName, AComment: String): String;

begin
  Result:='COMMENT '+ObjectTypeSQL(AObjectType)+' '+AObjectName+' '+AComment;
end;


function TMigTestEngine.CreateGrantSQL(AGrant: TDDGrantDef): String;

begin
  Result:='GRANT '+AGrant.ObjectName+' '+AGrant.Grantee;
end;


function TMigTestEngine.RevokeGrantSQL(AGrant: TDDGrantDef): String;

begin
  Result:='REVOKE '+AGrant.ObjectName+' '+AGrant.Grantee;
end;


function TMigTestEngine.DropTableSQL(ATable: TDDTableDef): String;

begin
  Result:='DROP TABLE '+ATable.TableName;
end;


function TMigTestEngine.DropIndexSQL(AIndex: TDDIndexDef): String;

begin
  Result:='DROP INDEX '+AIndex.IndexName;
end;


function TMigTestEngine.DropForeignKeySQL(AForeignKey: TDDForeignKeyDef): String;

begin
  Result:='DROP FK '+ObjectTableName(AForeignKey)+'.'+AForeignKey.KeyName;
end;


function TMigTestEngine.DropConstraintSQL(const ATableName, AConstraintName: String): String;

begin
  Result:='DROP CONSTRAINT '+ATableName+'.'+AConstraintName;
end;


function TMigTestEngine.DropViewSQL(AView: TDDViewDef): String;

begin
  Result:='DROP VIEW '+AView.ViewName;
end;


function TMigTestEngine.DropTriggerSQL(ATrigger: TDDTriggerDef): String;

begin
  Result:='DROP TRIGGER '+ATrigger.TriggerName;
end;


function TMigTestEngine.DropProcedureSQL(AProc: TDDProcedureDef): String;

begin
  Result:='DROP PROCEDURE '+AProc.ProcedureName;
end;


function TMigTestEngine.DropSequenceSQL(ASequence: TDDSequenceDef): String;

begin
  Result:='DROP SEQUENCE '+ASequence.SequenceName;
end;


function TMigTestEngine.DropDomainSQL(ADomain: TDDDomainDef): String;

begin
  Result:='DROP DOMAIN '+ADomain.DomainName;
end;


function TMigTestEngine.DropExceptionSQL(AException: TDDExceptionDef): String;

begin
  if FNoExceptions then
    Result:=''
  else
    Result:='DROP EXCEPTION '+AException.ExceptionName;
end;


function TMigTestEngine.DropSchemaSQL(ASchema: TDDSchemaDef): String;

begin
  Result:='DROP SCHEMA '+ASchema.SchemaName;
end;


function TMigTestEngine.DropRoleSQL(ARole: TDDRoleDef): String;

begin
  Result:='DROP ROLE '+ARole.RoleName;
end;


function TMigTestEngine.DropUserTypeSQL(AUserType: TDDUserTypeDef): String;

begin
  Result:='DROP TYPE '+AUserType.TypeName;
end;


function TMigTestEngine.AddFieldSQL(AField: TDDFieldDef): String;

begin
  Result:='ADD FIELD '+ObjectTableName(AField)+'.'+AField.FieldName;
end;


function TMigTestEngine.DropFieldSQL(AField: TDDFieldDef): String;

begin
  Result:='DROP FIELD '+ObjectTableName(AField)+'.'+AField.FieldName;
end;


function TMigTestEngine.AlterFieldTypeSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TYPE '+ObjectTableName(AField)+'.'+AField.FieldName;
end;


function TMigTestEngine.AlterFieldNullSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER NULL '+ObjectTableName(AField)+'.'+AField.FieldName;
end;


function TMigTestEngine.AlterFieldDefaultSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER DEFAULT '+ObjectTableName(AField)+'.'+AField.FieldName;
end;


function TMigTestEngine.RenameFieldSQL(AField: TDDFieldDef; const ANewName: String): String;

begin
  Result:='RENAME FIELD '+ObjectTableName(AField)+'.'+AField.FieldName+' '+ANewName;
end;


function TMigTestEngine.RenameTableSQL(ATable: TDDTableDef; const ANewName: String): String;

begin
  Result:='RENAME TABLE '+ATable.TableName+' '+ANewName;
end;


{ TMigRebuildEngine }

function TMigRebuildEngine.RebuildTableSQL(aCurrent, aDesired: TDDTableDef; aSQL: TStrings): Boolean;

begin
  aSQL.Add('REBUILD '+aCurrent.TableName+' AS '+aDesired.TableName);
  Result:=True;
end;


{ TMigFirebirdEngine }

class function TMigFirebirdEngine.DialectName: String;

begin
  Result:='Firebird';
end;


{ TTestDDMigrate }

procedure TTestDDMigrate.SetUp;

begin
  inherited SetUp;
  FDesired:=TFPDataDictionary.Create;
  FCurrent:=TFPDataDictionary.Create;
  BuildDiffDictionary(FDesired);
  BuildDiffDictionary(FCurrent);
  FDesired.Views.ViewByName('V_MASTER').Source:='SELECT 1 AS ID';
  FCurrent.Views.ViewByName('V_MASTER').Source:='SELECT 1 AS ID';
  FSQL:=TStringList.Create;
  UseEngine(TMigTestEngine.Create);
end;


procedure TTestDDMigrate.TearDown;

begin
  FreeAndNil(FGenerator);
  FreeAndNil(FEngine);
  FreeAndNil(FSQL);
  FreeAndNil(FDesired);
  FreeAndNil(FCurrent);
  inherited TearDown;
end;


procedure TTestDDMigrate.UseEngine(aEngine: TMigTestEngine);

begin
  FreeAndNil(FGenerator);
  FreeAndNil(FEngine);
  FEngine:=aEngine;
  FGenerator:=TDDMigrationGenerator.Create(FEngine);
end;


procedure TTestDDMigrate.Generate;

begin
  FSQL.Clear;
  FGenerator.GenerateFromDictionaries(FDesired,FCurrent,FSQL);
end;


function TTestDDMigrate.SQLText: String;

begin
  Result:=StringReplace(Trim(FSQL.Text),LineEnding,' | ',[rfReplaceAll]);
end;


function TTestDDMigrate.IndexOfSQL(const aSQL: String): Integer;

begin
  Result:=FSQL.IndexOf(aSQL);
end;


procedure TTestDDMigrate.AssertSQL(const aSQL: String);

begin
  AssertTrue('Statement "'+aSQL+'" in: '+SQLText,IndexOfSQL(aSQL)>=0);
end;


procedure TTestDDMigrate.AssertNoSQL(const aSQL: String);

begin
  AssertTrue('No statement "'+aSQL+'" in: '+SQLText,IndexOfSQL(aSQL)<0);
end;


procedure TTestDDMigrate.AssertOrder(const aStatements: array of String);

var
  lIndex, lPos, lLast: Integer;

begin
  lLast:=-1;
  for lIndex:=0 to High(aStatements) do
    begin
    lPos:=IndexOfSQL(aStatements[lIndex]);
    AssertTrue('Statement "'+aStatements[lIndex]+'" in: '+SQLText,lPos>=0);
    AssertTrue('Statement "'+aStatements[lIndex]+'" after the previous one in: '+SQLText,lPos>lLast);
    lLast:=lPos;
    end;
end;


procedure TTestDDMigrate.AssertSkipped(aObjectType: TObjectType; const aName: String; aReason: TDDSkipReason;
  const aText: String);

var
  lChange: TDDSkippedChange;
  lList: TStringList;

begin
  lChange:=FGenerator.Skipped.FindChange(aObjectType,aName);
  lList:=TStringList.Create;
  try
    FGenerator.Skipped.ToStrings(lList);
    AssertNotNull('Skipped change for '+aName+' in: '+lList.CommaText,lChange);
  finally
    lList.Free;
  end;
  AssertTrue('Skip reason of '+aName+': '+lChange.Message,aReason=lChange.Reason);
  if aText<>'' then
    AssertTrue('Message of '+aName+' mentions "'+aText+'": '+lChange.Message,Pos(aText,lChange.Message)>0);
end;


procedure TTestDDMigrate.AssertNoSkipped;

var
  lList: TStringList;

begin
  lList:=TStringList.Create;
  try
    FGenerator.Skipped.ToStrings(lList);
    AssertEquals('No skipped changes: '+lList.CommaText,0,FGenerator.Skipped.Count);
  finally
    lList.Free;
  end;
end;


procedure TTestDDMigrate.DoRebuild(Sender: TObject; aCurrent, aDesired: TDDTableDef; aSQL: TStrings;
  var aHandled: Boolean);

begin
  Inc(FEventCalls);
  aSQL.Add('EVENT REBUILD '+aDesired.TableName);
  aHandled:=True;
end;


procedure TTestDDMigrate.TestNoDifferences;

begin
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestCreateTable;

var
  lTable: TDDTableDef;

begin
  lTable:=FDesired.Tables.AddTable('NEWT');
  lTable.Comment:='New table';
  with lTable.Fields.AddField('ID') do
    begin
    FieldType:=ftInteger;
    Required:=True;
    end;
  with lTable.Fields.AddField('MASTER_ID') do
    begin
    FieldType:=ftInteger;
    Comment:='Master';
    end;
  with lTable.Indexes.AddIndex('PK_NEWT') do
    begin
    Fields:='ID';
    Options:=[ixPrimary];
    end;
  lTable.Indexes.AddIndex('IDX_NEWT_MASTER').Fields:='MASTER_ID';
  lTable.CheckConstraints.AddCheckConstraint('CK_NEWT').Expression:='ID > 0';
  lTable.UniqueConstraints.AddUniqueConstraint('UQ_NEWT').Fields:='MASTER_ID';
  with lTable.ForeignKeys.AddForeignKey('FK_NEWT_MASTER') do
    begin
    KeyFields:='MASTER_ID';
    ReferencesTable:='MASTER';
    ReferencedFields:='ID';
    end;
  Generate;
  AssertOrder(['CREATE TABLE NEWT','CREATE INDEX IDX_NEWT_MASTER ON NEWT','ADD CHECK NEWT.CK_NEWT',
               'ADD UNIQUE NEWT.UQ_NEWT','ADD FK NEWT.FK_NEWT_MASTER','COMMENT TABLE NEWT New table',
               'COMMENT COLUMN NEWT.MASTER_ID Master']);
  AssertNoSQL('CREATE INDEX PK_NEWT ON NEWT');
  AssertEquals('Statements of a new table: '+SQLText,7,FSQL.Count);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestStatementOrder;

var
  lTable: TDDTableDef;

begin
  FGenerator.Options:=[dmoAllowDropColumn,dmoAllowDropTable];
  // Current state: objects that disappear or change
  FCurrent.Views.AddView('V_OLD').Source:='SELECT 1';
  FCurrent.Triggers.FindTrigger('TR_MASTER','MASTER').Body:='BEGIN OLD; END';
  FCurrent.Tables.TableByName('DETAIL').AddField('OLDCOL').FieldType:=ftInteger;
  FCurrent.Tables.AddTable('OLDTABLE').AddField('ID').FieldType:=ftInteger;
  with FDesired.Tables.TableByName('DETAIL').ForeignKeys[0] do
    OnDelete:=faNoAction;
  // Desired state: new and changed objects
  FDesired.Schemas.AddSchema('S_NEW');
  FDesired.Domains.AddDomain('D_NEW').FieldType:=ftInteger;
  FDesired.UserTypes.AddUserType('T_NEW');
  FDesired.Sequences.AddSequence('SEQ_NEW');
  lTable:=FDesired.Tables.AddTable('NEWT');
  lTable.AddField('ID').FieldType:=ftInteger;
  FDesired.Tables.TableByName('MASTER').AddField('EXTRA').FieldType:=ftDate;
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=80;
  FDesired.Tables.TableByName('MASTER').Indexes.AddIndex('IDX_NEW').Fields:='EXTRA';
  FDesired.Views.AddView('V_NEW').Source:='SELECT 2';
  FDesired.Procedures.AddProcedure('P_NEW').Body:='BEGIN END';
  FDesired.Triggers.FindTrigger('TR_MASTER','MASTER').Body:='BEGIN NEW; END';
  Generate;
  AssertOrder(['DROP TRIGGER TR_MASTER','DROP VIEW V_OLD','DROP FK DETAIL.FK_DETAIL_MASTER',
               'CREATE SCHEMA S_NEW','CREATE DOMAIN D_NEW','CREATE TYPE T_NEW','CREATE SEQUENCE SEQ_NEW',
               'CREATE TABLE NEWT','ALTER TYPE MASTER.NAME',
               'CREATE INDEX IDX_NEW ON MASTER','ADD FK DETAIL.FK_DETAIL_MASTER',
               'CREATE VIEW V_NEW','CREATE PROCEDURE P_NEW','CREATE TRIGGER TR_MASTER',
               'DROP FIELD DETAIL.OLDCOL','DROP TABLE OLDTABLE']);
  AssertOrder(['CREATE TABLE NEWT','ADD FIELD MASTER.EXTRA','CREATE INDEX IDX_NEW ON MASTER']);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestPhaseObjects;

begin
  FDesired.Sequences.AddSequence('SEQ_NEW');
  FDesired.Views.AddView('V_NEW');
  Generate;
  AssertEquals('Two statements',2,FSQL.Count);
  AssertTrue('Phase of the sequence',TDDMigrationPhase(PtrInt(FSQL.Objects[0]))=mpCreateSequences);
  AssertTrue('Phase of the view',TDDMigrationPhase(PtrInt(FSQL.Objects[1]))=mpCreateViews);
end;


procedure TTestDDMigrate.TestDropTablesInForeignKeyOrder;

  procedure AddRef(const aName, aRef: String);

  begin
    with FCurrent.Tables.AddTable(aName) do
      begin
      AddField('ID').FieldType:=ftInteger;
      if aRef<>'' then
        with ForeignKeys.AddForeignKey('FK_'+aName) do
          begin
          KeyFields:='ID';
          ReferencesTable:=aRef;
          ReferencedFields:='ID';
          end;
      end;
  end;

begin
  FGenerator.Options:=[dmoAllowDropTable];
  AddRef('TA','');
  AddRef('TB','TA');
  AddRef('TC','TB');
  Generate;
  AssertOrder(['DROP TABLE TC','DROP TABLE TB','DROP TABLE TA']);
  AssertNoSQL('DROP FK TB.FK_TB');
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestDropTablesInCycle;

begin
  FGenerator.Options:=[dmoAllowDropTable];
  with FCurrent.Tables.AddTable('TA') do
    with ForeignKeys.AddForeignKey('FK_TA') do
      begin
      KeyFields:='ID';
      ReferencesTable:='TB';
      ReferencedFields:='ID';
      end;
  with FCurrent.Tables.AddTable('TB') do
    with ForeignKeys.AddForeignKey('FK_TB') do
      begin
      KeyFields:='ID';
      ReferencesTable:='TA';
      ReferencedFields:='ID';
      end;
  Generate;
  AssertOrder(['DROP FK TA.FK_TA','DROP FK TB.FK_TB','DROP TABLE TA','DROP TABLE TB']);
end;


procedure TTestDDMigrate.TestDropColumnNotAllowed;

begin
  FCurrent.Tables.TableByName('MASTER').AddField('OLDCOL').FieldType:=ftInteger;
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otField,'OLDCOL',srNotAllowed,'dmoAllowDropColumn');
end;


procedure TTestDDMigrate.TestDropColumnAllowed;

begin
  FCurrent.Tables.TableByName('MASTER').AddField('OLDCOL').FieldType:=ftInteger;
  FGenerator.Options:=[dmoAllowDropColumn];
  Generate;
  AssertEquals('Drop statement: '+SQLText,'DROP FIELD MASTER.OLDCOL',SQLText);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestDropTableNotAllowed;

begin
  FCurrent.Tables.AddTable('OLDTABLE');
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otTable,'OLDTABLE',srNotAllowed,'dmoAllowDropTable');
end;


procedure TTestDDMigrate.TestKeepIndexes;

begin
  FCurrent.Tables.TableByName('MASTER').Indexes.AddIndex('IDX_OLD').Fields:='NAME';
  Generate;
  AssertEquals('Surplus index dropped','DROP INDEX IDX_OLD',SQLText);
  FGenerator.Options:=[dmoKeepIndexes];
  Generate;
  AssertEquals('Surplus index kept: '+SQLText,0,FSQL.Count);
  AssertSkipped(otIndexDef,'IDX_OLD',srNotAllowed,'dmoKeepIndexes');
end;


procedure TTestDDMigrate.TestKeepObjects;

begin
  FCurrent.Sequences.AddSequence('SEQ_OLD');
  FCurrent.Roles.AddRole('R_OLD');
  FCurrent.Grants.AddGrant(otTable,'DETAIL','R_READER');
  FCurrent.Views.AddView('V_OLD').Source:='SELECT 1';
  FCurrent.Procedures.AddProcedure('P_OLD').Body:='BEGIN END';
  FCurrent.Triggers.AddTrigger('TR_OLD').Body:='BEGIN END';
  FCurrent.Exceptions.AddException('E_OLD').Message:='Old';
  FGenerator.Options:=[dmoKeepObjects];
  Generate;
  AssertEquals('Nothing dropped: '+SQLText,0,FSQL.Count);
  AssertSkipped(otSequenceDef,'SEQ_OLD',srNotAllowed,'dmoKeepObjects');
  AssertSkipped(otRoleDef,'R_OLD',srNotAllowed);
  AssertSkipped(otGrantDef,'DETAIL:R_READER',srNotAllowed);
  AssertSkipped(otViewDef,'V_OLD',srNotAllowed,'dmoKeepObjects');
  AssertSkipped(otProcedureDef,'P_OLD',srNotAllowed,'dmoKeepObjects');
  AssertSkipped(otTriggerDef,'TR_OLD',srNotAllowed,'dmoKeepObjects');
  AssertSkipped(otExceptionDef,'E_OLD',srNotAllowed,'dmoKeepObjects');
end;


procedure TTestDDMigrate.TestDropObjects;

begin
  FGenerator.Options:=[dmoAllowDropTable];
  FCurrent.Tables.AddTable('OLDTABLE');
  FCurrent.Schemas.AddSchema('S_OLD');
  FCurrent.Domains.AddDomain('D_OLD');
  FCurrent.UserTypes.AddUserType('T_OLD');
  FCurrent.Sequences.AddSequence('SEQ_OLD');
  FCurrent.Roles.AddRole('R_OLD');
  FCurrent.Procedures.AddProcedure('P_OLD');
  FCurrent.Grants.AddGrant(otTable,'DETAIL','R_READER');
  Generate;
  AssertOrder(['REVOKE DETAIL R_READER','DROP PROCEDURE P_OLD','DROP TABLE OLDTABLE','DROP SEQUENCE SEQ_OLD',
               'DROP DOMAIN D_OLD','DROP TYPE T_OLD','DROP ROLE R_OLD','DROP SCHEMA S_OLD']);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestChangedIndex;

begin
  FDesired.Tables.TableByName('MASTER').Indexes.IndexByName('IDX_MASTER_NAME').Options:=[ixUnique];
  Generate;
  AssertOrder(['DROP INDEX IDX_MASTER_NAME','CREATE INDEX IDX_MASTER_NAME ON MASTER']);
  AssertEquals('Two statements',2,FSQL.Count);
end;


procedure TTestDDMigrate.TestChangedForeignKey;

begin
  FDesired.Tables.TableByName('DETAIL').ForeignKeys[0].OnDelete:=faSetNull;
  FDesired.Tables.TableByName('DETAIL').ForeignKeys.AddForeignKey('FK_NEW').ReferencesTable:='MASTER';
  Generate;
  AssertOrder(['DROP FK DETAIL.FK_DETAIL_MASTER','ADD FK DETAIL.FK_DETAIL_MASTER']);
  AssertSQL('ADD FK DETAIL.FK_NEW');
  AssertEquals('Three statements',3,FSQL.Count);
end;


procedure TTestDDMigrate.TestChangedConstraints;

begin
  FDesired.Tables.TableByName('MASTER').CheckConstraints[0].Expression:='ID > 5';
  FDesired.Tables.TableByName('MASTER').UniqueConstraints.AddUniqueConstraint('UQ_NEW').Fields:='ID;NAME';
  FCurrent.Tables.TableByName('MASTER').CheckConstraints.AddCheckConstraint('CK_OLD').Expression:='1=1';
  Generate;
  AssertOrder(['DROP CONSTRAINT MASTER.CK_MASTER_ID','ADD CHECK MASTER.CK_MASTER_ID']);
  AssertOrder(['DROP CONSTRAINT MASTER.CK_OLD','ADD UNIQUE MASTER.UQ_NEW']);
  AssertEquals('Four statements: '+SQLText,4,FSQL.Count);
end;


procedure TTestDDMigrate.TestBackingIndexIgnored;

begin
  with FCurrent.Tables.TableByName('MASTER').Indexes.AddIndex('RDB$UQ_INDEX') do
    begin
    Fields:='NAME';
    ConstraintName:='UQ_MASTER_NAME';
    end;
  Generate;
  AssertEquals('Index backing a unique constraint is left alone: '+SQLText,0,FSQL.Count);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestPrimaryKeyChange;

begin
  FDesired.Tables.TableByName('MASTER').Indexes.IndexByName('PK_MASTER').Fields:='ID;NAME';
  Generate;
  AssertEquals('No statement for a primary key change: '+SQLText,0,FSQL.Count);
  AssertSkipped(otIndexDef,'PK_MASTER',srNotSupported,'rebuild');
  UseEngine(TMigRebuildEngine.Create);
  Generate;
  AssertEquals('Primary key changed by a rebuild','REBUILD MASTER AS MASTER',SQLText);
end;


procedure TTestDDMigrate.TestNarrowingBlocked;

begin
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=20;
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otField,'NAME',srNarrowing,'dmoAllowNarrowing');
end;


procedure TTestDDMigrate.TestNarrowingAllowed;

begin
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=20;
  FGenerator.Options:=[dmoAllowNarrowing];
  Generate;
  AssertEquals('Narrowing applied','ALTER TYPE MASTER.NAME',SQLText);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestWidening;

begin
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('ID').FieldType:=ftLargeint;
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').FieldType:=ftMemo;
  Generate;
  AssertOrder(['ALTER TYPE MASTER.ID','ALTER TYPE MASTER.NAME']);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestNarrowingRules;

var
  lDD: TFPDataDictionary;
  lTable: TDDTableDef;
  lCur, lNew: TDDFieldDef;

  function Narrowing(aCurType: TFieldType; aCurSize, aCurPrec: Integer; aNewType: TFieldType;
    aNewSize, aNewPrec: Integer): Boolean;

  begin
    lCur.FieldType:=aCurType;
    lCur.Size:=aCurSize;
    lCur.Precision:=aCurPrec;
    lNew.FieldType:=aNewType;
    lNew.Size:=aNewSize;
    lNew.Precision:=aNewPrec;
    Result:=IsNarrowingFieldChange(lCur,lNew,FEngine);
  end;

begin
  lDD:=TFPDataDictionary.Create;
  try
    lTable:=lDD.Tables.AddTable('T');
    lCur:=lTable.AddField('CUR');
    lNew:=lTable.AddField('NEW');
    AssertFalse('Integer to bigint',Narrowing(ftInteger,0,0,ftLargeint,0,0));
    AssertTrue('Bigint to integer',Narrowing(ftLargeint,0,0,ftInteger,0,0));
    AssertTrue('Integer to smallint',Narrowing(ftInteger,0,0,ftSmallint,0,0));
    AssertFalse('Longer varchar',Narrowing(ftString,20,0,ftString,50,0));
    AssertTrue('Shorter varchar',Narrowing(ftString,50,0,ftString,20,0));
    AssertFalse('Varchar to memo',Narrowing(ftString,50,0,ftMemo,0,0));
    AssertTrue('Memo to varchar',Narrowing(ftMemo,0,0,ftString,200,0));
    AssertFalse('Char to longer varchar',Narrowing(ftFixedChar,10,0,ftString,10,0));
    AssertTrue('Varchar to char',Narrowing(ftString,10,0,ftFixedChar,10,0));
    AssertFalse('More digits',Narrowing(ftBCD,2,10,ftBCD,2,12));
    AssertTrue('Fewer integer digits',Narrowing(ftBCD,2,10,ftBCD,3,10));
    AssertTrue('Fewer decimals',Narrowing(ftBCD,4,12,ftBCD,2,12));
    AssertTrue('String to integer',Narrowing(ftString,10,0,ftInteger,0,0));
    AssertTrue('Integer to string',Narrowing(ftInteger,0,0,ftString,20,0));
    AssertFalse('Date to timestamp',Narrowing(ftDate,0,0,ftDateTime,0,0));
    AssertTrue('Timestamp to date',Narrowing(ftDateTime,0,0,ftDate,0,0));
    AssertFalse('Single to double',Narrowing(ftSingle,0,0,ftFloat,0,0));
    AssertFalse('Varbinary to blob',Narrowing(ftVarBytes,10,0,ftBlob,0,0));
    lCur.FieldType:=ftUnknown;
    lCur.DBTypeName:='VARCHAR(30)';
    lNew.FieldType:=ftUnknown;
    lNew.DBTypeName:='VARCHAR(10)';
    AssertTrue('Native types are mapped by the engine',IsNarrowingFieldChange(lCur,lNew,FEngine));
    lNew.DBTypeName:='VARCHAR(60)';
    AssertFalse('Native widening',IsNarrowingFieldChange(lCur,lNew,FEngine));
    lCur.DBTypeName:='dd_t_status';
    lNew.DBTypeName:='dd_t_other';
    AssertTrue('Unknown native types count as narrowing',IsNarrowingFieldChange(lCur,lNew,FEngine));
  finally
    lDD.Free;
  end;
end;


procedure TTestDDMigrate.TestFieldNullAndDefault;

begin
  with FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME') do
    begin
    Required:=True;
    DBDefault:='''x''';
    end;
  Generate;
  AssertEquals('Null and default changed','ALTER NULL MASTER.NAME | ALTER DEFAULT MASTER.NAME',SQLText);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestFieldIdentityNeedsRebuild;

begin
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('ID').IdentityKind:=ikByDefault;
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otField,'ID',srNotSupported,'rebuild');
end;


procedure TTestDDMigrate.TestClientPropertiesIgnored;

begin
  with FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME') do
    begin
    DisplayLabel:='Name';
    DisplayWidth:=30;
    DefaultExpression:='abc';
    end;
  Generate;
  AssertEquals('Client-side properties give no statements: '+SQLText,0,FSQL.Count);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestCannotAlterTypeNoRebuild;

begin
  FEngine.CanAlterType:=False;
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=80;
  FDesired.Tables.TableByName('MASTER').AddField('EXTRA').FieldType:=ftDate;
  Generate;
  AssertEquals('Only the new field: '+SQLText,'ADD FIELD MASTER.EXTRA',SQLText);
  AssertSkipped(otField,'NAME',srNotSupported,'rebuild');
  AssertEquals('One skipped change',1,FGenerator.Skipped.Count);
end;


procedure TTestDDMigrate.TestCannotAlterNullNoRebuild;

begin
  FEngine.CanAlterNull:=False;
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Required:=True;
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otField,'NAME',srNotSupported,'nullability');
end;


procedure TTestDDMigrate.TestRebuildInterface;

var
  lEngine: TMigRebuildEngine;

begin
  lEngine:=TMigRebuildEngine.Create;
  lEngine.CanAlterType:=False;
  lEngine.CanAlterNull:=False;
  UseEngine(lEngine);
  with FDesired.Tables.TableByName('MASTER') do
    begin
    Fields.FieldByName('NAME').Size:=80;
    Fields.FieldByName('NAME').Required:=True;
    AddField('EXTRA').FieldType:=ftDate;
    Comment:='Masters';
    end;
  FDesired.Tables.TableByName('DETAIL').AddField('EXTRA').FieldType:=ftDate;
  Generate;
  AssertEquals('Rebuild replaces the alterations of MASTER only',
               'REBUILD MASTER AS MASTER | ADD FIELD DETAIL.EXTRA | COMMENT TABLE MASTER Masters',SQLText);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestSQLiteRebuild;

var
  lEngine: TFPDDSQLiteSQLEngine;
  lGenerator: TDDMigrationGenerator;
  lDesired, lCurrent: TFPDataDictionary;
  lList: TStringList;

  // Dictionary with one table T (ID of type aIDType, NAME VARCHAR(20)).
  procedure BuildTable(aDD: TFPDataDictionary; aIDType: TFieldType);

  begin
    with aDD.Tables.AddTable('T') do
      begin
      AddField('ID').FieldType:=aIDType;
      with AddField('NAME') do
        begin
        FieldType:=ftString;
        Size:=20;
        end;
      end;
  end;

begin
  lEngine:=TFPDDSQLiteSQLEngine.Create;
  lGenerator:=TDDMigrationGenerator.Create(lEngine);
  lDesired:=TFPDataDictionary.Create;
  lCurrent:=TFPDataDictionary.Create;
  lList:=TStringList.Create;
  try
    AssertTrue('SQLite engine implements IDDTableRebuilder',Supports(lEngine,IDDTableRebuilder));
    BuildTable(lCurrent,ftInteger);
    BuildTable(lDesired,ftLargeint);
    FSQL.Clear;
    lGenerator.GenerateFromDictionaries(lDesired,lCurrent,FSQL);
    lGenerator.Skipped.ToStrings(lList);
    AssertEquals('No skipped changes: '+lList.CommaText,0,lGenerator.Skipped.Count);
    AssertTrue('Rebuild creates the new table: '+SQLText,Pos('CREATE TABLE',UpperCase(FSQL.Text))>0);
    AssertTrue('Rebuild copies the data: '+SQLText,Pos('INSERT INTO',UpperCase(FSQL.Text))>0);
    AssertTrue('Rebuild drops the old table: '+SQLText,Pos('DROP TABLE',UpperCase(FSQL.Text))>0);
    AssertTrue('Rebuild renames the new table: '+SQLText,Pos('RENAME TO',UpperCase(FSQL.Text))>0);
    AssertEquals('No ALTER COLUMN: '+SQLText,0,Pos('ALTER COLUMN',UpperCase(FSQL.Text)));
  finally
    lList.Free;
    lCurrent.Free;
    lDesired.Free;
    lGenerator.Free;
    lEngine.Free;
  end;
end;


procedure TTestDDMigrate.TestRebuildEvent;

begin
  FEngine.CanAlterType:=False;
  FGenerator.OnRebuildTable:=@DoRebuild;
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=80;
  Generate;
  AssertEquals('Event rebuilds the table','EVENT REBUILD MASTER',SQLText);
  AssertEquals('Event called once',1,FEventCalls);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestRebuildBlockedByNarrowing;

var
  lEngine: TMigRebuildEngine;

begin
  lEngine:=TMigRebuildEngine.Create;
  lEngine.CanAlterNull:=False;
  UseEngine(lEngine);
  with FDesired.Tables.TableByName('MASTER') do
    begin
    Fields.FieldByName('NAME').Size:=10;
    Fields.FieldByName('ID').Required:=False;
    end;
  Generate;
  AssertEquals('No rebuild when it would narrow: '+SQLText,0,FSQL.Count);
  AssertSkipped(otField,'NAME',srNarrowing);
  AssertSkipped(otField,'ID',srNotSupported,'not allowed');
end;


procedure TTestDDMigrate.TestRebuildBlockedByDropColumn;

var
  lEngine: TMigRebuildEngine;

begin
  lEngine:=TMigRebuildEngine.Create;
  lEngine.CanAlterType:=False;
  UseEngine(lEngine);
  FCurrent.Tables.TableByName('MASTER').AddField('OLDCOL').FieldType:=ftInteger;
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=80;
  Generate;
  AssertEquals('No rebuild when it would drop a column: '+SQLText,0,FSQL.Count);
  AssertSkipped(otField,'OLDCOL',srNotAllowed);
  AssertSkipped(otField,'NAME',srNotSupported,'dmoAllowDropColumn');
  FGenerator.Options:=[dmoAllowDropColumn];
  Generate;
  AssertEquals('Rebuild once dropping is allowed','REBUILD MASTER AS MASTER',SQLText);
end;


procedure TTestDDMigrate.TestUnsupportedConstraintSkipped;

begin
  FEngine.NoChecks:=True;
  FDesired.Tables.TableByName('MASTER').CheckConstraints.AddCheckConstraint('CK_NEW').Expression:='ID < 100';
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otCheckConstraintDef,'CK_NEW',srNotSupported,'rebuild');
end;


procedure TTestDDMigrate.TestUnsupportedConstraintRebuilt;

var
  lEngine: TMigRebuildEngine;

begin
  lEngine:=TMigRebuildEngine.Create;
  lEngine.NoChecks:=True;
  UseEngine(lEngine);
  FDesired.Tables.TableByName('MASTER').CheckConstraints.AddCheckConstraint('CK_NEW').Expression:='ID < 100';
  Generate;
  AssertEquals('Constraint added by a rebuild','REBUILD MASTER AS MASTER',SQLText);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestUnsupportedObjectSkipped;

begin
  FEngine.NoExceptions:=True;
  FDesired.Exceptions.AddException('E_NEW').Message:='New';
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otExceptionDef,'E_NEW',srNotSupported,'not supported');
end;


procedure TTestDDMigrate.TestNoSchemas;

begin
  FEngine.NoSchemas:=True;
  FDesired.Schemas.AddSchema('S_NEW');
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otSchemaDef,'S_NEW',srNotSupported,'schemas');
end;


procedure TTestDDMigrate.TestChangedViewDropCreate;

begin
  FDesired.Views.ViewByName('V_MASTER').Source:='SELECT ID FROM MASTER';
  Generate;
  AssertEquals('View dropped and created','DROP VIEW V_MASTER | CREATE VIEW V_MASTER',SQLText);
end;


procedure TTestDDMigrate.TestChangedViewReplace;

begin
  FGenerator.ReplaceKinds:=[rkView];
  FDesired.Views.ViewByName('V_MASTER').Source:='SELECT ID FROM MASTER';
  Generate;
  AssertEquals('View replaced','CREATE OR REPLACE VIEW V_MASTER',SQLText);
end;


procedure TTestDDMigrate.TestReplaceStructuralChange;

begin
  FGenerator.ReplaceKinds:=[rkView,rkProcedure];
  FDesired.Views.ViewByName('V_MASTER').ColumnNames:='A;B';
  FDesired.Procedures.ProcedureByName('P_COUNT').Params[0].FieldType:=ftLargeint;
  Generate;
  AssertOrder(['DROP VIEW V_MASTER','DROP PROCEDURE P_COUNT','CREATE VIEW V_MASTER','CREATE PROCEDURE P_COUNT']);
  AssertEquals('Four statements: '+SQLText,4,FSQL.Count);
end;


procedure TTestDDMigrate.TestReplaceDefaults;

begin
  AssertTrue('ANSI engine replaces nothing',FGenerator.ReplaceKinds=[]);
  UseEngine(TMigFirebirdEngine.Create);
  AssertTrue('Firebird replaces views, procedures and triggers',FGenerator.ReplaceKinds=[rkView,rkProcedure,rkTrigger]);
  AssertEquals('Firebird clause','OR ALTER',FGenerator.ReplaceClause);
  FDesired.Triggers.FindTrigger('TR_MASTER','MASTER').Body:='BEGIN NEW; END';
  Generate;
  AssertEquals('Trigger altered','CREATE OR ALTER TRIGGER TR_MASTER',SQLText);
end;


procedure TTestDDMigrate.TestDependentViews;

begin
  FDesired.Views.AddView('V_TOP').Source:='SELECT * FROM V_MASTER';
  FCurrent.Views.AddView('V_TOP').Source:='SELECT * FROM V_MASTER';
  FDesired.Views.ViewByName('V_MASTER').Source:='SELECT ID FROM MASTER';
  Generate;
  AssertEquals('Dependent view dropped first and created last',
               'DROP VIEW V_TOP | DROP VIEW V_MASTER | CREATE VIEW V_MASTER | CREATE VIEW V_TOP',SQLText);
end;


procedure TTestDDMigrate.TestViewOnAlteredTable;

begin
  FDesired.Views.ViewByName('V_MASTER').Source:='SELECT ID, NAME FROM MASTER';
  FCurrent.Views.ViewByName('V_MASTER').Source:='SELECT ID, NAME FROM MASTER';
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=80;
  Generate;
  AssertEquals('View on an altered table is recreated',
               'DROP VIEW V_MASTER | ALTER TYPE MASTER.NAME | CREATE VIEW V_MASTER',SQLText);
end;


procedure TTestDDMigrate.TestTriggerOnChangedProcedure;

begin
  FDesired.Triggers.FindTrigger('TR_MASTER','MASTER').Body:='BEGIN EXECUTE PROCEDURE P_COUNT(1); END';
  FCurrent.Triggers.FindTrigger('TR_MASTER','MASTER').Body:='BEGIN EXECUTE PROCEDURE P_COUNT(1); END';
  FDesired.Procedures.ProcedureByName('P_COUNT').Body:='BEGIN RETURN 2; END';
  Generate;
  AssertEquals('Trigger using the procedure is recreated',
               'DROP TRIGGER TR_MASTER | DROP PROCEDURE P_COUNT | CREATE PROCEDURE P_COUNT | CREATE TRIGGER TR_MASTER',
               SQLText);
end;


procedure TTestDDMigrate.TestChangedException;

begin
  FDesired.Exceptions.ExceptionByName('E_STOCK').Message:='Out of stock';
  FDesired.Procedures.ProcedureByName('P_COUNT').Body:='BEGIN EXCEPTION E_STOCK; END';
  FCurrent.Procedures.ProcedureByName('P_COUNT').Body:='BEGIN EXCEPTION E_STOCK; END';
  Generate;
  AssertEquals('Exception recreated with the procedure that uses it',
               'DROP PROCEDURE P_COUNT | DROP EXCEPTION E_STOCK | CREATE EXCEPTION E_STOCK | CREATE PROCEDURE P_COUNT',
               SQLText);
end;


procedure TTestDDMigrate.TestGrantsOfRecreatedView;

begin
  FDesired.Grants.AddGrant(otViewDef,'V_MASTER','R_READER').Privileges:=[gpSelect];
  FCurrent.Grants.AddGrant(otViewDef,'V_MASTER','R_READER').Privileges:=[gpSelect];
  FDesired.Views.ViewByName('V_MASTER').Source:='SELECT ID FROM MASTER';
  Generate;
  AssertEquals('Grant on a recreated view is given again',
               'DROP VIEW V_MASTER | CREATE VIEW V_MASTER | GRANT V_MASTER R_READER',SQLText);
end;


procedure TTestDDMigrate.TestChangedGrant;

begin
  FDesired.Grants.FindGrant(otTable,'MASTER','R_READER').Privileges:=[gpSelect,gpUpdate];
  FDesired.Grants.AddGrant(otTable,'DETAIL','R_READER');
  Generate;
  AssertEquals('Changed grant revoked and given','REVOKE MASTER R_READER | GRANT MASTER R_READER | GRANT DETAIL R_READER',
               SQLText);
end;


procedure TTestDDMigrate.TestComments;

begin
  FDesired.Views.AddView('V_NEW').Comment:='New view';
  FDesired.Sequences.AddSequence('SEQ_NEW').Comment:='New sequence';
  FDesired.Tables.TableByName('MASTER').AddField('EXTRA').Comment:='Extra';
  Generate;
  AssertOrder(['CREATE SEQUENCE SEQ_NEW','ADD FIELD MASTER.EXTRA','CREATE VIEW V_NEW']);
  AssertSQL('COMMENT SEQUENCE SEQ_NEW New sequence');
  AssertSQL('COMMENT COLUMN MASTER.EXTRA Extra');
  AssertSQL('COMMENT VIEW V_NEW New view');
  AssertTrue('Comments come after the objects',IndexOfSQL('COMMENT VIEW V_NEW New view')>IndexOfSQL('CREATE VIEW V_NEW'));
end;


procedure TTestDDMigrate.TestCommentOnly;

begin
  FDesired.Tables.TableByName('MASTER').Comment:='Masters';
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Comment:='Name';
  FDesired.Views.ViewByName('V_MASTER').Comment:='View';
  FCurrent.Domains.DomainByName('D_CODE').Comment:='Old';
  Generate;
  AssertEquals('Only comments',
               'COMMENT DOMAIN D_CODE | COMMENT TABLE MASTER Masters | COMMENT COLUMN MASTER.NAME Name | COMMENT VIEW V_MASTER View',
               SQLText);
  AssertNoSkipped;
end;


procedure TTestDDMigrate.TestChangedSequenceSkipped;

begin
  FDesired.Sequences.SequenceByName('SEQ_ID').Increment:=5;
  FDesired.Domains.DomainByName('D_CODE').Size:=20;
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otSequenceDef,'SEQ_ID',srNotSupported,'Increment');
  AssertSkipped(otDomainDef,'D_CODE',srNotSupported,'Size');
end;


procedure TTestDDMigrate.TestGenerateFromDictionaries;

var
  lDiffer: TDDDiffer;
  lSQL: TStringList;

begin
  FDesired.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=10;
  FDesired.Views.AddView('V_NEW');
  Generate;
  AssertNotNull('Differences kept',FGenerator.Differences);
  AssertEquals('Two differences',2,FGenerator.Differences.Count);
  AssertSame('Skipped change refers to a kept difference',FGenerator.Differences[0],FGenerator.Skipped[0].Difference);
  lDiffer:=TDDDiffer.Create;
  lSQL:=TStringList.Create;
  try
    lDiffer.CompareDictionaries(FDesired,FCurrent);
    FGenerator.Generate(lDiffer.Differences,lSQL);
    AssertEquals('Generate gives the same statements',FSQL.Text,lSQL.Text);
  finally
    lSQL.Free;
    lDiffer.Free;
  end;
end;


procedure TTestDDMigrate.TestNoDomains;

begin
  FEngine.NoDomains:=True;
  FDesired.Domains.AddDomain('D_NEW').FieldType:=ftInteger;
  FCurrent.Domains.AddDomain('D_OLD').FieldType:=ftInteger;
  Generate;
  AssertEquals('No statements: '+SQLText,0,FSQL.Count);
  AssertSkipped(otDomainDef,'D_NEW',srNotSupported,'domains');
  AssertSkipped(otDomainDef,'D_OLD',srNotSupported,'domains');
end;


{ TTestDDMigrateLive }

function TTestDDMigrateLive.Connector: TSQLDBConnector;

begin
  Result:=DBConnector as TSQLDBConnector;
end;


// Remove the tables of other tests sharing the database: names that do not start with dd_.
procedure RemoveForeignTables(aDD: TFPDataDictionary);

var
  lIndex: Integer;

begin
  for lIndex:=aDD.Tables.Count-1 downto 0 do
    if not SameText(Copy(aDD.Tables[lIndex].TableName,1,3),'dd_') then
      aDD.Tables[lIndex].Free;
end;


procedure TTestDDMigrateLive.TestPostgreSQLMigration;

const
  NeededCapabilities = [ecImport,ecForeignKeys,ecChecks,ecUniques,ecViews,ecTriggers,ecProcedures,ecSequences,ecDomains];

var
  lEngine: TSQLDBPostGreSQLDDEngine;
  lSQLEngine: TFPDDSQLEngine;
  lGenerator: TDDMigrationGenerator;
  lDesired, lActual: TFPDataDictionary;
  lSQL, lSkipped: TStringList;
  lComparer: TDDDictionaryComparer;
  lTable: TDDTableDef;
  lIndex: Integer;

begin
  if SQLServerType<>ssPostgreSQL then
    Ignore('The live migration test runs on PostgreSQL only');
  if not (NeededCapabilities<=TSQLDBPostGreSQLDDEngine.EngineCapabilities) then
    Ignore('The PostgreSQL datadict engine cannot import foreign keys, constraints, views, routines, sequences and domains yet');
  with Connector do
    begin
    LoadDDFixture(Connection,Transaction,SQLServerType);
    lEngine:=TSQLDBPostGreSQLDDEngine.Create(nil);
    lDesired:=TFPDataDictionary.Create;
    lActual:=TFPDataDictionary.Create;
    lSQL:=TStringList.Create;
    lSkipped:=TStringList.Create;
    lSQLEngine:=nil;
    lGenerator:=nil;
    lComparer:=TDDDictionaryComparer.Create;
    try
      lEngine.AttachConnection(Connection,Transaction);
      lEngine.ImportDatadict(lDesired,DefaultImportOptions,False);
      lEngine.ImportDatadict(lActual,DefaultImportOptions,False);
      lTable:=lDesired.Tables.AddTable('dd_mig_new');
      lTable.SchemaName:='public';
      with lTable.Fields.AddField('id') do
        begin
        FieldType:=ftInteger;
        Required:=True;
        end;
      with lTable.Fields.AddField('label') do
        begin
        FieldType:=ftString;
        Size:=30;
        end;
      with lTable.Indexes.AddIndex('pk_dd_mig_new') do
        begin
        Fields:='id';
        Options:=[ixPrimary];
        ConstraintName:='pk_dd_mig_new';
        end;
      lTable.PrimaryKeyConstraintName:='pk_dd_mig_new';
      with lDesired.Tables.TableByName('dd_customer') do
        begin
        with AddField('dd_mig_extra') do
          begin
          FieldType:=ftString;
          Size:=20;
          end;
        Fields.FieldByName('email').Size:=250;
        Indexes.AddIndex('idx_dd_mig_extra').Fields:='dd_mig_extra';
        end;
      lSQLEngine:=lEngine.CreateSQLEngine;
      lGenerator:=TDDMigrationGenerator.Create(lSQLEngine);
      lGenerator.GenerateFromDictionaries(lDesired,lActual,lSQL);
      lGenerator.Skipped.ToStrings(lSkipped);
      AssertEquals('No skipped changes: '+lSkipped.Text,0,lGenerator.Skipped.Count);
      AssertTrue('Migration has statements',lSQL.Count>0);
      if not Transaction.Active then
        Transaction.StartTransaction;
      for lIndex:=0 to lSQL.Count-1 do
        Connection.ExecuteDirect(lSQL[lIndex],Transaction);
      Transaction.Commit;
      lActual.Clear;
      lEngine.ImportDatadict(lActual,DefaultImportOptions,False);
      RemoveForeignTables(lDesired);
      RemoveForeignTables(lActual);
      lComparer.AddImportIgnores(SQLServerType);
      AssertDictionariesEqual('Database after the migration',lDesired,lActual,lComparer);
    finally
      if Transaction.Active then
        Transaction.Rollback;
      lComparer.Free;
      lGenerator.Free;
      lSQLEngine.Free;
      lSkipped.Free;
      lSQL.Free;
      lActual.Free;
      lDesired.Free;
      lEngine.Free;
      Transaction.StartTransaction;
      Connection.ExecuteDirect('DROP TABLE IF EXISTS dd_mig_new',Transaction);
      Transaction.Commit;
      DropDDFixture(Connection,Transaction,SQLServerType);
    end;
    end;
end;


initialization
  RegisterTest('DataDict', TTestDDMigrate);
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDMigrateLive);
end.
