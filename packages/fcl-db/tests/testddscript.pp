{
    Data dictionary script builder tests: create and drop order, view sorting,
    terminators and SET TERM, and a live ANSI script run on PostgreSQL.
    See the file COPYING.FPC, included in this distribution, for details about the copyright.
 **********************************************************************}
unit testddscript;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, db, sqldb, fpcunit, testregistry, toolsunit, sqldbtoolsunit, fpdatadict, fpddscript,
  testddutils;

type

  { TTestSetTermEngine }

  // ANSI engine that needs SET TERM around procedural statements.
  TTestSetTermEngine = class(TFPDDSQLEngine)
  protected
    function GetNeedsSetTerm : Boolean; override;
  end;

  { TTestTableExtraEngine }

  // SET TERM engine that adds a DDL and a procedural statement after every table.
  TTestTableExtraEngine = class(TTestSetTermEngine)
  public
    procedure CreateTableExtraSQLStrings(ATable : TDDTableDef; ADDL, AProcedural : TStrings); override;
  end;

  { TTestDDScript }

  TTestDDScript = class(TTestCase)
  private
    FDD : TFPDataDictionary;
    FEngine : TFPDDSQLEngine;
    FBuilder : TDDScriptBuilder;
    FList : TStringList;
    procedure BuildSample;
    function IndexOfStart(const AStart : String) : Integer;
    procedure AssertBefore(const AFirst, ASecond : String);
    procedure DoTranslate(Sender : TObject; AObject : TDDObjectDef; const ASourceDialect : String;
      var ASQL : String; var AHandled : Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSourceRefersTo;
    procedure TestCreateOrder;
    procedure TestViewOnView;
    procedure TestViewCycle;
    procedure TestDropOrder;
    procedure TestOptions;
    procedure TestConstraintIndexSkipped;
    procedure TestIdentitySequenceSkipped;
    procedure TestSequenceValues;
    procedure TestTableExtraStatements;
    procedure TestTerminators;
    procedure TestEngineTerminatorOption;
    procedure TestSetTerm;
    procedure TestSetTermDrop;
    procedure TestForeignDialectSource;
    procedure TestTranslateSourceEvent;
    procedure TestGrantsSameDialectOnly;
    procedure TestStatementObjects;
    procedure TestReferenceScripts;
    procedure TestNoDictionary;
  end;

  { TTestDDScriptLive }

  TTestDDScriptLive = class(TTestCase)
  published
    procedure TestANSIScriptOnPostgreSQL;
  end;

implementation

{ TTestSetTermEngine }

function TTestSetTermEngine.GetNeedsSetTerm: Boolean;

begin
  Result:=True;
end;


procedure TTestTableExtraEngine.CreateTableExtraSQLStrings(ATable: TDDTableDef; ADDL, AProcedural: TStrings);

begin
  ADDL.Add('CREATE SEQUENCE '+ATable.TableName+'_seq');
  AProcedural.Add('CREATE TRIGGER '+ATable.TableName+'_bi'+LineEnding+'BEGIN END');
end;


{ TTestDDScript }

procedure TTestDDScript.SetUp;

begin
  FDD:=TFPDataDictionary.Create;
  FEngine:=TFPDDSQLEngine.Create;
  FBuilder:=TDDScriptBuilder.Create(nil);
  FBuilder.Dictionary:=FDD;
  FBuilder.Engine:=FEngine;
  FList:=TStringList.Create;
end;


procedure TTestDDScript.TearDown;

begin
  FreeAndNil(FList);
  FreeAndNil(FBuilder);
  FreeAndNil(FEngine);
  FreeAndNil(FDD);
end;


procedure TTestDDScript.BuildSample;

var
  lTD : TDDTableDef;
  lFD : TDDFieldDef;

begin
  FDD.Schemas.AddSchema('sales');
  with FDD.Domains.AddDomain('d_amount') do
    begin
    FieldType:=ftBCD;
    Size:=2;
    Precision:=15;
    end;
  with FDD.UserTypes.AddUserType('t_status') do
    Values.CommaText:='new,paid';
  FDD.Sequences.AddSequence('seq_order').StartValue:=100;
  FDD.Exceptions.AddException('e_stock');
  // Detail table before its master table.
  lTD:=FDD.Tables.AddTable('order_line');
  lTD.SchemaName:='sales';
  lFD:=lTD.AddField('order_id');
  lFD.FieldType:=ftInteger;
  lFD.Required:=True;
  with lTD.ForeignKeys.AddForeignKey('fk_line_order') do
    begin
    KeyFields:='order_id';
    ReferencesTable:='orders';
    ReferencedFields:='id';
    end;
  lTD:=FDD.Tables.AddTable('orders');
  lTD.Comment:='Orders';
  lFD:=lTD.AddField('id');
  lFD.FieldType:=ftInteger;
  lFD.Required:=True;
  lFD:=lTD.AddField('status');
  lFD.FieldType:=ftString;
  lFD.DBTypeName:='t_status';
  lFD:=lTD.AddField('total');
  lFD.DomainName:='d_amount';
  with lTD.Indexes.AddIndex('pk_orders') do
    begin
    Fields:='id';
    Options:=[ixPrimary];
    end;
  lTD.Indexes.AddIndex('ix_orders_status').Fields:='status';
  lTD.UniqueConstraints.AddUniqueConstraint('uq_orders_status').Fields:='status;id';
  lTD.CheckConstraints.AddCheckConstraint('ck_orders_id').Expression:='id > 0';
  FDD.Views.AddView('v_top').Source:='SELECT * FROM v_base WHERE id > 10';
  FDD.Views.AddView('v_base').Source:='SELECT id FROM orders';
  with FDD.Procedures.AddProcedure('p_close') do
    Body:='BEGIN END';
  with FDD.Triggers.AddTrigger('tr_orders','orders') do
    begin
    Events:=[teInsert];
    Body:='BEGIN END';
    end;
  FDD.Roles.AddRole('reader');
  FDD.Grants.AddGrant(otTable,'orders','reader').Privileges:=[gpSelect];
end;


function TTestDDScript.IndexOfStart(const AStart : String) : Integer;

begin
  Result:=0;
  while (Result<FList.Count) and (Pos(AStart,FList[Result])<>1) do
    Inc(Result);
  if Result>=FList.Count then
    Result:=-1;
end;


procedure TTestDDScript.AssertBefore(const AFirst, ASecond : String);

var
  lFirst, lSecond : Integer;

begin
  lFirst:=IndexOfStart(AFirst);
  lSecond:=IndexOfStart(ASecond);
  AssertTrue('Statement present: '+AFirst+LineEnding+FList.Text,lFirst<>-1);
  AssertTrue('Statement present: '+ASecond+LineEnding+FList.Text,lSecond<>-1);
  AssertTrue('"'+AFirst+'" comes before "'+ASecond+'"'+LineEnding+FList.Text,lFirst<lSecond);
end;


procedure TTestDDScript.DoTranslate(Sender: TObject; AObject: TDDObjectDef; const ASourceDialect: String;
  var ASQL: String; var AHandled: Boolean);

begin
  if AObject is TDDProcedureDef then
    begin
    ASQL:='CREATE PROCEDURE translated_from_'+ASourceDialect;
    AHandled:=True;
    end;
end;


procedure TTestDDScript.TestSourceRefersTo;

begin
  AssertTrue('Plain reference',DDSourceRefersTo('SELECT * FROM v_base','v_base'));
  AssertTrue('Case insensitive',DDSourceRefersTo('select * from V_BASE b','v_base'));
  AssertTrue('Qualified reference',DDSourceRefersTo('SELECT * FROM sales.v_base','v_base'));
  AssertTrue('Quoted reference',DDSourceRefersTo('SELECT * FROM "v_base"','v_base'));
  AssertFalse('Longer identifier',DDSourceRefersTo('SELECT * FROM v_base2','v_base'));
  AssertFalse('Identifier with prefix',DDSourceRefersTo('SELECT * FROM xv_base','v_base'));
  AssertTrue('Second occurrence counts',DDSourceRefersTo('SELECT v_base2 FROM v_base','v_base'));
end;


procedure TTestDDScript.TestCreateOrder;

begin
  BuildSample;
  FBuilder.CreateStatements(FList);
  AssertEquals('First statement','CREATE SCHEMA sales',FList[0]);
  AssertBefore('CREATE SCHEMA','CREATE DOMAIN d_amount');
  AssertBefore('CREATE DOMAIN d_amount','CREATE DOMAIN t_status');
  AssertBefore('CREATE DOMAIN t_status','CREATE SEQUENCE');
  AssertBefore('CREATE SEQUENCE','CREATE TABLE sales.order_line');
  AssertBefore('CREATE TABLE sales.order_line','CREATE TABLE orders');
  AssertBefore('CREATE TABLE orders','ALTER TABLE orders ADD CONSTRAINT uq_orders_status UNIQUE');
  AssertBefore('ALTER TABLE orders ADD CONSTRAINT uq_orders_status UNIQUE','ALTER TABLE orders ADD CONSTRAINT ck_orders_id CHECK');
  AssertBefore('ALTER TABLE orders ADD CONSTRAINT ck_orders_id CHECK','CREATE INDEX ix_orders_status');
  AssertBefore('CREATE INDEX ix_orders_status','ALTER TABLE sales.order_line ADD CONSTRAINT fk_line_order');
  AssertBefore('ALTER TABLE sales.order_line ADD CONSTRAINT fk_line_order','CREATE VIEW v_base');
  AssertBefore('CREATE VIEW v_base','CREATE VIEW v_top');
  AssertBefore('CREATE VIEW v_top','CREATE PROCEDURE p_close');
  AssertBefore('CREATE PROCEDURE p_close','CREATE TRIGGER tr_orders');
  AssertBefore('CREATE TRIGGER tr_orders','COMMENT ON TABLE orders');
  AssertBefore('COMMENT ON TABLE orders','CREATE ROLE reader');
  AssertBefore('CREATE ROLE reader','GRANT SELECT ON orders TO reader');
  AssertEquals('Primary key index is not created separately',-1,IndexOfStart('CREATE INDEX pk_orders'));
  AssertEquals('ANSI exception statement left out',-1,IndexOfStart('CREATE EXCEPTION'));
  AssertEquals('Last statement','GRANT SELECT ON orders TO reader',FList[FList.Count-1]);
  AssertEquals('Statement count',17,FList.Count);
end;


procedure TTestDDScript.TestViewOnView;

var
  lList : TFPList;

begin
  FDD.Views.AddView('v_c').Source:='SELECT * FROM v_b JOIN sales.v_a ON 1=1';
  FDD.Views.AddView('v_b').Source:='SELECT * FROM v_a';
  FDD.Views.AddView('v_a').Source:='SELECT * FROM v_ab';
  FDD.Views.AddView('v_ab').Source:='SELECT 1 AS x';
  lList:=TFPList.Create;
  try
    FBuilder.SortViews(lList);
    AssertEquals('All views sorted',4,lList.Count);
    AssertEquals('First view','v_ab',TDDViewDef(lList[0]).ViewName);
    AssertEquals('Second view','v_a',TDDViewDef(lList[1]).ViewName);
    AssertEquals('Third view','v_b',TDDViewDef(lList[2]).ViewName);
    AssertEquals('Fourth view','v_c',TDDViewDef(lList[3]).ViewName);
  finally
    lList.Free;
  end;
  FBuilder.Options:=[soViews];
  FBuilder.CreateStatements(FList);
  AssertEquals('Views in dependency order in the script','CREATE VIEW v_ab AS'+LineEnding+'SELECT 1 AS x',FList[0]);
  AssertBefore('CREATE VIEW v_b','CREATE VIEW v_c');
end;


procedure TTestDDScript.TestViewCycle;

var
  lList : TFPList;

begin
  FDD.Views.AddView('v1').Source:='SELECT * FROM v2';
  FDD.Views.AddView('v2').Source:='SELECT * FROM v1';
  lList:=TFPList.Create;
  try
    FBuilder.SortViews(lList);
    AssertEquals('Cyclic views are each emitted once',2,lList.Count);
    AssertTrue('Distinct views',lList[0]<>lList[1]);
  finally
    lList.Free;
  end;
end;


procedure TTestDDScript.TestDropOrder;

begin
  BuildSample;
  FBuilder.DropStatements(FList);
  AssertEquals('First drop statement revokes the grant','REVOKE SELECT ON orders FROM reader',FList[0]);
  AssertBefore('REVOKE','DROP ROLE reader');
  AssertBefore('DROP ROLE reader','DROP TRIGGER tr_orders');
  AssertBefore('DROP TRIGGER tr_orders','DROP PROCEDURE p_close');
  AssertBefore('DROP PROCEDURE p_close','DROP VIEW v_top');
  AssertBefore('DROP VIEW v_top','DROP VIEW v_base');
  AssertBefore('DROP VIEW v_base','ALTER TABLE sales.order_line DROP CONSTRAINT fk_line_order');
  AssertBefore('ALTER TABLE sales.order_line DROP CONSTRAINT fk_line_order','DROP TABLE orders');
  AssertBefore('DROP TABLE orders','DROP TABLE sales.order_line');
  AssertBefore('DROP TABLE sales.order_line','DROP SEQUENCE seq_order');
  AssertBefore('DROP SEQUENCE seq_order','DROP DOMAIN t_status');
  AssertBefore('DROP DOMAIN t_status','DROP DOMAIN d_amount');
  AssertBefore('DROP DOMAIN d_amount','DROP SCHEMA sales');
  AssertEquals('Last drop statement','DROP SCHEMA sales',FList[FList.Count-1]);
  AssertEquals('No index drops: indexes go with their tables',-1,IndexOfStart('DROP INDEX'));
  AssertEquals('Drop statement count',13,FList.Count);
end;


procedure TTestDDScript.TestOptions;

begin
  BuildSample;
  FBuilder.Options:=[soTables];
  FBuilder.CreateStatements(FList);
  AssertEquals('Only tables',2,FList.Count);
  AssertEquals('First table','CREATE TABLE sales.order_line',Copy(FList[0],1,29));
  FBuilder.Options:=[soTables,soForeignKeys];
  FBuilder.DropStatements(FList);
  AssertEquals('Foreign keys and tables dropped',3,FList.Count);
  FBuilder.Options:=DefaultScriptOptions-[soComments,soGrants,soRoles];
  FBuilder.CreateStatements(FList);
  AssertEquals('No comments',-1,IndexOfStart('COMMENT'));
  AssertEquals('No grants',-1,IndexOfStart('GRANT'));
  AssertEquals('No roles',-1,IndexOfStart('CREATE ROLE'));
end;


procedure TTestDDScript.TestConstraintIndexSkipped;

var
  lTD : TDDTableDef;

begin
  lTD:=FDD.Tables.AddTable('t');
  lTD.AddField('a').FieldType:=ftInteger;
  lTD.UniqueConstraints.AddUniqueConstraint('uq_t_a').Fields:='a';
  with lTD.Indexes.AddIndex('uq_t_a') do
    begin
    Fields:='a';
    Options:=[ixUnique];
    ConstraintName:='uq_t_a';
    end;
  FBuilder.CreateStatements(FList);
  AssertEquals('Constraint index is created by its constraint',-1,IndexOfStart('CREATE UNIQUE INDEX'));
  FBuilder.Options:=[soTables,soIndexes];
  FBuilder.CreateStatements(FList);
  AssertEquals('Without constraints the index is created',1,IndexOfStart('CREATE UNIQUE INDEX uq_t_a'));
end;


procedure TTestDDScript.TestIdentitySequenceSkipped;

var
  lFD : TDDFieldDef;

begin
  lFD:=FDD.Tables.AddTable('t').AddField('id');
  lFD.FieldType:=ftInteger;
  lFD.IdentityKind:=ikAlways;
  with FDD.Sequences.AddSequence('t_id_seq') do
    begin
    OwnedByTable:='t';
    OwnedByField:='id';
    end;
  with FDD.Sequences.AddSequence('serial_seq') do
    begin
    OwnedByTable:='t';
    OwnedByField:='other';
    end;
  FBuilder.CreateStatements(FList);
  AssertEquals('Identity sequence left out',-1,IndexOfStart('CREATE SEQUENCE t_id_seq'));
  AssertTrue('Serial sequence created',IndexOfStart('CREATE SEQUENCE serial_seq')<>-1);
end;


procedure TTestDDScript.TestSequenceValues;

begin
  with FDD.Sequences.AddSequence('s') do
    begin
    StartValue:=1;
    CurrentValue:=42;
    end;
  FDD.Sequences.AddSequence('unused').StartValue:=10;
  FBuilder.CreateStatements(FList);
  AssertEquals('No restart by default',-1,IndexOfStart('ALTER SEQUENCE'));
  FBuilder.Options:=FBuilder.Options+[soSequenceValues];
  FBuilder.CreateStatements(FList);
  AssertEquals('Restart value last, from the current value','ALTER SEQUENCE s RESTART WITH 42',FList[FList.Count-1]);
  AssertEquals('No restart without a current value',-1,IndexOfStart('ALTER SEQUENCE unused'));
end;


procedure TTestDDScript.TestTableExtraStatements;

var
  lEngine : TTestTableExtraEngine;
  lScript : TStringList;

begin
  FDD.Tables.AddTable('t').AddField('a').FieldType:=ftInteger;
  FDD.Tables.AddTable('u').AddField('b').FieldType:=ftInteger;
  lEngine:=TTestTableExtraEngine.Create;
  lScript:=TStringList.Create;
  try
    FBuilder.Engine:=lEngine;
    FBuilder.CreateStatements(FList);
    AssertEquals('Table, its DDL and its procedural statement, per table',6,FList.Count);
    AssertEquals('Extra DDL after its table','CREATE SEQUENCE t_seq',FList[1]);
    AssertEquals('Procedural statement after the DDL','CREATE TRIGGER t_bi'+LineEnding+'BEGIN END',FList[2]);
    AssertEquals('Next table after the extra statements','CREATE SEQUENCE u_seq',FList[4]);
    FBuilder.CreateScript(lScript);
    AssertEquals('Procedural statements in SET TERM blocks',
      'CREATE TABLE t ('+LineEnding+
      '  a INT'+LineEnding+
      ');'+LineEnding+
      'CREATE SEQUENCE t_seq;'+LineEnding+
      'SET TERM ^ ;'+LineEnding+
      'CREATE TRIGGER t_bi'+LineEnding+
      'BEGIN END^'+LineEnding+
      'SET TERM ; ^'+LineEnding+
      'CREATE TABLE u ('+LineEnding+
      '  b INT'+LineEnding+
      ');'+LineEnding+
      'CREATE SEQUENCE u_seq;'+LineEnding+
      'SET TERM ^ ;'+LineEnding+
      'CREATE TRIGGER u_bi'+LineEnding+
      'BEGIN END^'+LineEnding+
      'SET TERM ; ^'+LineEnding,lScript.Text);
  finally
    FBuilder.Engine:=FEngine;
    lScript.Free;
    lEngine.Free;
  end;
end;


procedure TTestDDScript.TestTerminators;

var
  lScript : TStringList;

begin
  FDD.Tables.AddTable('t').AddField('a').FieldType:=ftInteger;
  FDD.Sequences.AddSequence('s');
  with FDD.Procedures.AddProcedure('p') do
    Body:='BEGIN END;';
  lScript:=TStringList.Create;
  try
    FBuilder.CreateStatements(FList);
    AssertEquals('Statements have no terminator','CREATE SEQUENCE s',FList[0]);
    FBuilder.CreateScript(lScript);
    AssertEquals('Script',
      'CREATE SEQUENCE s;'+LineEnding+
      'CREATE TABLE t ('+LineEnding+
      '  a INT'+LineEnding+
      ');'+LineEnding+
      'CREATE PROCEDURE p ()'+LineEnding+
      'BEGIN END;'+LineEnding,
      lScript.Text);
  finally
    lScript.Free;
  end;
end;


procedure TTestDDScript.TestEngineTerminatorOption;

begin
  FDD.Tables.AddTable('t').AddField('a').FieldType:=ftInteger;
  FEngine.Options:=FEngine.Options+[eoAddTerminator];
  FBuilder.CreateStatements(FList);
  AssertEquals('No terminator in the statement','CREATE TABLE t ('+LineEnding+'  a INT'+LineEnding+')',FList[0]);
  AssertTrue('Engine options restored',eoAddTerminator in FEngine.Options);
end;


procedure TTestDDScript.TestSetTerm;

var
  lEngine : TTestSetTermEngine;
  lScript : TStringList;

begin
  FDD.Tables.AddTable('t').AddField('a').FieldType:=ftInteger;
  with FDD.Procedures.AddProcedure('p1') do
    Body:='BEGIN END';
  with FDD.Procedures.AddProcedure('p2') do
    Body:='BEGIN END';
  with FDD.Triggers.AddTrigger('tr','t') do
    begin
    Events:=[teInsert];
    Body:='BEGIN END';
    end;
  FDD.Roles.AddRole('r');
  lEngine:=TTestSetTermEngine.Create;
  lScript:=TStringList.Create;
  try
    FBuilder.Engine:=lEngine;
    FBuilder.CreateScript(lScript);
    AssertEquals('Script with one SET TERM block',
      'CREATE TABLE t ('+LineEnding+
      '  a INT'+LineEnding+
      ');'+LineEnding+
      'SET TERM ^ ;'+LineEnding+
      'CREATE PROCEDURE p1 ()'+LineEnding+
      'BEGIN END^'+LineEnding+
      'CREATE PROCEDURE p2 ()'+LineEnding+
      'BEGIN END^'+LineEnding+
      'CREATE TRIGGER tr BEFORE INSERT ON t FOR EACH ROW'+LineEnding+
      'BEGIN END^'+LineEnding+
      'SET TERM ; ^'+LineEnding+
      'CREATE ROLE r;'+LineEnding,
      lScript.Text);
    FBuilder.SetTermTerminator:='!!';
    FBuilder.Options:=[soProcedures];
    FBuilder.CreateScript(lScript);
    AssertEquals('Custom terminator, block closed at the end',
      'SET TERM !! ;'+LineEnding+
      'CREATE PROCEDURE p1 ()'+LineEnding+
      'BEGIN END!!'+LineEnding+
      'CREATE PROCEDURE p2 ()'+LineEnding+
      'BEGIN END!!'+LineEnding+
      'SET TERM ; !!'+LineEnding,
      lScript.Text);
    FBuilder.CreateStatements(FList);
    AssertEquals('No SET TERM in the statement list',2,FList.Count);
  finally
    FBuilder.Engine:=FEngine;
    lScript.Free;
    lEngine.Free;
  end;
end;


procedure TTestDDScript.TestSetTermDrop;

var
  lEngine : TTestSetTermEngine;
  lScript : TStringList;

begin
  FDD.Procedures.AddProcedure('p');
  lEngine:=TTestSetTermEngine.Create;
  lScript:=TStringList.Create;
  try
    FBuilder.Engine:=lEngine;
    FBuilder.DropScript(lScript);
    AssertEquals('Drop statements need no SET TERM','DROP PROCEDURE p;'+LineEnding,lScript.Text);
  finally
    FBuilder.Engine:=FEngine;
    lScript.Free;
    lEngine.Free;
  end;
end;


procedure TTestDDScript.TestForeignDialectSource;

var
  lScript : TStringList;

begin
  FDD.SourceDialect:='Firebird';
  with FDD.Procedures.AddProcedure('p') do
    Body:='BEGIN /* x */ END';
  with FDD.Views.AddView('v') do
    Source:='SELECT 1 FROM RDB$DATABASE';
  lScript:=TStringList.Create;
  try
    FBuilder.CreateStatements(FList);
    AssertEquals('Untranslated procedure is no statement, the view is',1,FList.Count);
    AssertEquals('View emitted verbatim','CREATE VIEW v AS'+LineEnding+'SELECT 1 FROM RDB$DATABASE',FList[0]);
    FBuilder.CreateScript(lScript);
    AssertTrue('Warning in the script: '+lScript.Text,
      Pos('/* WARNING: procedure p is written in dialect Firebird and was not translated to ANSI.',lScript.Text)>0);
    AssertTrue('Nested comment end neutralised: '+lScript.Text,Pos('/* x * / END',lScript.Text)>0);
    AssertEquals('Comment block ends the script','*/',lScript[lScript.Count-1]);
  finally
    lScript.Free;
  end;
end;


procedure TTestDDScript.TestTranslateSourceEvent;

begin
  with FDD.Procedures.AddProcedure('p') do
    begin
    SourceDialect:='PostgreSQL';
    Body:='BEGIN END';
    end;
  FBuilder.OnTranslateSource:=@DoTranslate;
  FBuilder.CreateStatements(FList);
  AssertEquals('Translated statement','CREATE PROCEDURE translated_from_PostgreSQL',FList[0]);
end;


procedure TTestDDScript.TestGrantsSameDialectOnly;

begin
  FDD.Grants.AddGrant(otTable,'t','r').Privileges:=[gpSelect];
  FDD.SourceDialect:='PostgreSQL';
  FBuilder.CreateStatements(FList);
  AssertEquals('Grants of another dialect left out',0,FList.Count);
  FDD.SourceDialect:='ANSI';
  FBuilder.CreateStatements(FList);
  AssertEquals('Grants of the same dialect','GRANT SELECT ON t TO r',FList[0]);
end;


procedure TTestDDScript.TestStatementObjects;

var
  lTD : TDDTableDef;

begin
  lTD:=FDD.Tables.AddTable('t');
  lTD.AddField('a').FieldType:=ftInteger;
  FBuilder.CreateStatements(FList);
  AssertSame('Statement source object',lTD,FList.Objects[0]);
  AssertEquals('Statements collection',1,FBuilder.Statements.Count);
  AssertTrue('DDL kind',FBuilder.Statements[0].Kind=skDDL);
end;


procedure TTestDDScript.TestReferenceScripts;

const
  ServerTypes : array[0..6] of TSQLServerType =
    (ssUnknown, ssFirebird, ssPostgreSQL, ssSQLite, ssMySQL, ssMSSQL, ssOracle);

var
  lST : TSQLServerType;
  lScript : TStringList;

begin
  lScript:=TStringList.Create;
  try
    for lST in ServerTypes do
      begin
      BuildDDReference(FDD,lST);
      FBuilder.CreateScript(lScript);
      AssertTrue('Create script of the reference',lScript.Count>20);
      AssertTrue('Views on views sorted',
        Pos('CREATE VIEW dd_v_order_total',lScript.Text)<Pos('CREATE VIEW dd_v_customer_total',lScript.Text));
      FBuilder.DropScript(lScript);
      AssertTrue('Drop script of the reference',lScript.Count>5);
      end;
  finally
    lScript.Free;
  end;
end;


procedure TTestDDScript.TestNoDictionary;

var
  lRaised : Boolean;

begin
  FBuilder.Dictionary:=nil;
  lRaised:=False;
  try
    FBuilder.CreateStatements(FList);
  except
    on E : EDataDict do
      lRaised:=True;
  end;
  AssertTrue('Missing dictionary raises',lRaised);
end;


{ TTestDDScriptLive }

procedure TTestDDScriptLive.TestANSIScriptOnPostgreSQL;

var
  lDD : TFPDataDictionary;
  lEngine : TFPDDSQLEngine;
  lBuilder : TDDScriptBuilder;
  lScratch : TDDScratchDatabase;
  lList : TStringList;
  lQuery : TSQLQuery;
  I, J : Integer;
  lTD : TDDTableDef;

begin
  if SQLServerType<>ssPostgreSQL then
    Ignore('The ANSI script smoke test runs on PostgreSQL only');
  lDD:=TFPDataDictionary.Create;
  lEngine:=TFPDDSQLEngine.Create;
  lBuilder:=TDDScriptBuilder.Create(nil);
  lList:=TStringList.Create;
  lScratch:=TDDScratchDatabase.Create((DBConnector as TSQLDBConnector).Connection,ssPostgreSQL);
  try
    BuildDDReference(lDD,ssPostgreSQL);
    for I:=0 to lDD.Tables.Count-1 do
      begin
      lTD:=lDD.Tables[I];
      // BLOB, CLOB and an unquoted COLLATE C are not valid PostgreSQL: leave out those fields and collations.
      for J:=lTD.Fields.Count-1 downto 0 do
        if lTD.Fields[J].FieldType in [ftBlob,ftMemo] then
          lTD.Fields[J].Free
        else
          lTD.Fields[J].Collation:='';
      end;
    lBuilder.Dictionary:=lDD;
    lBuilder.Engine:=lEngine;
    // Routines and triggers of the reference have no PostgreSQL body; roles are global in PostgreSQL.
    lBuilder.Options:=DefaultScriptOptions-[soProcedures,soTriggers,soRoles,soGrants];
    lBuilder.CreateStatements(lList);
    lScratch.CreateScratch;
    lScratch.Transaction.StartTransaction;
    for I:=0 to lList.Count-1 do
      try
        lScratch.Connection.ExecuteDirect(lList[I],lScratch.Transaction);
      except
        on E : Exception do
          Fail('Statement '+IntToStr(I)+' failed: '+E.Message+LineEnding+lList[I]);
      end;
    lScratch.Transaction.Commit;
    lQuery:=TSQLQuery.Create(nil);
    try
      lQuery.DataBase:=lScratch.Connection;
      lQuery.Transaction:=lScratch.Transaction;
      lQuery.SQL.Text:='SELECT COUNT(*) FROM dd_v_customer_total';
      lQuery.Open;
      AssertEquals('View on view is queryable and empty',0,lQuery.Fields[0].AsInteger);
      lQuery.Close;
      lQuery.SQL.Text:='SELECT COUNT(*) FROM dd_extra.dd_audit_log';
      lQuery.Open;
      AssertEquals('Table in the second schema exists',0,lQuery.Fields[0].AsInteger);
      lQuery.Close;
    finally
      lQuery.Free;
    end;
    if lScratch.Transaction.Active then
      lScratch.Transaction.Commit;
    lBuilder.DropStatements(lList);
    lScratch.Transaction.StartTransaction;
    for I:=0 to lList.Count-1 do
      try
        lScratch.Connection.ExecuteDirect(lList[I],lScratch.Transaction);
      except
        on E : Exception do
          Fail('Drop statement '+IntToStr(I)+' failed: '+E.Message+LineEnding+lList[I]);
      end;
    lScratch.Transaction.Commit;
  finally
    lScratch.Free;
    lList.Free;
    lBuilder.Free;
    lEngine.Free;
    lDD.Free;
  end;
end;


initialization
  RegisterTest('DataDict',TTestDDScript);
  if UpperCase(dbconnectorname)='SQL' then
    RegisterTest('DataDict',TTestDDScriptLive);
end.
