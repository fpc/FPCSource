program dbtestframework_gui;

{$mode objfpc}{$H+}

// Note that this Lazarus project by default re-compiles all DB units! This eases
// developing, but requires some attention from the developer.
// It could very well be that after compiling this project, you have to manually clean
// the .ppu files before you can build fcl-db in the regular way. (Using fpmake)

// If you want to use the default installed db units, use the
// Default_no_local_ppus build mode which clears the search path in the compiler
// options.

uses
  {$ifdef unix}clocale,{$endif}
  Interfaces, Forms,
  // GUI:
  StdCtrls {to extend GuiTestRunner},
  DBGuiTestRunner, inieditor,
  // Generic DB test framework units
  ToolsUnit,
  // Connectors for different database types
  sqldbtoolsunit,
  dbftoolsunit,
  bufdatasettoolsunit,
  memdstoolsunit,
  SdfDSToolsUnit,
{$IFDEF TEST_SQLITE3DS}
  Sqlite3DSToolsUnit,
  TestSpecificTSqlite3Dataset,
{$ENDIF}
  // DB unittest
  TestBasics,
  TestSqlTimSt,
  TestLocalDatasets,
  TestDBBasics,
  TestFieldTypes,
  TestDatasources,
  TestBufDatasetStreams,
  TestSQLDB,
  TestSpecificTSQLite3Connection,
  TestSpecificTBufDataset,
  TestNestedDataSet,
  TestSpecificTDBF,
  TestSpecificTMemDataset,
  tcsdfdata,
  tccsvdataset,
  TestDBExport,
  testdddiff,
  testddutils,
  testddmodel,
  testddsqlgen,
  testddscript,
  testddjson,
  jsonparser,
  testddsqlite,
  testddmigrate,
  testddfb,
  testddpq,
  testddmssql,
  testddoracle,
  testddmysql,
  testddtranslate,
  testddcrossengine;

{$R *.res}

begin
  Application.Title:='DBTestFramework';
  Application.Initialize;
  Application.CreateForm(TDBGuiTestRunnerForm, DBGuiTestRunnerForm);
  Application.Run;
end.

