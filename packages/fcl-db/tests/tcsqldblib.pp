{ Tests for TSQLDBLibraryLoader of unit sqldblib }
unit tcsqldblib;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, sqldblib;

type

  { TTestLoaderRoot }

  // A form with one library loader, read from text.
  TTestLoaderRoot = class(TComponent)
  public
    // Creates the root, in the designer if aDesigning is True.
    constructor CreateRoot(aDesigning: Boolean);
  end;

  { TTestSQLDBLibraryLoader }

  TTestSQLDBLibraryLoader = class(TTestCase)
  private
    FRoot: TTestLoaderRoot;
    // Reads a form with an enabled loader of the test connection type.
    procedure ReadForm(aDesigning: Boolean);
    // Changes the library name of the loader of the form.
    procedure ChangeLibraryName;
    // Enables a loader of the test connection type whose load function fails.
    procedure EnableFailingLoader;
    // The loader of the form.
    function Loader: TSQLDBLibraryLoader;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAProgramLoadsTheLibrary;
    procedure TestTheDesignerDoesNotLoadTheLibrary;
    procedure TestTheDesignerCanChangeTheLibraryName;
    procedure TestDisablingInTheDesignerDoesNotUnload;
    procedure TestEnablingInTheDesignerLoads;
    procedure TestDisablingUnloadsOnce;
    procedure TestChangingTheLibraryNameWhileLoadedRaises;
    procedure TestAFailedLoadIsNotUnloaded;
  end;

implementation

type

  { TTestLoaderDef }

  // A connection type whose load and unload functions count their calls.
  TTestLoaderDef = class(TConnectionDef)
    class function TypeName: String; override;
    class function DefaultLibraryName: String; override;
    class function LoadFunction: TLibraryLoadFunction; override;
    class function UnLoadFunction: TLibraryUnLoadFunction; override;
  end;

const
  cTypeName = 'TestLibraryLoader';
  cLibraryName = 'test_library_loader_probe';
  cForm =
    'object Root: TTestLoaderRoot'#10+
    '  object Loader: TSQLDBLibraryLoader'#10+
    '    ConnectionType = '''+cTypeName+''''#10+
    '    LibraryName = '''+cLibraryName+''''#10+
    '    Enabled = True'#10+
    '  end'#10+
    'end'#10;

var
  LoadCount, UnloadCount: Integer;
  LoadedName: AnsiString;
  FailLoad: Boolean;

// Counts a load of aName; raises if FailLoad is set.
function TestLoad(const aName: AnsiString): Integer;

begin
  if FailLoad then
    raise EInOutError.CreateFmt('Cannot load %s',[aName]);
  Inc(LoadCount);
  LoadedName:=aName;
  Result:=LoadCount;
end;


// Counts an unload.
procedure TestUnload;

begin
  Inc(UnloadCount);
end;


class function TTestLoaderDef.TypeName: String;

begin
  Result:=cTypeName;
end;


class function TTestLoaderDef.DefaultLibraryName: String;

begin
  Result:=cLibraryName;
end;


class function TTestLoaderDef.LoadFunction: TLibraryLoadFunction;

begin
  Result:=@TestLoad;
end;


class function TTestLoaderDef.UnLoadFunction: TLibraryUnLoadFunction;

begin
  Result:=@TestUnload;
end;


constructor TTestLoaderRoot.CreateRoot(aDesigning: Boolean);

begin
  inherited Create(nil);
  if aDesigning then
    SetDesigning(True,True);
end;


procedure TTestSQLDBLibraryLoader.SetUp;

begin
  inherited SetUp;
  LoadCount:=0;
  UnloadCount:=0;
  LoadedName:='';
  FailLoad:=False;
  RegisterConnection(TTestLoaderDef);
end;


procedure TTestSQLDBLibraryLoader.TearDown;

begin
  FreeAndNil(FRoot);
  UnRegisterConnection(TTestLoaderDef);
  inherited TearDown;
end;


procedure TTestSQLDBLibraryLoader.ReadForm(aDesigning: Boolean);

var
  lText, lBinary: TMemoryStream;
  lForm: AnsiString;

begin
  lForm:=cForm;
  FRoot:=TTestLoaderRoot.CreateRoot(aDesigning);
  lText:=TMemoryStream.Create;
  lBinary:=TMemoryStream.Create;
  try
    lText.WriteBuffer(lForm[1],Length(lForm));
    lText.Position:=0;
    ObjectTextToBinary(lText,lBinary);
    lBinary.Position:=0;
    lBinary.ReadComponent(FRoot);
  finally
    lBinary.Free;
    lText.Free;
  end;
end;


procedure TTestSQLDBLibraryLoader.ChangeLibraryName;

begin
  Loader.LibraryName:='another_library';
end;


procedure TTestSQLDBLibraryLoader.EnableFailingLoader;

begin
  FailLoad:=True;
  Loader.Enabled:=True;
end;


function TTestSQLDBLibraryLoader.Loader: TSQLDBLibraryLoader;

begin
  Result:=FRoot.FindComponent('Loader') as TSQLDBLibraryLoader;
end;


procedure TTestSQLDBLibraryLoader.TestAProgramLoadsTheLibrary;

begin
  ReadForm(False);
  AssertEquals('A program loads the library of an enabled loader',1,LoadCount);
  AssertEquals('The library name of the form is loaded',cLibraryName,LoadedName);
  AssertTrue('The loader is enabled',Loader.Enabled);
end;


procedure TTestSQLDBLibraryLoader.TestTheDesignerDoesNotLoadTheLibrary;

begin
  ReadForm(True);
  AssertEquals('The designer does not load the library',0,LoadCount);
  AssertTrue('The designer keeps the stored Enabled',Loader.Enabled);
end;


procedure TTestSQLDBLibraryLoader.TestTheDesignerCanChangeTheLibraryName;

begin
  ReadForm(True);
  ChangeLibraryName;
  AssertEquals('The library name changed in the designer','another_library',Loader.LibraryName);
end;


procedure TTestSQLDBLibraryLoader.TestDisablingInTheDesignerDoesNotUnload;

begin
  ReadForm(True);
  Loader.Enabled:=False;
  AssertEquals('Disabling a loader that loaded nothing does not unload',0,UnloadCount);
  AssertFalse('The loader is disabled',Loader.Enabled);
end;


procedure TTestSQLDBLibraryLoader.TestEnablingInTheDesignerLoads;

begin
  ReadForm(True);
  Loader.Enabled:=False;
  Loader.Enabled:=True;
  AssertEquals('Enabling the loader in the designer loads the library',1,LoadCount);
end;


procedure TTestSQLDBLibraryLoader.TestDisablingUnloadsOnce;

begin
  ReadForm(False);
  Loader.Enabled:=False;
  AssertEquals('Disabling a loaded loader unloads the library',1,UnloadCount);
  Loader.UnloadLibrary;
  AssertEquals('A second unload does not unload again',1,UnloadCount);
end;


procedure TTestSQLDBLibraryLoader.TestChangingTheLibraryNameWhileLoadedRaises;

begin
  ReadForm(False);
  AssertException('Changing the library name of a loaded loader raises',EDatabaseError,@ChangeLibraryName);
end;


procedure TTestSQLDBLibraryLoader.TestAFailedLoadIsNotUnloaded;

begin
  ReadForm(True);
  Loader.Enabled:=False;
  AssertException('A failing load function raises',EInOutError,@EnableFailingLoader);
  Loader.UnloadLibrary;
  AssertEquals('A failed load is not unloaded',0,UnloadCount);
end;


initialization
  RegisterClasses([TTestLoaderRoot,TSQLDBLibraryLoader]);
  RegisterTest(TTestSQLDBLibraryLoader);
end.
