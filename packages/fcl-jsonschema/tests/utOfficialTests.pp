{
    This file is part of the Free Component Library

    Testsuite to load schema from official testsuite
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit utOfficialTests;


{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson.schema.testutils;

Type

  { TSchemaFileTest }

  TSchemaFileTest = class(TAssert)
  Private
    FIgnores: Boolean;
    FTestDef: TTestDef;
  protected
    function GetTestName: string; override;
    function GetTestSuiteName: string; override;
    function GetEnableIgnores: boolean; override;
    procedure SetEnableIgnores(Value: boolean); override;
    procedure SetTestSuiteName(const aName: string); override;
    procedure TestSchema; virtual; abstract;
  Public
    constructor Create(aTestDef : TTestDef);
    function CountTestCases: integer; override;
    procedure Run(AResult: TTestResult); override;
    property TestDef : TTestDef Read FTestDef;
  end;

  TSchemaReaderFileTest = class(TSchemaFileTest)
    procedure TestSchema; override;
  end;

  TSchemaLoaderFileTest = class(TSchemaFileTest)
    procedure TestSchema; override;
  end;


  // Validate one instance of a test case.
  TSchemaValidatorFileTest = class(TSchemaFileTest)
  Private
    FIndex : Integer;
  protected
    function GetTestName: string; override;
    procedure TestSchema; override;
  Public
    constructor Create(aTestDef : TTestDef; aIndex : Integer); reintroduce;
  end;

  { TSchemaFileTests }

  TSchemaFileTests = class(TTestSuite)
  private
    FList : TTestDefs;
  Protected
    procedure FindTestFiles(const aDir : String; aFiles : TStrings);
    procedure AddAllTests(const aDir : string);
    procedure DoAddTestDef(aTest : TTestDef); virtual; abstract;
  Public
    Constructor Create(const aTestDir : String); reintroduce;
    destructor destroy; override;
  end;

  { TSchemaFileReaderTests }

  TSchemaFileReaderTests = class(TSchemaFileTests)
  protected
    procedure DoAddTestDef(aTest : TTestDef); override;
  end;

  { TSchemaFileLoaderTests }

  TSchemaFileLoaderTests = class(TSchemaFileTests)
  protected
    procedure DoAddTestDef(aTest : TTestDef); override;
  end;

  { TSchemaFileValidatorTests }

  TSchemaFileValidatorTests = class(TSchemaFileTests)
  protected
    procedure DoAddTestDef(aTest : TTestDef); override;
  end;


Procedure RegisterTestFiles(const aDir : String);

implementation

uses contnrs, fpjson, jsonparser, fpjson.schema.loader, fpjson.schema.reader, fpjson.schema.schema, fpjson.schema.validator;

procedure RegisterTestFiles(const aDir: String);
begin
  RegisterTest('Reader JSONSchema testsuite',TSchemaFileReaderTests.Create(aDir));
  RegisterTest('Loader JSONSchema testsuite',TSchemaFileLoaderTests.Create(aDir));
  RegisterTest('Validator JSONSchema testsuite',TSchemaFileValidatorTests.Create(aDir));
end;

{ TSchemaFileTest }

function TSchemaFileTest.CountTestCases: integer;
begin
  Result:=1;
end;

function TSchemaFileTest.GetTestName: string;
begin
  Result:=ChangeFileExt(ExtractFileName(FTestDef.FileName),'')+' : '+FTestDef.Description;
end;

function TSchemaFileTest.GetTestSuiteName: string;
begin
  Result:='';
end;

function TSchemaFileTest.GetEnableIgnores: boolean;
begin
  Result:=FIgnores;
end;

procedure TSchemaFileTest.SetEnableIgnores(Value: boolean);
begin
  FIgnores:=Value
end;

procedure TSchemaFileTest.SetTestSuiteName(const aName: string);
begin
  // Do nothing
end;

Procedure DoRun(aTest: TTest; aResult: TTestResult);

begin
  TSchemaFileTest(aTest).TestSchema;
end;

procedure TSchemaFileTest.Run(AResult: TTestResult);
begin
  aResult.StartTest(Self);
  AResult.RunProtected(Self,@DoRun);
  aResult.EndTest(Self);
end;

constructor TSchemaFileTest.Create(aTestDef: TTestDef);
begin
  FTestDef:=aTestDef;
end;

{ TSchemaFileTests }


procedure TSchemaFileTests.FindTestFiles(const aDir: String; aFiles: TStrings);

var
  Info : TSearchRec;
  D : String;

begin
  D:=IncludeTrailingPathDelimiter(aDir);
  if FindFirst(D+'*.json',faNormal,Info)=0 then
    try
      Repeat
        aFiles.Add(D+Info.Name);
      until FindNext(Info)<>0;
    finally
      FindClose(Info);
    end;
end;

procedure TSchemaReaderFileTest.TestSchema;

var
  S : TJSONSchema;
  Reader : TJsonSchemaReader;

begin
  Reader:=Nil;
  S:=TJSONSchema.Create;
  try
    Reader:=TJSONSChemaReader.Create(Nil);
    Reader.ReadFromString(S,TestDef.Schema.AsJSON);
  finally
    S.Free;
    Reader.Free;
  end;
end;

procedure TSchemaLoaderFileTest.TestSchema;

var
  S : TJSONSchema;
  Loader : TJsonSchemaLoader;

begin
  Loader:=Nil;
  S:=TJSONSchema.Create;
  try
    Loader:=TJSONSChemaLoader.Create(Nil);
    Loader.ReadFromJSON(S,TestDef.Schema);
  finally
    S.Free;
    Loader.Free;
  end;
end;

// The testsuite keeps one folder per draft, and most schemas in it do not say which.
function DefaultSchemaOf(const aFileName : String) : String;

var
  Dir : String;

begin
  Dir:=ExtractFileName(ExtractFileDir(aFileName));
  case Dir of
    'draft4','draft6','draft7' : Result:='http://json-schema.org/draft-07/schema#';
    'draft2019-09' : Result:='https://json-schema.org/draft/2019-09/schema';
  else
    Result:='';
  end;
end;

type
  // Serves the suite's "remotes" folder, which the tests address as http://localhost:1234/
  TRemoteSchemas = class
    Folder : String;
    Loaded : TFPObjectList;
    constructor Create(const aTestFile : String);
    destructor Destroy; override;
    procedure Resolve(Sender : TObject; const aRef : String; var aSchema : TJSONSchema);
  end;

constructor TRemoteSchemas.Create(const aTestFile: String);
begin
  // <suite>/tests/<draft>/<file>.json
  Folder:=ExtractFilePath(ExcludeTrailingPathDelimiter(ExtractFilePath(ExcludeTrailingPathDelimiter(ExtractFilePath(aTestFile)))))+'remotes'+PathDelim;
  Loaded:=TFPObjectList.Create(True);
end;

destructor TRemoteSchemas.Destroy;
begin
  FreeAndNil(Loaded);
  inherited Destroy;
end;

procedure TRemoteSchemas.Resolve(Sender: TObject; const aRef: String; var aSchema: TJSONSchema);

const
  Base = 'http://localhost:1234/';

var
  FileName : String;
  Stream : TFileStream;
  Data : TJSONData;
  Loader : TJsonSchemaLoader;
  Schema : TJSONSchema;

begin
  if (Pos(Base,aRef)<>1) or (Pos('#',aRef)>0) then
    exit;
  FileName:=Folder+SetDirSeparators(Copy(aRef,Length(Base)+1,Length(aRef)));
  if not FileExists(FileName) then
    exit;
  Data:=Nil;
  Loader:=Nil;
  Stream:=TFileStream.Create(FileName,fmOpenRead or fmShareDenyWrite);
  try
    Data:=GetJSON(Stream);
    Loader:=TJsonSchemaLoader.Create(Nil);
    Schema:=TJSONSchema.Create;
    Loaded.Add(Schema);
    Loader.ReadFromJSON(Schema,Data);
    aSchema:=Schema;
  finally
    Loader.Free;
    Data.Free;
    Stream.Free;
  end;
end;

procedure TSchemaValidatorFileTest.TestSchema;

var
  S : TJSONSchema;
  Loader : TJsonSchemaLoader;
  Validator : TJSONSchemaValidator;
  Instance : TJSONObject;
  Remotes : TRemoteSchemas;

begin
  Loader:=Nil;
  Validator:=Nil;
  Remotes:=Nil;
  S:=TJSONSchema.Create;
  try
    Loader:=TJSONSChemaLoader.Create(Nil);
    Loader.ReadFromJSON(S,TestDef.Schema);
    Validator:=TJSONSchemaValidator.Create(Nil);
    Validator.DefaultSchema:=DefaultSchemaOf(TestDef.FileName);
    Remotes:=TRemoteSchemas.Create(TestDef.FileName);
    Validator.OnResolveSchemaURI:=@Remotes.Resolve;
    Instance:=TestDef.Tests.Objects[FIndex];
    AssertEquals('Valid',Instance.Booleans['valid'],Validator.ValidateJSON(Instance.Elements['data'],S));
  finally
    Remotes.Free;
    Validator.Free;
    Loader.Free;
    S.Free;
  end;
end;

constructor TSchemaValidatorFileTest.Create(aTestDef: TTestDef; aIndex: Integer);
begin
  Inherited Create(aTestDef);
  FIndex:=aIndex;
end;

function TSchemaValidatorFileTest.GetTestName: string;
begin
  Result:=Inherited GetTestName+' : '+TestDef.Tests.Objects[FIndex].Get('description','');
end;

procedure TSchemaFileValidatorTests.DoAddTestDef(aTest: TTestDef);

var
  I : Integer;

begin
  if Assigned(aTest.Tests) then
    For I:=0 to aTest.Tests.Count-1 do
      AddTest(TSchemaValidatorFileTest.Create(aTest,I));
end;

procedure TSchemaFileTests.AddAllTests(const aDir: string);
Var
  aFile : String;
  aFiles : TStrings;
  i : integer;

begin
  if aDir='' then
    Ignore('No test dir specified');
  aFiles:=TStringList.Create;
  try
    FindTestFiles(aDir,aFiles);
    FList.Clear;
    for aFile in aFiles do
      ExtractTestsFromFile(aFile,FList);
    For I:=0 to FList.Count-1 do
      DoAddTestDef(FList[I]);

  finally
    aFiles.Free;
  end;
end;

constructor TSchemaFileTests.Create(const aTestDir: String);
begin
  Inherited Create();
  FList:=TTestDefs.Create(True);
  AddAllTests(aTestDir);
end;

destructor TSchemaFileTests.destroy;
begin
  FreeAndNil(FList);
  inherited destroy;
end;

{ TSchemaFileReaderTests }

procedure TSchemaFileReaderTests.DoAddTestDef(aTest: TTestDef);
begin
  AddTest(TSchemaReaderFileTest.Create(aTest));
end;

{ TSchemaFileLoaderTests }

procedure TSchemaFileLoaderTests.DoAddTestDef(aTest: TTestDef);
begin
  AddTest(TSchemaLoaderFileTest.Create(aTest));
end;

end.

