{ Tests for TRegistry key paths, TRegIniFile and TRegistryIniFile on the registry and the XML registry }
unit RegTestIniFile;

{$mode objfpc}{$H+}
{$WARN symbol_deprecated off}
{$WARN symbol_platform off}
{$WARN implicit_string_cast_loss off}

interface

uses
  fpcunit, testregistry, Classes, SysUtils, registry;

type

  { TTestRegIniFile }

  TTestRegIniFile = class(TTestCase)
  private
    procedure ClearReg;
    procedure WriteValues;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // OpenKey with relative and absolute paths, CurrentPath and CloseKey.
    procedure TestRegistryOpenKey;
    // TRegIniFile reads, writes and lists values in sections below its key.
    procedure TestRegIniFileSections;
    // TRegIniFile accepts a leading backslash in its key name.
    procedure TestRegIniFileLeadingBackslash;
    // TRegIniFile writes to a key that does not exist yet.
    procedure TestRegIniFileNewKey;
    // TRegistryIniFile reads and writes values in sections and erases sections.
    procedure TestRegistryIniFileSections;
    // TRegistryIniFile accepts a section given as a full path.
    procedure TestRegistryIniFileFullPath;
    // DeleteKey removes the test key with all its subkeys.
    procedure TestDeleteKeyRemovesSubkeys;
  end;

implementation

const
  STestRegPath = 'Software\FPC-RegTest';

// s with all slashes replaced by backslashes
function NormPath(const s: string): string;

begin
  Result:=StringReplace(s, '/', '\', [rfReplaceAll]);
end;


procedure TTestRegIniFile.ClearReg;

begin
  with TRegistry.Create do
    try
      DeleteKey(STestRegPath);
    finally
      Free;
    end;
end;


procedure TTestRegIniFile.WriteValues;

var
  lReg: TRegistry;

begin
  lReg:=TRegistry.Create;
  try
    AssertTrue('Open test key', lReg.OpenKey(STestRegPath, True));
    lReg.WriteString('Item1', '1');
    lReg.WriteString('Item4', '4');
    AssertTrue('Open subkey 1', lReg.OpenKey('\'+STestRegPath+'\1', True));
    lReg.WriteString('Item2', '2');
    AssertTrue('Open subkey 2\3\4', lReg.OpenKey('\'+STestRegPath+'\2\3\4', True));
    lReg.WriteString('Item5', '5');
    AssertTrue('Open subkey 2\3\4\5', lReg.OpenKey('\'+STestRegPath+'\2\3\4\5', True));
    lReg.WriteString('Item6', '6');
  finally
    lReg.Free;
  end;
end;


procedure TTestRegIniFile.SetUp;

begin
  ClearReg;
end;


procedure TTestRegIniFile.TearDown;

begin
  ClearReg;
end;


procedure TTestRegIniFile.TestRegistryOpenKey;

var
  lReg: TRegistry;

begin
  lReg:=TRegistry.Create;
  try
    AssertFalse('Test key exists after ClearReg', lReg.KeyExists(STestRegPath));
    AssertFalse('Open missing test key without creating it', lReg.OpenKey(STestRegPath, False));
    AssertTrue('Create test key', lReg.OpenKey(STestRegPath, True));
    AssertEquals('CurrentPath after creating test key', STestRegPath, NormPath(lReg.CurrentPath));
    lReg.WriteString('Item1', '1');
    AssertTrue('Create subkey with absolute path', lReg.OpenKey('\'+STestRegPath+'\1', True));
    lReg.WriteString('Item2', '2');
    AssertEquals('CurrentPath after absolute OpenKey', STestRegPath+'\1', NormPath(lReg.CurrentPath));
    lReg.CloseKey;
    AssertEquals('CurrentPath after CloseKey', '', NormPath(lReg.CurrentPath));
    AssertFalse('Test key path nested in itself', lReg.KeyExists(STestRegPath+'\'+STestRegPath));
  finally
    lReg.Free;
  end;
end;


procedure TTestRegIniFile.TestRegIniFileSections;

var
  lIni: TRegIniFile;
  lList: TStringList;

begin
  WriteValues;
  lIni:=TRegIniFile.Create(STestRegPath);
  try
    AssertEquals('Item1 in the key', '1', lIni.ReadString('', 'Item1', ''));
    AssertEquals('Item2 in section 1', '2', lIni.ReadString('1', 'Item2', ''));
    AssertEquals('CurrentPath after reading a section', STestRegPath, NormPath(lIni.CurrentPath));
    AssertEquals('Item1 in the key after reading a section', '1', lIni.ReadString('', 'Item1', ''));
    AssertTrue('Item1 exists', lIni.ValueExists('Item1'));
    lIni.WriteInteger('1', 'Item3', 3);
    lList:=TStringList.Create;
    try
      lIni.ReadSectionValues('1', lList);
      AssertEquals('Number of values in section 1', 2, lList.Count);
      AssertEquals('Item2 in section values', '2', lList.Values['Item2']);
      AssertEquals('Item3 in section values', '3', lList.Values['Item3']);
    finally
      lList.Free;
    end;
    lIni.WriteInteger('', 'Item40', 40);
    lIni.WriteInteger('', 'Item41', 41);
    lIni.WriteInteger('', 'Item42', 42);
    AssertTrue('WriteInteger stores a string', lIni.GetDataType('Item40')=rdString);
    AssertEquals('Item41 read as string', '41', lIni.ReadString('', 'Item41', ''));
    AssertEquals('Item42 read as string', '42', lIni.ReadString('', 'Item42', ''));
  finally
    lIni.Free;
  end;
end;


procedure TTestRegIniFile.TestRegIniFileLeadingBackslash;

var
  lIni: TRegIniFile;

begin
  WriteValues;
  lIni:=TRegIniFile.Create('\'+STestRegPath);
  try
    AssertEquals('Item1 through a key name with a leading backslash', '1', lIni.ReadString('', 'Item1', ''));
  finally
    lIni.Free;
  end;
end;


procedure TTestRegIniFile.TestRegIniFileNewKey;

var
  lIni: TRegIniFile;

begin
  lIni:=TRegIniFile.Create(STestRegPath+'\2\3\4');
  try
    AssertEquals('FileName equals CurrentPath', lIni.FileName, NormPath(lIni.CurrentPath));
    AssertTrue('CurrentKey is set', lIni.CurrentKey<>0);
    lIni.WriteInteger('', 'Item5', 5);
    lIni.WriteInteger('5', 'Item6', 6);
    AssertEquals('Item5 in the key', 5, lIni.ReadInteger('', 'Item5', 0));
    AssertEquals('Item6 in section 5', 6, lIni.ReadInteger('5', 'Item6', 0));
  finally
    lIni.Free;
  end;
end;


procedure TTestRegIniFile.TestRegistryIniFileSections;

var
  lIni: TRegistryIniFile;

begin
  WriteValues;
  lIni:=TRegistryIniFile.Create(STestRegPath);
  try
    AssertEquals('Item1 in the key', '1', lIni.ReadString('', 'Item1', ''));
    AssertTrue('Backslash is not a section name', lIni.ReadString('\', 'Item1', '')<>'1');
    AssertEquals('Item2 in section 1', '2', lIni.ReadString('1', 'Item2', ''));
    AssertEquals('Item2 in section 1 with a trailing backslash', '2', lIni.ReadString('1\', 'Item2', ''));
    AssertEquals('Item1 in the key after reading a section', '1', lIni.ReadString('', 'Item1', ''));
    AssertTrue('Item4 exists in the key', lIni.ValueExists('', 'Item4'));
    AssertTrue('Item2 exists in section 1', lIni.ValueExists('1', 'Item2'));
    AssertEquals('Item6 in section 2\3\4\5', 6, lIni.ReadInteger('2\3\4\5', 'Item6', 0));
    AssertEquals('Item5 in section 2\3\4', 5, lIni.ReadInteger('2\3\4', 'Item5', 0));
    lIni.EraseSection('2');
    AssertFalse('Section 2\3 exists after erasing section 2', lIni.SectionExists('2\3'));
    AssertFalse('Item5 exists after erasing section 2', lIni.ValueExists('2\3\4', 'Item5'));
    lIni.WriteString('2\3\4', 'Item10', '10');
    AssertEquals('Item10 written to an erased section', 10, lIni.ReadInteger('2\3\4', 'Item10', 0));
  finally
    lIni.Free;
  end;
end;


procedure TTestRegIniFile.TestRegistryIniFileFullPath;

var
  lIni: TRegistryIniFile;

begin
  WriteValues;
  lIni:=TRegistryIniFile.Create(STestRegPath);
  try
    lIni.WriteString('2\3\4', 'Item10', '10');
    AssertTrue('Section with the full path of the key exists', lIni.SectionExists('\'+STestRegPath));
    AssertTrue('A leading backslash makes the section absolute', lIni.ReadInteger('\2\3\4', 'Item10', 0)<>10);
    AssertEquals('Item10 through the full path', 10, lIni.ReadInteger('\'+STestRegPath+'\2\3\4', 'Item10', 0));
  finally
    lIni.Free;
  end;
end;


procedure TTestRegIniFile.TestDeleteKeyRemovesSubkeys;

var
  lReg: TRegistry;

begin
  WriteValues;
  ClearReg;
  lReg:=TRegistry.Create;
  try
    AssertFalse('Test key exists', lReg.KeyExists(STestRegPath));
    AssertFalse('Open deleted test key', lReg.OpenKey(STestRegPath, False));
    AssertFalse('Open deleted subkey 2', lReg.OpenKey(STestRegPath+'\2', False));
  finally
    lReg.Free;
  end;
end;


initialization
  RegisterTest(TTestRegIniFile);
end.
