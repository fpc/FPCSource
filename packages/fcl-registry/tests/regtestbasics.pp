unit RegTestBasics;

{$IFDEF FPC}
  {$mode objfpc}{$H+}
{$ENDIF}

interface

uses
  fpcunit, testutils, testregistry, testdecorator, Classes, SysUtils;

type

  { TTestBasics }

  TTestBasics = class(TTestCase)
  private
    procedure DeleteUserXmlFile;
  protected
  published
    procedure TestSimpleWinRegistry;
    procedure TestDoubleWrite;
    procedure bug16395;
    procedure TestStringList;
    Procedure TestInt64;
    Procedure TestDeleteSubkey;
    procedure TestInvalidRegType;
    // Creates and frees a TRegIniFile with the default constructor.
    procedure TestRegIniFileCreate;
    // Writes a string to a section below the current key of a TRegIniFile.
    procedure TestRegIniFileWriteBelowCurrentKey;
{$ifndef windows}
    procedure TestCreateDirFailed;
{$endif}
  end;

implementation

uses
  registry;

type
  TReadProc = procedure(aReg: TRegistry; const aName: UnicodeString);

var
  InvalidTypeMessage: String;


// ReadInteger aName, discarding the value
procedure ReadAsInteger(aReg: TRegistry; const aName: UnicodeString);

begin
  aReg.ReadInteger(aName);
end;


// ReadInt64 aName, discarding the value
procedure ReadAsInt64(aReg: TRegistry; const aName: UnicodeString);

begin
  aReg.ReadInt64(aName);
end;


// ReadString aName, discarding the value
procedure ReadAsString(aReg: TRegistry; const aName: UnicodeString);

begin
  aReg.ReadString(aName);
end;


// ReadStringArray aName, discarding the value
procedure ReadAsStringArray(aReg: TRegistry; const aName: UnicodeString);

begin
  aReg.ReadStringArray(aName);
end;


// Call aRead and return the message of the ERegistryException it raises, '' if it raises none
function InvalidTypeError(aRead: TReadProc; aReg: TRegistry; const aName: UnicodeString): String;

begin
  Result:='';
  try
    aRead(aReg,aName);
  except
    on E: ERegistryException do
      Result:=E.Message;
  end;
end;

{$ifndef windows}
const
  BlockedAppName = 'fpc-regtest-blocked';

var
  CreateDirFailedRaised: Boolean;
  CreateDirFailedMessage: String;


// Application name whose config directory is blocked by a regular file
function GetBlockedAppName: String;

begin
  Result:=BlockedAppName;
end;


// Create a TRegistry and record whether it raised ERegistryException
procedure TryCreateRegistry;

begin
  CreateDirFailedRaised:=False;
  CreateDirFailedMessage:='';
  try
    TRegistry.Create.Free;
  except
    on E: ERegistryException do
      begin
      CreateDirFailedRaised:=True;
      CreateDirFailedMessage:=E.Message;
      end;
  end;
end;
{$endif}

{ TTestBasics }

procedure TTestBasics.DeleteUserXmlFile;
{$ifndef windows}
var
  fn: string;
{$endif}
begin
{$ifdef windows}
  with TRegistry.Create do
    try
      DeleteKey('FirstNode');
    finally
      Free;
    end;
{$else}
  FN:=includetrailingpathdelimiter(GetAppConfigDir(False))+'reg.xml';
  if FileExists(FN) then
    AssertTrue(DeleteFile(FN));
{$endif}
end;

procedure TTestBasics.TestSimpleWinRegistry;
var
  Registry : TRegistry;
begin
  Registry := TRegistry.Create(KEY_READ);
  Registry.RootKey:=HKEY_LOCAL_MACHINE;

  // use a hopefully non existing key
  AssertFalse(Registry.KeyExists('FPC1234'));
{$ifdef windows}
  AssertTrue(Registry.KeyExists('SOFTWARE'));
{$endif}

  Registry.Free;
end;

procedure TTestBasics.TestDoubleWrite;
begin
  DeleteUserXmlFile;
  with TRegistry.Create do
    try
      OpenKey('FirstNode', true);
      WriteString('LAYOUT', '');
      CloseKey;
    finally
      Free;
    end;
  with TRegistry.Create do
    try
      OpenKey('FirstNode', true);
      WriteString('LAYOUT', '');
      CloseKey;
    finally
      Free;
    end;
  DeleteUserXmlFile;
end;

procedure TTestBasics.bug16395;
var
  r: TRegistry;
  s,t: string;
begin
  DeleteUserXmlFile;

  r := TRegistry.Create;
  try
    r.RootKey := HKEY_CURRENT_USER;
    r.OpenKey('FirstNode', true);
    r.WriteString('string1', '');
    r.CloseKey;
  finally
    r.Free;
  end;

  // verify that empty value can be changed to non-empty one
  r := TRegistry.Create;
  try
    r.RootKey := HKEY_CURRENT_USER;
    r.OpenKey('FirstNode',false);
    s := r.ReadString('string1');
    AssertEquals('Failed to read back an empty string', '', s);
    r.WriteString('string1', 'string_value_1');
    r.CloseKey;
  finally
    r.Free;
  end;

  // verify that non-empty value can be changed to empty one
  r := TRegistry.Create;
  try
    r.RootKey := HKEY_CURRENT_USER;
    r.OpenKey('FirstNode',false);
    s := r.ReadString('string1');
    AssertEquals('Failed changing empty string value to non-empty one', 'string_value_1',s);

    r.WriteString('string1', '');
    r.CloseKey;
  finally
    r.Free;
  end;

  r := TRegistry.Create;
  try
    r.RootKey := HKEY_CURRENT_USER;
    r.OpenKey('FirstNode',false);
    s := r.ReadString('string1');
    AssertEquals('Failed changing non-empty string value to empty one', '', s);
    r.CloseKey;
  finally
    r.Free;
  end;

  r := TRegistry.Create;
  try
    r.RootKey := HKEY_CURRENT_USER;
    r.OpenKey('LongNode',true);
    t:=StringOfChar('*',4000);
    r.WriteString('LongString',T);
    s := r.ReadString('LongString');
    AssertEquals('Writing long string works OK', t, s);
    r.CloseKey;
  finally
    r.Free;
  end;

  DeleteUserXmlFile;
end;

Procedure TTestBasics.TestStringList;

Var
  SL : TStringList;
  I : Integer;

begin
  SL:=TStringList.Create;
  try
    With TRegistry.Create do
      try
        RootKey:=HKEY_CURRENT_USER;
        OpenKey('Software/Test',True);
        For I:=0 to 10 do
          SL.Add(IntToStr(I));
        WriteStringList('me',SL);
        SL.Clear;
        ReadStringList('me',SL);
        For I:=0 to 10 do
          AssertEquals('String '+IntToStr(i),IntToStr(I),SL[I]);
      finally
        Free;
      end;
  finally
    SL.Free;
  end;
end;


procedure TTestBasics.TestInt64;



Var
  Def,I64 : Int64;

begin
  def:=MaxInt*1024;
  With TRegistry.Create do
    try
      RootKey:=HKEY_CURRENT_USER;
      OpenKey('Software/Test',True);
      WriteInt64('you',Def);
      I64:=ReadInt64('you');
      AssertEquals('Value written and read',Def,I64);
    finally
      Free;
    end;
end;

procedure TTestBasics.TestDeleteSubKey;

const
  BugID = 'Bug35132';
  Base = 'Software\' + BugID;
  One = 'One';
  OneFull = Base + '\' + One;
  Two = 'Two';
  TwoFull = OneFull + '\' + Two;


procedure CleanUp(AssertionFailed: Boolean);
var
  R: TRegistry;
  B: Boolean;
begin
  R := TRegistry.Create(KEY_ALL_ACCESS);
  try
  R.RootKey := HKEY_CURRENT_USER;
  if R.KeyExists(TwoFull) then
  begin
    B := R. DeleteKey(TwoFull);
    if B then B := R.DeleteKey(OneFull);
    if B then B := R.DeleteKey(Base);
    AssertTrue('cleanup OK',B);
  end;
  finally
    R.Free;
  end;
end;

var
  R: TRegistry;
  B: Boolean;
begin
  R := TRegistry.Create(KEY_ALL_ACCESS);
  try
    R.RootKey := HKEY_CURRENT_USER;

    B := R.OpenKey(Base, True);
    AssertTrue(format('OpenKey(''%s'') failed.',[Base]),B);

    B := R.OpenKey('One',True);
    AssertTrue(format('OpenKey(''%s'') failed.',[OneFull]),B);

    B := R.OpenKey('Two',True);
    AssertTrue(format('OpenKey(''%s'') failed.',[TwoFull]),B);

    R.CloseKey;

    B := R.KeyExists(TwoFull);
    AssertTrue(format('KeyExists(''%s'') failed.',[TwoFull]),B);

    R.CloseKey;
    B := R.OpenKey(Base,False);
    AssertTrue(format('OpenKey(''%s'') failed.',[Base]),B);

    B := R.DeleteKey('One');
    AssertTrue(format('DeleteKey(''%s'') should have succeeded, but it failed.',[OneFull]),B);
  finally
    R.Free;
    CleanUp(ExceptObject <> nil);
  end;
end;

procedure TTestBasics.TestInvalidRegType;

var
  lReg: TRegistry;
  lBin: LongWord;

begin
  lReg:=TRegistry.Create;
  try
    lReg.RootKey:=HKEY_CURRENT_USER;
    AssertTrue('Open test key',lReg.OpenKey('Software/TestInvalidType',True));
    lBin:=$01020304;
    lReg.WriteBinaryData('Bin',lBin,SizeOf(lBin));
    lReg.WriteInteger('Int',42);
    AssertEquals('ReadInteger of a 4-byte binary value',Format(SInvalidRegType,['Bin']),InvalidTypeError(@ReadAsInteger,lReg,'Bin'));
    AssertEquals('ReadInt64 of an integer value',Format(SInvalidRegType,['Int']),InvalidTypeError(@ReadAsInt64,lReg,'Int'));
    AssertEquals('ReadString of an integer value',Format(SInvalidRegType,['Int']),InvalidTypeError(@ReadAsString,lReg,'Int'));
    AssertEquals('ReadStringArray of an integer value',Format(SInvalidRegType,['Int']),InvalidTypeError(@ReadAsStringArray,lReg,'Int'));
    AssertEquals('ReadInteger of an integer value raises nothing','',InvalidTypeError(@ReadAsInteger,lReg,'Int'));
    lReg.CloseKey;
    lReg.DeleteKey('Software/TestInvalidType');
  finally
    lReg.Free;
  end;
end;


procedure TTestBasics.TestRegIniFileCreate;

var
  lRegIni: TRegIniFile;

begin
  lRegIni:=TRegIniFile.Create;
  try
    AssertNotNull('Created',lRegIni);
  finally
    lRegIni.Free;
  end;
end;


const
  cIniTest = 'Software\FreePascalRegIniTest';
  cIniTestRegIni = cIniTest + '\RegIni';
  cIniTestStrings = cIniTestRegIni + '\FPCTESTString';
  cIniWrongStrings = 'Software\FPCTESTString';


// aPath with every / replaced by \
function BackslashPath(const aPath: UnicodeString): String;

begin
  Result:=StringReplace(String(aPath),'/','\',[rfReplaceAll]);
end;


// Delete the keys written by TestRegIniFileWriteBelowCurrentKey
procedure DeleteRegIniTestKeys;

var
  lReg: TRegistry;

begin
  lReg:=TRegistry.Create(KEY_ALL_ACCESS);
  try
    lReg.RootKey:=HKEY_CURRENT_USER;
    if lReg.KeyExists(cIniTestStrings) then
      lReg.DeleteKey(cIniTestStrings);
    if lReg.KeyExists(cIniWrongStrings) then
      lReg.DeleteKey(cIniWrongStrings);
    if lReg.KeyExists(cIniTestRegIni) then
      lReg.DeleteKey(cIniTestRegIni);
    if lReg.KeyExists(cIniTest) then
      lReg.DeleteKey(cIniTest);
  finally
    lReg.Free;
  end;
end;


procedure TTestBasics.TestRegIniFileWriteBelowCurrentKey;

var
  lRegIni: TRegIniFile;
  lReg: TRegistry;

begin
  DeleteRegIniTestKeys;
  try
    lRegIni:=TRegIniFile.Create('Software');
    try
      AssertEquals('Initial path','Software',BackslashPath(lRegIni.CurrentPath));
      AssertTrue('CreateKey',lRegIni.CreateKey('FreePascalRegIniTest'));
      AssertTrue('OpenKey existing',lRegIni.OpenKey('FreePascalRegIniTest',False));
      AssertEquals('Path after OpenKey existing',cIniTest,BackslashPath(lRegIni.CurrentPath));
      AssertTrue('OpenKey new',lRegIni.OpenKey('RegIni',True));
      AssertEquals('Path after OpenKey new',cIniTestRegIni,BackslashPath(lRegIni.CurrentPath));
      lRegIni.WriteString('FPCTESTString','String1','Value1');
    finally
      lRegIni.Free;
    end;
    lReg:=TRegistry.Create(KEY_READ);
    try
      lReg.RootKey:=HKEY_CURRENT_USER;
      AssertTrue('Section is below the current key',lReg.OpenKeyReadOnly(cIniTestStrings));
      AssertEquals('Value in section','Value1',lReg.ReadString('String1'));
      lReg.CloseKey;
      AssertFalse('Section is not below the root key',lReg.OpenKeyReadOnly(cIniWrongStrings));
    finally
      lReg.Free;
    end;
  finally
    DeleteRegIniTestKeys;
  end;
end;

{$ifndef windows}
procedure TTestBasics.TestCreateDirFailed;

var
  lOldAppName: TGetAppNameEvent;
  lDir, lBlocker: String;
  lHandle: THandle;

begin
  lOldAppName:=OnGetApplicationName;
  OnGetApplicationName:=@GetBlockedAppName;
  try
    lDir:=IncludeTrailingPathDelimiter(GetAppConfigDir(False));
    lBlocker:=ExcludeTrailingPathDelimiter(lDir);
    AssertTrue('Config base directory exists',ForceDirectories(ExtractFilePath(lBlocker)));
    lHandle:=FileCreate(lBlocker);
    AssertTrue('Blocking file '+lBlocker+' created',lHandle<>THandle(-1));
    FileClose(lHandle);
    try
      TryCreateRegistry;
      AssertTrue('TRegistry.Create raises ERegistryException when its directory cannot be created',CreateDirFailedRaised);
      AssertEquals('Exception message names the directory',Format(SRegCreateDirFailed,[lDir]),CreateDirFailedMessage);
    finally
      DeleteFile(lBlocker);
    end;
  finally
    OnGetApplicationName:=lOldAppName;
  end;
end;
{$endif}


initialization
  RegisterTest(TTestBasics);
end.

