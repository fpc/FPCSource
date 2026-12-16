{ Tests for TRegistry with key and value names in single-byte and UTF-8 code pages }
unit RegTestCodePage;

{$mode objfpc}{$H+}

interface

uses
  {$IFDEF WINDOWS}Windows,{$ENDIF}
  fpcunit, testregistry, Classes, SysUtils, registry;

type

  { TTestRegCodePage }

  TTestRegCodePage = class(TTestCase)
  private
    FOldCodePage: TSystemCodePage;
    function NameCP1252: RawByteString;
    function NameUTF8: UTF8String;
    procedure CreateTestKey;
    procedure RemoveTestKey;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // Opens a key read-only through a name in code page 1252.
    procedure TestOpenKeyReadOnlyCP1252;
    // Opens a key read-only through a name in UTF-8.
    procedure TestOpenKeyReadOnlyUTF8;
    // Writes and reads back a value with a name and contents in code page 1252.
    procedure TestWriteReadStringCP1252;
  end;

implementation

const
  cBugID = 'FPCBug0035060';
  cBase = 'Software\' + cBugID;
  cNameUnicode: UnicodeString = #$E4#$EB#$EF;
  cExpectedBytes = 'E4 EB EF';


// Hexadecimal dump of the bytes of aValue
function BytesToHex(const aValue: RawByteString): String;

var
  lI: Integer;

begin
  Result:='';
  for lI:=1 to Length(aValue) do
    Result:=Result+IntToHex(Ord(aValue[lI]),2)+' ';
  Result:=Trim(Result);
end;


function TTestRegCodePage.NameCP1252: RawByteString;

begin
  Result:=#$E4#$EB#$EF;
  SetCodePage(Result,1252,False);
end;


function TTestRegCodePage.NameUTF8: UTF8String;

begin
  Result:=UTF8Encode(cNameUnicode);
end;


procedure TTestRegCodePage.CreateTestKey;

var
  lKey: UnicodeString;
{$IFDEF WINDOWS}
  lHandle: HKEY;
  lDisposition: DWORD;
  lError: LongInt;
{$ENDIF}

begin
  lKey:=cBase+'\'+cNameUnicode;
{$IFDEF WINDOWS}
  lHandle:=0;
  lError:=RegCreateKeyExW(HKEY_CURRENT_USER,PWideChar(lKey),0,nil,REG_OPTION_NON_VOLATILE,KEY_ALL_ACCESS,nil,lHandle,@lDisposition);
  RegCloseKey(lHandle);
  AssertEquals('Create test key with RegCreateKeyExW',ERROR_SUCCESS,lError);
{$ELSE}
  with TRegistry.Create(KEY_ALL_ACCESS) do
    try
      RootKey:=HKEY_CURRENT_USER;
      AssertTrue('Create test key',CreateKey(lKey));
    finally
      Free;
    end;
{$ENDIF}
end;


procedure TTestRegCodePage.RemoveTestKey;

var
  lKey: UnicodeString;

begin
  with TRegistry.Create(KEY_ALL_ACCESS) do
    try
      RootKey:=HKEY_CURRENT_USER;
      lKey:=cBase+'\'+cNameUnicode;
      if KeyExists(lKey) then
        DeleteKey(lKey);
      lKey:=cBase;
      if KeyExists(lKey) then
        DeleteKey(lKey);
    finally
      Free;
    end;
end;


procedure TTestRegCodePage.SetUp;

begin
  FOldCodePage:=DefaultSystemCodePage;
  RemoveTestKey;
  CreateTestKey;
end;


procedure TTestRegCodePage.TearDown;

begin
  DefaultSystemCodePage:=FOldCodePage;
  RemoveTestKey;
end;


procedure TTestRegCodePage.TestOpenKeyReadOnlyCP1252;

var
  lName, lKey: String;
  lReg: TRegistry;

begin
  DefaultSystemCodePage:=1252;
  lName:=NameCP1252;
  AssertEquals('Name bytes',cExpectedBytes,BytesToHex(lName));
  lKey:='\'+cBase+'\'+lName;
  AssertTrue('Key is not UTF-8',StringCodePage(lKey)<>CP_UTF8);
  lReg:=TRegistry.Create(KEY_ALL_ACCESS);
  try
    lReg.RootKey:=HKEY_CURRENT_USER;
    AssertTrue('OpenKeyReadOnly',lReg.OpenKeyReadOnly(lKey));
  finally
    lReg.Free;
  end;
end;


procedure TTestRegCodePage.TestOpenKeyReadOnlyUTF8;

var
  lName, lKey: UTF8String;
  lReg: TRegistry;

begin
  lName:=NameUTF8;
  AssertEquals('Name bytes','C3 A4 C3 AB C3 AF',BytesToHex(lName));
  lKey:=cBase+'\'+lName;
  AssertEquals('Key code page',CP_UTF8,StringCodePage(lKey));
  lReg:=TRegistry.Create(KEY_ALL_ACCESS);
  try
    lReg.RootKey:=HKEY_CURRENT_USER;
    AssertTrue('OpenKeyReadOnly',lReg.OpenKeyReadOnly(lKey));
  finally
    lReg.Free;
  end;
end;


procedure TTestRegCodePage.TestWriteReadStringCP1252;

var
  lName, lKey, lValue: String;
  lReg: TRegistry;

begin
  DefaultSystemCodePage:=1252;
  lName:=NameCP1252;
  lKey:=cBase+'\'+lName;
  lReg:=TRegistry.Create(KEY_ALL_ACCESS);
  try
    lReg.RootKey:=HKEY_CURRENT_USER;
    AssertTrue('OpenKey',lReg.OpenKey(lKey,False));
    lReg.WriteString(lName,lName);
    lValue:=lReg.ReadString(lName);
    SetCodePage(RawByteString(lValue),1252,True);
    AssertEquals('Value bytes',cExpectedBytes,BytesToHex(lValue));
  finally
    lReg.Free;
  end;
end;


initialization
  RegisterTest(TTestRegCodePage);
end.
