{$mode objfpc}
{$h+}
unit utsysutils;

Interface

Implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

Function CheckMaxDateTime : TTestString;


var
  y,d,h,m,s,z : Word;

begin
  Result:='';
  DecodeTime(MaxDateTime, h, m, s, z);
  if not AssertEquals('Hours correct',23,h) then exit;
  if not AssertEquals('Minutes correct',59,m) then exit;
  if not AssertEquals('Seconds correct',59,s) then exit;
  if not AssertEquals('Milliseconds correct',999,z) then exit;
  DecodeDate(MaxDateTime, y, m,d);
  if not AssertEquals('Year correct',9999,y) then exit;
  if not AssertEquals('Month correct',12,m) then exit;
  if not AssertEquals('Day correct',31,d) then exit;
end;

Function CheckIsValidIdent : TTestString;

begin
  Result:='';
  if not AssertTrue('Normal',isValidIdent('abc')) then exit;
  if not AssertTrue('Normal with dot',isValidIdent('abc',true)) then exit;
  if not AssertTrue('Normal underscore',isValidIdent('_abc')) then exit;
  if not AssertTrue('Normal underscore with dot',isValidIdent('_abc',true)) then exit;
  if not AssertTrue('Normal last underscore',isValidIdent('abc_')) then exit;
  if not AssertTrue('Normal last underscore with dot',isValidIdent('abc_',true)) then exit;
  if not AssertTrue('Normal number',isValidIdent('abc0')) then exit;
  if not AssertTrue('Normal number',isValidIdent('abc0',true)) then exit;
  if not AssertFalse('Normal number first',isValidIdent('9abc')) then exit;
  if not AssertFalse('Normal number first',isValidIdent('9abc',True)) then exit;
  if not AssertTrue('Containing dot, allowed',IsValidIdent('a.b',True)) then exit;
  if not AssertFalse('Containing dot, not allowed',IsValidIdent('a.b')) then exit;
  if not AssertFalse('Containing dot pos 1, allowed',IsValidIdent('.b',true)) then exit;
end;

Function CheckAnsiDequotedString : TTestString;

begin
  Result:='';
  if Not AssertEquals('Nothing between quotes','',AnsiDequotedStr('""', '"')) then exit;
  if Not AssertEquals('empty string','',AnsiDequotedStr('', '"')) then exit;
  if Not AssertEquals('Non-quoted string','abc',AnsiDequotedStr('abc', '"')) then exit;
end;

Function CheckFileOpenDirFails : TTestString;

begin
  Result:='';
  If Not AssertTrue('Cannot open directory with fileOpen',FileOpen('.',fmOpenRead)=feInvalidHandle) then exit;
end;

Function CheckStringReplace : TTestString;

Var
  C : integer;

begin
  Result:='';
  If not AssertEquals('StringReplace 1 Result','ABA',StringReplace('ACA','C','B',[],C)) then exit;
  If not AssertEquals('StringReplace 1 count Result',1,C) then exit;
  If not AssertEquals('StringReplace 2 Result','ABAC',StringReplace('ACAC','C','B',[],C)) then exit;
  If not AssertEquals('StringReplace 2 count Result',1,C) then exit;
  If not AssertEquals('StringReplace 3 Result','ABAB',StringReplace('ACAC','C','B',[rfReplaceAll],C)) then exit;
  If not AssertEquals('StringReplace 3 count Result',2,C) then exit;
  If not AssertEquals('StringReplace 4 Result','ACAC',StringReplace('ACAC','D','B',[rfReplaceAll],C)) then exit;
  If not AssertEquals('StringReplace 4 count Result',0,C) then exit;
end;

Function CheckUnicodeStringReplace : TTestString;

Var
  C : integer;

begin
  Result:='';
  If not AssertEquals('UnicodeStringReplace 1 Result',UnicodeString('ABA'),UnicodeStringReplace('ACA','C','B',[],C)) then exit;
  If not AssertEquals('UnicodeStringReplace 1 count Result',1,C) then exit;
  If not AssertEquals('UnicodeStringReplace 2 Result',UnicodeString('ABAC'),UnicodeStringReplace('ACAC','C','B',[],C)) then exit;
  If not AssertEquals('UnicodeStringReplace 2 count Result',1,C) then exit;
  If not AssertEquals('UnicodeStringReplace 3 Result',UnicodeString('ABAB'),UnicodeStringReplace('ACAC','C','B',[rfReplaceAll],C)) then exit;
  If not AssertEquals('UnicodeStringReplace 3 count Result',2,C) then exit;
  If not AssertEquals('UnicodeStringReplace 4 Result',UnicodeString('ACAC'),UnicodeStringReplace('ACAC','D','B',[rfReplaceAll],C)) then exit;
  If not AssertEquals('UnicodeStringReplace 4 count Result',0,C) then exit;
end;

Function CheckWideStringReplace : TTestString;

Var
  C : integer;

begin
  Result:='';
  If not AssertEquals('WideStringReplace 1 Result',UnicodeString('ABA'),WideStringReplace('ACA','C','B',[],C)) then exit;
  If not AssertEquals('WideStringReplace 1 count Result',1,C) then exit;
  If not AssertEquals('WideStringReplace 2 Result',UnicodeString('ABAC'),WideStringReplace('ACAC','C','B',[],C)) then exit;
  If not AssertEquals('WideStringReplace 2 count Result',1,C) then exit;
  If not AssertEquals('WideStringReplace 3 Result',UnicodeString('ABAB'),WideStringReplace('ACAC','C','B',[rfReplaceAll],C)) then exit;
  If not AssertEquals('WideStringReplace 3 count Result',2,C) then exit;
  If not AssertEquals('WideStringReplace 4 Result',UnicodeString('ACAC'),WideStringReplace('ACAC','D','B',[rfReplaceAll],C)) then exit;
  If not AssertEquals('WideStringReplace 4 count Result',0,C) then exit;
end;

Function CheckWrapText : TTestString;

begin
  Result:='';
  If not AssertEquals('Default','hello '+LineEnding+'hello',WrapText('hello hello',7)) then exit;
end;

function CheckFormatBoolean: TTestString;
begin
  Result:='';
  If not assertEquals('Simple',BoolToStr(True,True),Format('%B',[True])) then exit;
  If not assertEquals('Int true',BoolToStr(True,True),Format('%B',[1])) then exit;
  If not assertEquals('int false',BoolToStr(False,True),Format('%B',[0])) then exit;
  If not assertEquals('Int64 true',BoolToStr(True,True),Format('%B',[Int64(1)])) then exit;
  If not assertEquals('int64 false',BoolToStr(False,True),Format('%B',[Int64(0)])) then exit;
end;


procedure ConvertInvalidBCD;

begin
  BCDToInt($A0);
end;


procedure CheckIntegerConversion;

var
  lShort : Int8;
  lSmall : Int16;
  lLong : Int32;
  lCardinal : Cardinal;

begin
  AssertEquals('tw13512: BCDToInt positive',1234,BCDToInt($1234));
  AssertEquals('tw13512: BCDToInt negative',-7,BCDToInt($7D));
  AssertException('tw13512: BCDToInt invalid value',EConvertError,@ConvertInvalidBCD);
  AssertFalse('tw39406: TryStrToDWord accepts a too big value',TryStrToDWord('7795000000',lCardinal));
  lShort:=-42;
  lSmall:=-42;
  lLong:=-42;
  AssertEquals('tw39664: IntToHex Int8','D6',IntToHex(lShort));
  AssertEquals('tw39664: IntToHex Int16','FFD6',IntToHex(lSmall));
  AssertEquals('tw39664: IntToHex Int32','FFFFFFD6',IntToHex(lLong));
  AssertEquals('tw39664: ToHexString Int8','D6',lShort.ToHexString);
  AssertEquals('tw39664: ToHexString Int16','FFD6',lSmall.ToHexString);
  AssertEquals('tw39664: ToHexString Int32','FFFFFFD6',lLong.ToHexString);
end;


type
{$PUSH}
{$INTERFACES COM}
  IComCounter = interface
    ['{239041BD-BEC9-468A-93AA-96B158EF97E0}']
    procedure CallCom;
  end;

{$INTERFACES CORBA}
  IGUIDCounter = interface
    ['{949041BD-BEC9-468A-93AA-96B158EF97E0}']
    procedure CallGUID;
  end;

  INameCounter = interface
    ['IANY2']
    procedure CallName;
  end;
{$POP}

  TCounter = class(TInterfacedObject,IGUIDCounter,INameCounter,IComCounter)
    constructor Create;
    destructor Destroy; override;
    procedure CallGUID;
    procedure CallName;
    procedure CallCom;
  end;

var
  Instances,GUIDCalls,NameCalls,ComCalls,TerminateCalls : Integer;

constructor TCounter.Create;

begin
  inherited Create;
  Inc(Instances);
end;


destructor TCounter.Destroy;

begin
  Dec(Instances);
  inherited Destroy;
end;


procedure TCounter.CallGUID;

begin
  Inc(GUIDCalls);
end;


procedure TCounter.CallName;

begin
  Inc(NameCalls);
end;


procedure TCounter.CallCom;

begin
  Inc(ComCalls);
end;


// Calls each interface of a new instance twice
procedure UseInterfaces;

var
  lObject : TCounter;
  lGUID : IGUIDCounter;
  lName : INameCounter;
  lCom : IComCounter;

begin
  lObject:=TCounter.Create;
  AssertTrue('tw5800: COM interface of instance',Supports(lObject,IComCounter,lCom));
  AssertTrue('tw5800: CORBA interface with GUID of instance',Supports(lObject,IGUIDCounter,lGUID));
  AssertTrue('tw5800: CORBA interface with name of instance',Supports(lObject,INameCounter,lName));
  lGUID.CallGUID;
  lName.CallName;
  lCom.CallCom;
  (lObject as IGUIDCounter).CallGUID;
  (lObject as INameCounter).CallName;
  (lObject as IComCounter).CallCom;
end;


procedure CheckSupports;

begin
  AssertTrue('tw5800: CORBA interface with GUID of class',Supports(TCounter,IGUIDCounter));
  AssertTrue('tw5800: CORBA interface with name of class',Supports(TCounter,INameCounter));
  AssertTrue('tw5800: COM interface of class',Supports(TCounter,IComCounter));
  UseInterfaces;
  AssertEquals('tw5800: Calls of CORBA interface with GUID',2,GUIDCalls);
  AssertEquals('tw5800: Calls of CORBA interface with name',2,NameCalls);
  AssertEquals('tw5800: Calls of COM interface',2,ComCalls);
  AssertEquals('tw5800: Instances left',0,Instances);
end;


procedure CheckCreateGUID;

var
  lFirst,lSecond : TGUID;

begin
  AssertEquals('tw3827: Result of first CreateGUID',0,CreateGUID(lFirst));
  AssertEquals('tw3827: Result of second CreateGUID',0,CreateGUID(lSecond));
  AssertFalse('tw3827: GUIDs are equal',IsEqualGUID(lFirst,lSecond));
end;


function CountTerminate : Boolean;

begin
  Inc(TerminateCalls);
  Result:=True;
end;


procedure CheckTerminateProcs;

begin
  AddTerminateProc(@CountTerminate);
  AssertTrue('tw35862: Result of CallTerminateProcs',CallTerminateProcs);
  AssertEquals('tw35862: Calls of the terminate procedure',1,TerminateCalls);
end;


// Checks that aName is the name of code page aExpected
procedure CheckName(const aName : String; aExpected : TSystemCodePage);

begin
  AssertEquals('Code page of '+aName,aExpected,CodePageNameToCodePage(aName));
end;


procedure CheckCodePageNames;

var
  I : Integer;
  lName : String;

begin
  CheckName('utf8',CP_UTF8);
  CheckName('utf16',CP_UTF16);
  CheckName('utf16le',CP_UTF16);
  CheckName('utf16be',CP_UTF16BE);
  CheckName('utf32',12000);
  CheckName('utf32le',12000);
  CheckName('utf32be',12001);
  CheckName('utf-32le',12000);
  CheckName('UTF8',CP_UTF8);
  CheckName('Utf16LE',CP_UTF16);
  CheckName('UTF-32LE',12000);
  CheckName('utf-8',CP_UTF8);
  CheckName('utf-16',CP_UTF16);
  CheckName('utf-16le',CP_UTF16);
  CheckName('utf-16be',CP_UTF16BE);
  CheckName('utf-32',12000);
  CheckName('utf-32be',12001);
  CheckName('sjis',932);
  CheckName('cyrillic',28595);
  CheckName('iso-8859-8-i',38598);
  CheckName('l1',28591);
  CheckName('utf',$FFFF);
  CheckName('utf64',$FFFF);
  CheckName('oem',$FFFF);
  CheckName('',$FFFF);
  for I:=0 to $7FFF do
    begin
    lName:=CodePageToCodePageName(I);
    if lName<>'' then
      AssertTrue('Code page of '+lName,CodePageNameToCodePage(lName)<>$FFFF);
    lName:=CodePageToCodePageName(I+$7FFF);
    if lName<>'' then
      AssertTrue('Code page of '+lName,CodePageNameToCodePage(lName)<>$FFFF);
    end;
end;


procedure CheckEnsureOrder;

var
  lInt1,lInt2 : Integer;
  lBig1,lBig2 : Int64;
  lDouble1,lDouble2 : Double;
  lChar1,lChar2 : Char;
  lText1,lText2 : String;

begin
  lInt1:=5;
  lInt2:=3;
  AssertTrue('Integer, swapped',specialize EnsureOrder<Integer>(lInt1,lInt2));
  AssertTrue('Integer, values after swap',(lInt1=3) and (lInt2=5));
  AssertFalse('Integer, in order',specialize EnsureOrder<Integer>(lInt1,lInt2));
  AssertTrue('Integer, values in order',(lInt1=3) and (lInt2=5));
  lInt2:=3;
  AssertFalse('Integer, equal',specialize EnsureOrder<Integer>(lInt1,lInt2));
  AssertTrue('Integer, equal values',(lInt1=3) and (lInt2=3));
  lBig1:=High(Int64);
  lBig2:=Low(Int64);
  AssertTrue('Int64, swapped',specialize EnsureOrder<Int64>(lBig1,lBig2));
  AssertTrue('Int64, values',(lBig1=Low(Int64)) and (lBig2=High(Int64)));
  lDouble1:=2.5;
  lDouble2:=-1.25;
  AssertTrue('Double, swapped',specialize EnsureOrder<Double>(lDouble1,lDouble2));
  AssertTrue('Double, values',(lDouble1=-1.25) and (lDouble2=2.5));
  lChar1:='z';
  lChar2:='a';
  AssertTrue('Char, swapped',specialize EnsureOrder<Char>(lChar1,lChar2));
  AssertTrue('Char, values',(lChar1='a') and (lChar2='z'));
  lText1:='pear';
  lText2:='apple';
  UniqueString(lText1);
  UniqueString(lText2);
  AssertTrue('String, swapped',specialize EnsureOrder<String>(lText1,lText2));
  AssertTrue('String, values after swap',(lText1='apple') and (lText2='pear'));
  AssertFalse('String, in order',specialize EnsureOrder<String>(lText1,lText2));
  AssertTrue('String, values in order',(lText1='apple') and (lText2='pear'));
end;


// Checks the message and error code of aError, and frees it
procedure CheckInOutError(aError : EInOutError; const aMessage : String; aCode : Integer);

begin
  try
    AssertEquals('Message',aMessage,aError.Message);
    AssertEquals('Error code of '+aMessage,aCode,aError.ErrorCode);
  finally
    aError.Free;
  end;
end;


procedure CheckEInOutError;

begin
  CheckInOutError(EInOutError.Create('Test',1234),'Test',1234);
  CheckInOutError(EInOutError.CreateFmt('File %s, code %d',['a.txt',5],2),'File a.txt, code 5',2);
  CheckInOutError(EInOutError.Create('Plain'),'Plain',0);
  CheckInOutError(EInOutError.CreateFmt('Value %d',[7]),'Value 7',0);
end;


type
  TCastA = class(TObject);
  TCastB = class(TObject);

procedure CheckInvalidCast;

var
  lObject : TObject;
  lError : String;

begin
  lError:='';
  lObject:=TCastA.Create;
  try
    try
      (lObject as TCastB).ClassName;
    except
      on E : EInvalidCast do
        lError:=E.Message;
    end;
  finally
    lObject.Free;
  end;
  AssertTrue('Actual class in message',Pos('TCastA',lError)>0);
  AssertTrue('Requested class after actual class in message',Pos('TCastB',lError)>Pos('TCastA',lError));
end;


procedure CheckGUIDString;

const
  SGUID = '{01234567-89AB-CDEF-0123-456789ABCDEF}';

var
  lGUID,lNew : TGUID;

begin
  AssertTrue('FromString, valid',TGUID.FromString(SGUID,lGUID));
  AssertEquals('GUIDToString',SGUID,GUIDToString(lGUID));
  AssertTrue('D1',lGUID.D1=$01234567);
  AssertTrue('D4',(lGUID.D4[0]=$01) and (lGUID.D4[7]=$EF));
  AssertTrue('FromString, lower case',TGUID.FromString('{01234567-89ab-cdef-0123-456789abcdef}',lNew) and IsEqualGUID(lGUID,lNew));
  AssertFalse('FromString, no hex digit',TGUID.FromString('{0123456G-89AB-CDEF-0123-456789ABCDEF}',lNew));
  AssertFalse('FromString, no dash',TGUID.FromString('{01234567+89AB-CDEF-0123-456789ABCDEF}',lNew));
  AssertFalse('FromString, too short',TGUID.FromString('{01234567-89AB-CDEF-0123-456789ABCDE}',lNew));
  AssertTrue('StringToGUID, valid',IsEqualGUID(StringToGUID(SGUID),lGUID));
  AssertTrue('TryStringToGUID, valid',TryStringToGUID(SGUID,lNew) and IsEqualGUID(lNew,lGUID));
  AssertFalse('TryStringToGUID, invalid',TryStringToGUID('{XYZ}',lNew));
  AssertEquals('CreateGUID',0,CreateGUID(lNew));
  AssertTrue('New GUID to string and back',IsEqualGUID(StringToGUID(GUIDToString(lNew)),lNew));
end;


procedure CheckIntToHexWidth;

var
  lInt8 : Int8;
  lUInt8 : UInt8;
  lInt16 : Int16;
  lInt32 : Int32;
  lUInt32 : UInt32;
  lUInt64 : UInt64;

begin
  lInt8:=15;
  lUInt8:=224;
  lInt16:=224;
  lInt32:=224;
  lUInt32:=224;
  lUInt64:=224;
  AssertEquals('IntToHex Int8','0F',IntToHex(lInt8));
  AssertEquals('IntToHex UInt8','E0',IntToHex(lUInt8));
  AssertEquals('IntToHex Int16','00E0',IntToHex(lInt16));
  AssertEquals('IntToHex Int32','000000E0',IntToHex(lInt32));
  AssertEquals('IntToHex UInt32','000000E0',IntToHex(lUInt32));
  AssertEquals('IntToHex UInt64','00000000000000E0',IntToHex(lUInt64));
  AssertEquals('ToHexString Int8','0F',lInt8.ToHexString);
  AssertEquals('ToHexString UInt8','E0',lUInt8.ToHexString);
  AssertEquals('ToHexString Int16','00E0',lInt16.ToHexString);
  AssertEquals('ToHexString Int32','000000E0',lInt32.ToHexString);
  AssertEquals('ToHexString UInt32','000000E0',lUInt32.ToHexString);
  AssertEquals('ToHexString UInt64','00000000000000E0',lUInt64.ToHexString);
end;


// Appends x to aText
procedure AppendX(var aText : String);

begin
  aText:=aText+'x';
end;


procedure CheckStringTypes;

var
  lText : String;
  lPointer : PString;

begin
  lText:='a';
  lPointer:=@lText;
  AppendX(lPointer^);
  AssertEquals('PString to variable','ax',lText);
  lPointer:=NewStr('b');
  AppendX(lPointer^);
  AssertEquals('PString of NewStr','bx',lPointer^);
  DisposeStr(lPointer);
  AssertEquals('Character size of ParamStr',SizeOf(Char),SizeOf(ParamStr(0)[1]));
  AssertTrue('Extension of ParamStr',ExtractFileExt(ChangeFileExt(ParamStr(0),'.map'))='.map');
end;


{$IF DEFINED(UNIX) and not DEFINED(ANDROID)}
// Application name for the configuration directory
function TestApplicationName : String;

begin
  Result:='tapp';
end;


// Vendor name for the configuration directory
function TestVendorName : String;

begin
  Result:='tvendor';
end;


// Checks the configuration directories and files. The user directory is aUser below HOME, unless XDG_CONFIG_HOME is set.
procedure CheckConfigDirs(const aUser,aGlobal : String);

var
  lUser : String;

begin
  lUser:=GetEnvironmentVariable('XDG_CONFIG_HOME');
  if lUser<>'' then
    lUser:=IncludeTrailingPathDelimiter(lUser)
  else
    lUser:=IncludeTrailingPathDelimiter(GetEnvironmentVariable('HOME'))+aUser;
  AssertEquals('User directory',lUser+'tvendor/tapp/',GetAppConfigDir(False));
  AssertEquals('Global directory',aGlobal+'tvendor/tapp/',GetAppConfigDir(True));
  AssertEquals('User file',lUser+'tapp.cfg',GetAppConfigFile(False,False));
  AssertEquals('User file in subdirectory',lUser+'tvendor/tapp/tapp.cfg',GetAppConfigFile(False,True));
  AssertEquals('Global file',aGlobal+'tapp.cfg',GetAppConfigFile(True,False));
  AssertEquals('Global file in subdirectory',aGlobal+'tvendor/tapp/tapp.cfg',GetAppConfigFile(True,True));
end;


procedure CheckAppConfig;

begin
  OnGetApplicationName:=@TestApplicationName;
  OnGetVendorName:=@TestVendorName;
  try
    CheckConfigDirs('.config/','/etc/');
{$IFDEF DARWIN}
    AssertFalse('Default of UseDarwinAppSupportDir',UseDarwinAppSupportDir);
    UseDarwinAppSupportDir:=True;
    CheckConfigDirs('Library/Application Support/','/Library/Application Support/');
    UseDarwinAppSupportDir:=False;
    CheckConfigDirs('.config/','/etc/');
{$ELSE}
    AssertFalse('UseDarwinAppSupportDir exists on Darwin only',{$IF DECLARED(UseDarwinAppSupportDir)}True{$ELSE}False{$ENDIF});
{$ENDIF}
  finally
    OnGetApplicationName:=Nil;
    OnGetVendorName:=Nil;
  end;
end;
{$ENDIF}


begin
{$IF DEFINED(UNIX) and not DEFINED(ANDROID)}
  SysutilsTest('AppConfigDir',@CheckAppConfig);
{$ENDIF}
  SysutilsTest('CodePageNames',@CheckCodePageNames);
  SysutilsTest('EnsureOrder',@CheckEnsureOrder);
  SysutilsTest('EInOutError',@CheckEInOutError);
  SysutilsTest('EInvalidCast',@CheckInvalidCast);
  SysutilsTest('GUIDString',@CheckGUIDString);
  SysutilsTest('IntToHexWidth',@CheckIntToHexWidth);
  SysutilsTest('StringTypes',@CheckStringTypes);
  SysutilsTest('Supports',@CheckSupports);
  SysutilsTest('CreateGUID',@CheckCreateGUID);
  SysutilsTest('TerminateProcs',@CheckTerminateProcs);
  SysutilsTest('CheckIntegerConversion',@CheckIntegerConversion);
  SysutilsTest('CheckMaxDateTime',@CheckMaxDateTime);
  SysutilsTest('CheckIsValidIdent',@CheckIsValidIdent);
  SysutilsTest('CheckAnsiDequotedString',@CheckAnsiDequotedString);
  SysutilsTest('CheckFileOpenDirFails',@CheckFileOpenDirFails);
  SysutilsTest('CheckStringReplace',@CheckStringReplace);
  SysutilsTest('CheckUnicodeStringReplace',@CheckUnicodeStringReplace);
  SysutilsTest('CheckWideStringReplace',@CheckWideStringReplace);
  SysutilsTest('CheckWrapText',@CheckWrapText);
  SysutilsTest('CheckFormatBoolean',@CheckFormatBoolean);
end.
