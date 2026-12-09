{ %norun }
{ %TARGET=win32,win64 }
{ Late-bound calls through an OleVariant on a local IDispatch: string arguments and property put flags }
unit TCDispVariant;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, Windows, ActiveX, ComObj, fpcunit, testregistry;

type

  { TTestDispVariant }

  TTestDispVariant = class(TTestCase)
  private
    FUninit: Boolean;
    procedure CheckPut(const aName: String; aExpected: Word);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // Passes each string type to a late-bound method and checks the BSTR it receives.
    procedure TestStringArguments;
    // Assigns arrays, numbers and strings to a late-bound property; DISPATCH_PROPERTYPUT is used.
    procedure TestPutValue;
    // Assigns an object to a late-bound property; DISPATCH_PROPERTYPUTREF is added.
    procedure TestPutObject;
  end;

implementation

type

  { TStringReceiver }

  TStringReceiver = class(TInterfacedObject, IDispatch)
  public
    // Number of type information interfaces: none.
    function GetTypeInfoCount(out aCount: LongInt): HResult; stdcall;
    // Type information: not implemented.
    function GetTypeInfo(aIndex, aLocaleID: LongInt; out aTypeInfo): HResult; stdcall;
    // Maps SomeFunction to DispID 1.
    function GetIDsOfNames(const aIID: TGUID; aNames: Pointer; aNameCount, aLocaleID: LongInt;
      aDispIDs: Pointer): HResult; stdcall;
    // Stores the string argument of SomeFunction in ReceivedStr.
    function Invoke(aDispID: LongInt; const aIID: TGUID; aLocaleID: LongInt; aFlags: Word; var aParams;
      aVarResult, aExcepInfo, aArgErr: Pointer): HResult; stdcall;
  end;

  { TPutRecorder }

  TPutRecorder = class(TInterfacedObject, IDispatch)
  public
    // Number of type information interfaces: none.
    function GetTypeInfoCount(out aCount: LongInt): HResult; stdcall;
    // Type information: not implemented.
    function GetTypeInfo(aIndex, aLocaleID: LongInt; out aTypeInfo): HResult; stdcall;
    // Maps every name to DispID 1.
    function GetIDsOfNames(const aIID: TGUID; aNames: Pointer; aNameCount, aLocaleID: LongInt;
      aDispIDs: Pointer): HResult; stdcall;
    // Stores the flags and the type of the first argument in LastFlags and LastType.
    function Invoke(aDispID: LongInt; const aIID: TGUID; aLocaleID: LongInt; aFlags: Word; var aParams;
      aVarResult, aExcepInfo, aArgErr: Pointer): HResult; stdcall;
  end;

var
  ReceivedStr: WideString;
  LastFlags: Word;
  LastType: TVarType;


function TStringReceiver.GetTypeInfoCount(out aCount: LongInt): HResult; stdcall;

begin
  aCount:=0;
  Result:=S_OK;
end;


function TStringReceiver.GetTypeInfo(aIndex, aLocaleID: LongInt; out aTypeInfo): HResult; stdcall;

begin
  Pointer(aTypeInfo):=nil;
  Result:=E_NOTIMPL;
end;


function TStringReceiver.GetIDsOfNames(const aIID: TGUID; aNames: Pointer; aNameCount, aLocaleID: LongInt;
  aDispIDs: Pointer): HResult; stdcall;

begin
  if WideString(PPWideChar(aNames)^)='SomeFunction' then
    begin
    PDispIDList(aDispIDs)^[0]:=1;
    Result:=S_OK;
    end
  else
    Result:=DISP_E_UNKNOWNNAME;
end;


function TStringReceiver.Invoke(aDispID: LongInt; const aIID: TGUID; aLocaleID: LongInt; aFlags: Word;
  var aParams; aVarResult, aExcepInfo, aArgErr: Pointer): HResult; stdcall;

var
  lArgs: TDispParams absolute aParams;
  lI: Integer;

begin
  if aDispID<>1 then
    Exit(E_NOTIMPL);
  for lI:=0 to Integer(lArgs.cArgs)-1 do
    if lArgs.rgvarg^[lI].vt=VT_BSTR then
      ReceivedStr:=WideString(lArgs.rgvarg^[lI].bstrVal)
    else if lArgs.rgvarg^[lI].vt=VT_BSTR or VT_BYREF then
      ReceivedStr:=lArgs.rgvarg^[lI].pbstrVal^;
  Result:=S_OK;
end;


function TPutRecorder.GetTypeInfoCount(out aCount: LongInt): HResult; stdcall;

begin
  aCount:=0;
  Result:=S_OK;
end;


function TPutRecorder.GetTypeInfo(aIndex, aLocaleID: LongInt; out aTypeInfo): HResult; stdcall;

begin
  Pointer(aTypeInfo):=nil;
  Result:=E_NOTIMPL;
end;


function TPutRecorder.GetIDsOfNames(const aIID: TGUID; aNames: Pointer; aNameCount, aLocaleID: LongInt;
  aDispIDs: Pointer): HResult; stdcall;

var
  lI: Integer;

begin
  for lI:=0 to aNameCount-1 do
    PDispIDList(aDispIDs)^[lI]:=lI+1;
  Result:=S_OK;
end;


function TPutRecorder.Invoke(aDispID: LongInt; const aIID: TGUID; aLocaleID: LongInt; aFlags: Word;
  var aParams; aVarResult, aExcepInfo, aArgErr: Pointer): HResult; stdcall;

var
  lArg: PVarData;

begin
  LastFlags:=aFlags;
  LastType:=varEmpty;
  if TDispParams(aParams).cArgs>0 then
    begin
    lArg:=@TDispParams(aParams).rgvarg^[0];
    if (lArg^.VType and varByRef)<>0 then
      LastType:=PVarData(lArg^.VPointer)^.VType
    else
      LastType:=lArg^.VType;
    end;
  if ((aFlags and DISPATCH_PROPERTYPUTREF)<>0) and not ((LastType and varTypeMask) in [varDispatch,varUnknown]) then
    Result:=DISP_E_MEMBERNOTFOUND
  else
    Result:=S_OK;
end;


procedure TTestDispVariant.SetUp;

var
  lRes: HResult;

begin
  lRes:=CoInitializeEx(nil,COINIT_MULTITHREADED);
  FUninit:=(lRes=S_OK) or (lRes=S_FALSE);
  ReceivedStr:='';
  LastFlags:=0;
  LastType:=varEmpty;
end;


procedure TTestDispVariant.TearDown;

begin
  if FUninit then
    CoUninitialize;
end;


procedure TTestDispVariant.CheckPut(const aName: String; aExpected: Word);

begin
  AssertEquals(aName+': flags (value type '+IntToStr(LastType)+')',aExpected,LastFlags);
end;


procedure TTestDispVariant.TestStringArguments;

{$PUSH}
{$J-}
const
  cAnsi: AnsiString = 'Constant AnsiString';
  cUnicode: UnicodeString = 'Constant UnicodeString';
  cWide: WideString = 'Constant WideString';
{$POP}

var
  lTarget: OleVariant;
  lAnsi: AnsiString;
  lUnicode: UnicodeString;
  lWide: WideString;

begin
  lAnsi:='AnsiString';
  lUnicode:='UnicodeString';
  lWide:='WideString';
  lTarget:=IDispatch(TStringReceiver.Create);
  try
    lTarget.SomeFunction('Constant');
    AssertEquals('Literal','Constant',ReceivedStr);
    lTarget.SomeFunction(lAnsi);
    AssertEquals('AnsiString variable','AnsiString',ReceivedStr);
    lTarget.SomeFunction(lUnicode);
    AssertEquals('UnicodeString variable','UnicodeString',ReceivedStr);
    lTarget.SomeFunction(lWide);
    AssertEquals('WideString variable','WideString',ReceivedStr);
    lTarget.SomeFunction(cAnsi);
    AssertEquals('AnsiString constant','Constant AnsiString',ReceivedStr);
    lTarget.SomeFunction(cUnicode);
    AssertEquals('UnicodeString constant','Constant UnicodeString',ReceivedStr);
    lTarget.SomeFunction(cWide);
    AssertEquals('WideString constant','Constant WideString',ReceivedStr);
  finally
    lTarget:=Null;
  end;
end;


procedure TTestDispVariant.TestPutValue;

var
  lTarget, lArr, lInt, lStr: Variant;

begin
  lArr:=VarArrayCreate([0,1,0,1],varVariant);
  lArr[0,0]:=1;
  lArr[1,1]:='a';
  lInt:=42;
  lStr:='text';
  lTarget:=IDispatch(TPutRecorder.Create);
  try
    lTarget.Value:=lArr;
    CheckPut('Array variable',DISPATCH_PROPERTYPUT);
    lTarget.Value:=lInt;
    CheckPut('Integer variable',DISPATCH_PROPERTYPUT);
    lTarget.Value:=lStr;
    CheckPut('String variable',DISPATCH_PROPERTYPUT);
    lTarget.Value:=VarArrayOf([1,2]);
    CheckPut('Array expression',DISPATCH_PROPERTYPUT);
  finally
    lTarget:=Null;
  end;
end;


procedure TTestDispVariant.TestPutObject;

var
  lTarget, lObj: Variant;

begin
  lTarget:=IDispatch(TPutRecorder.Create);
  lObj:=IDispatch(TPutRecorder.Create);
  try
    lTarget.Value:=lObj;
    CheckPut('Object variable',DISPATCH_PROPERTYPUT or DISPATCH_PROPERTYPUTREF);
  finally
    lTarget:=Null;
    lObj:=Null;
  end;
end;


initialization
  RegisterTest(TTestDispVariant);
end.
