{ %norun }
{ %TARGET=win32,win64 }
{ Static imports of the ActiveX unit against the running Windows, and the Var* conversions implemented in Pascal }
unit TCActiveXExports;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Windows, ActiveX, fpcunit, testregistry;

type

  { TTestActiveXExports }

  TTestActiveXExports = class(TTestCase)
  published
    // Every static import of the ActiveX unit is exported; on Wine also from combase.dll.
    procedure TestImportsExported;
    // The names removed from or implemented in the ActiveX unit are not exported.
    procedure TestAbsentNotExported;
    // The Var* conversions implemented in the ActiveX unit.
    procedure TestConversions;
  end;

implementation

type
  TImportEntry = record
    DllName: String;
    ProcName: String;
  end;

const
{$i tactivexexports.inc}

  cAbsentCount = 18;
  cAbsentImports: array[0..cAbsentCount-1] of TImportEntry = (
    (DllName: 'ole32.dll'; ProcName: 'CoHasStrongExternalConnections'),
    (DllName: 'ole32.dll'; ProcName: 'DllCanUnloadNow'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleCheckoutMacInterface'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleCheckinMacInterface'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleWrapMacInterface'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleUnwrapMacInterface'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleCheckoutWinInterface'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleCheckinWinInterface'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleWrapWinInterface'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleUnwrapWinInterface'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleVersion'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleSetInPlaceWindow'),
    (DllName: 'ole32.dll'; ProcName: 'WlmOleRegisterUserWrap'),
    (DllName: 'oleaut32.dll'; ProcName: 'VarI4FromInt'),
    (DllName: 'oleaut32.dll'; ProcName: 'VarI8FromI4'),
    (DllName: 'oleaut32.dll'; ProcName: 'VarI8FromInt'),
    (DllName: 'oleaut32.dll'; ProcName: 'VarUI8FromI4'),
    (DllName: 'oleaut32.dll'; ProcName: 'VarUI8FromInt')
  );


// True when the program runs under Wine
function RunningOnWine: Boolean;

begin
  Result:=GetProcAddress(GetModuleHandle('ntdll.dll'),'wine_get_version')<>nil;
end;


// True if aDllName exports aProcName
function IsExported(const aDllName, aProcName: String): Boolean;

var
  lLib: HMODULE;

begin
  lLib:=LoadLibrary(PChar(aDllName));
  Result:=(lLib<>0) and (GetProcAddress(lLib,PChar(aProcName))<>nil);
  if lLib<>0 then
    FreeLibrary(lLib);
end;


procedure TTestActiveXExports.TestImportsExported;

var
  lI: Integer;
  lOnWine: Boolean;
  lMissing: String;

begin
  lOnWine:=RunningOnWine;
  lMissing:='';
  for lI:=0 to ActiveXImportCount-1 do
    if not IsExported(ActiveXImports[lI].DllName,ActiveXImports[lI].ProcName) then
      if not (lOnWine and SameText(ActiveXImports[lI].DllName,'ole32.dll')
              and IsExported('combase.dll',ActiveXImports[lI].ProcName)) then
        lMissing:=lMissing+' '+ActiveXImports[lI].DllName+':'+ActiveXImports[lI].ProcName;
  AssertEquals('Imports not exported','',lMissing);
end;


procedure TTestActiveXExports.TestAbsentNotExported;

var
  lI: Integer;
  lPresent: String;

begin
  lPresent:='';
  for lI:=0 to cAbsentCount-1 do
    if IsExported(cAbsentImports[lI].DllName,cAbsentImports[lI].ProcName) then
      lPresent:=lPresent+' '+cAbsentImports[lI].DllName+':'+cAbsentImports[lI].ProcName;
  AssertEquals('Removed or implemented names that are exported','',lPresent);
end;


procedure TTestActiveXExports.TestConversions;

var
  lL: LONG;
  lI8: LONG64;
  lU8: ULONG64;

begin
  AssertEquals('VarI4FromInt(-7) result',S_OK,VarI4FromInt(-7,lL));
  AssertEquals('VarI4FromInt(-7) value',-7,lL);
  AssertEquals('VarI8FromI4(-123456) result',S_OK,VarI8FromI4(-123456,@lI8));
  AssertEquals('VarI8FromI4(-123456) value',-123456,lI8);
  AssertEquals('VarI8FromInt(MaxInt) result',S_OK,VarI8FromInt(High(LongInt),@lI8));
  AssertEquals('VarI8FromInt(MaxInt) value',High(LongInt),lI8);
  AssertEquals('VarI8FromInt(MinInt) result',S_OK,VarI8FromInt(Low(LongInt),@lI8));
  AssertEquals('VarI8FromInt(MinInt) value',Low(LongInt),lI8);
  AssertEquals('VarUI8FromI4(42) result',S_OK,VarUI8FromI4(42,@lU8));
  AssertEquals('VarUI8FromI4(42) value',42,Int64(lU8));
  AssertEquals('VarUI8FromI4(-1) result',DISP_E_OVERFLOW,VarUI8FromI4(-1,@lU8));
  AssertEquals('VarUI8FromInt(MaxInt) result',S_OK,VarUI8FromInt(High(LongInt),@lU8));
  AssertEquals('VarUI8FromInt(MaxInt) value',High(LongInt),Int64(lU8));
  AssertEquals('VarUI8FromInt(-5) result',DISP_E_OVERFLOW,VarUI8FromInt(-5,@lU8));
end;


initialization
  RegisterTest(TTestActiveXExports);
end.
