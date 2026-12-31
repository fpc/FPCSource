{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ %SKIPTARGET=embedded,nativent,msdos,win16,macos,palmos }

program testrunner.rtlobjpas;

{$mode objfpc}{$H+}

{ Invoke needs a function call manager }
{$ifdef linux}
{$define useffi}
{$endif}

{$if defined(CPUX64) and defined(WINDOWS)}
{$define testinvoke}
{$define testimpl}
{$elseif defined(CPUI386)}
{$define testinvoke}
{$define testimpl}
{$else}
{$ifdef useffi}
{$define testinvoke}
{$define testimpl}
{$endif}
{$endif}

{$IF DEFINED(WINDOWS) or DEFINED(UNIX)}
{$DEFINE HAS_MONITOR}
{$ENDIF}

uses
{$ifdef unix}
  cthreads,
  cwstring,
{$endif}
{$ifdef wasi}
  unicodeducet, fpwidestring,
{$endif}
{$ifdef useffi}
  ffi.manager,
{$endif}
  consoletestrunner,
{$ifdef testinvoke}
  tests.rtti.invoke,
{$endif}
{$ifdef testimpl}
  tests.rtti.impl,
  tests.rtti.intercept,
{$endif}
  tests.rtti,
  tests.rtti.pools,
  tests.rtti.util,
  tests.rtti.value,
  tests.rtti.types,
  tests.rtti.attrtypes,
  tests.rtti.impltypes,
  tests.rtti.invoketypes,
  tests.rtti.&inherited,
  tests.rtti.declorder,
  tests.rtti.parent,
  tests.rtti.weak,
  utmathvectorbase,
  utcmatrix,
  utcpoint,
  utcvector,
  utcquaternion,
{$IFDEF HAS_MONITOR}
  utcfpmonitor, tests.rtti.attrtypes2,
{$ENDIF}
  utcStrUtils,
  utcWideStrUtils,
  utcVariants,
  utcVarArray,
  utcVarOps,
  utcVarConv,
{$IF DEFINED(WIN32) or DEFINED(WIN64)}
  utcVarSysConv,
{$ENDIF}
  utcfpmasks,
  utcDateUtils
  ;


var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application := TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'RTL-ObjPas unit tests';
  Application.Run;
  Application.Free;
end.
