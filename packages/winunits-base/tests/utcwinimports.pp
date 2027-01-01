{ Imported routines of CommDlg and ActiveX, issues #1808 and #3820 }
unit UTCWinImports;

{$mode objfpc}{$H+}

interface

uses
  Windows, CommDlg, ActiveX, fpcunit, testregistry;

type

  { TTestWinImports }

  TTestWinImports = class(TTestCase)
  published
    // CommDlgExtendedError returns 0 when no dialog was shown.
    procedure TestCommDlgExtendedError;
    // OleInitialize succeeds and OleUninitialize can be called after it.
    procedure TestOleInitialize;
  end;

implementation

procedure TTestWinImports.TestCommDlgExtendedError;

begin
  AssertEquals('No dialog error',Int64(0),Int64(CommDlgExtendedError));
end;


procedure TTestWinImports.TestOleInitialize;

var
  lResult: HResult;

begin
  lResult:=OleInitialize(nil);
  AssertTrue('OleInitialize succeeds',Succeeded(lResult));
  OleUninitialize;
end;


initialization
  RegisterTest(TTestWinImports);
end.
