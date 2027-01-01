{ %PUNIT }
{ Unit tests of rtl-unicode: UnicodeDisplayWidth and its use by UnicodeFormat, issue #41585,
  and on Linux NeedRTLAnsi of UTF8Utils with cwstring, issue #41586 }
program testrtlunicode;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
{$IFDEF UNIX}
  UnixApi.CWString,
{$ENDIF}
{$IFDEF LINUX}
  UTNeedRTLAnsi,
{$ENDIF}
  System.PUnit, System.SysUtils, System.Unicode.DisplayWidth;
{$ELSE FPC_DOTTEDUNITS}
uses
{$IFDEF UNIX}
  cwstring,
{$ENDIF}
{$IFDEF LINUX}
  UTNeedRTLAnsi,
{$ENDIF}
  punit, SysUtils, UnicodeDisplayWidth;
{$ENDIF FPC_DOTTEDUNITS}

const
  Combined: UnicodeString = 'e'#$0301;
  CJK: UnicodeString = #$4E2D#$6587;
  Face: UnicodeString = #$D83D#$DE00;
  Degree: UnicodeString = #$00B0;


// Checks the text that UnicodeFormat returns for aFormat and the argument aArg
procedure CheckFormat(const aMsg: AnsiString; const aFormat, aArg, aExpected: UnicodeString);

begin
  AssertEquals(aMsg,aExpected,UnicodeFormat(aFormat,[aArg]));
end;


Function TestWidth : TTestString;

begin
  Result:='';
  AssertEquals('Letter with combining accent',Int64(1),Int64(StringDisplayWidth(Combined)));
  AssertEquals('Two wide characters',Int64(4),Int64(StringDisplayWidth(CJK)));
  AssertEquals('Surrogate pair',Int64(2),Int64(StringDisplayWidth(Face)));
  AssertEquals('ASCII',Int64(3),Int64(StringDisplayWidth('abc')));
  AssertEquals('Empty string',Int64(0),Int64(StringDisplayWidth('')));
  AssertEquals('Grapheme cluster',Int64(1),Int64(ExtendedGraphemeClusterDisplayWidth(Combined)));
end;


Function TestFormat : TTestString;

begin
  Result:='';
  CheckFormat('Pad a combined letter','[%3t]',Combined,'[  '+Combined+']');
  CheckFormat('Cut after a combined letter','[%.1t]',Combined+'x','['+Combined+']');
  CheckFormat('Pad wide characters','[%6t]',CJK,'[  '+CJK+']');
  CheckFormat('Left align wide characters','[%-6t]',CJK,'['+CJK+'  ]');
  CheckFormat('Cut between wide characters','[%.3t]',CJK,'['+Copy(CJK,1,1)+']');
  CheckFormat('Cut before a wide character','[%.1t]',CJK,'[]');
  CheckFormat('Pad a surrogate pair','[%4t]',Face,'[  '+Face+']');
end;


Function TestAmbiguousWidth : TTestString;

begin
  Result:='';
  CheckFormat('Ambiguous character is narrow by default','[%3t]',Degree,'[  '+Degree+']');
  AmbiguousDisplayWidth:=2;
  try
    CheckFormat('Ambiguous character with AmbiguousDisplayWidth 2','[%3t]',Degree,'[ '+Degree+']');
  finally
    AmbiguousDisplayWidth:=1;
  end;
end;


{$IFDEF LINUX}
Function TestNeedRTLAnsi : TTestString;

begin
  Result:='';
  CheckNeedRTLAnsi('LC_ALL=C',True,['LC_ALL=C']);
  CheckNeedRTLAnsi('LC_ALL=C.UTF-8',False,['LC_ALL=C.UTF-8']);
  CheckNeedRTLAnsi('Empty environment',False,[]);
end;
{$ENDIF}


var
  Suite : PSuite;

begin
{$IFDEF LINUX}
  RunAsChild;
{$ENDIF}
  Suite:=AddSuite('UnicodeDisplayWidth');
  AddTest('Width',@TestWidth,Suite);
  AddTest('Format',@TestFormat,Suite);
  AddTest('AmbiguousWidth',@TestAmbiguousWidth,Suite);
{$IFDEF LINUX}
  Suite:=AddSuite('UTF8Utils');
  AddTest('NeedRTLAnsiCWString',@TestNeedRTLAnsi,Suite);
{$ENDIF}
  RunAllSysTests;
end.
