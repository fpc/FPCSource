{ %norun }
{ Tests for TRegexEngine of unit regex and its oldregexpr wrapper }
unit TCRegex;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, regex, oldregexpr;

type

  { TTestRegexEngine }

  TTestRegexEngine = class(TTestCase)
  published
    // Matches a pattern with a repeated any-character against a string without the final character.
    procedure TestNoMatchAfterRepeat;
    // Replaces all matches with oldregexpr, reusing the engine for several inputs.
    procedure TestOldRegExprReplaceAll;
  end;

implementation

procedure TTestRegexEngine.TestNoMatchAfterRepeat;

var
  lEngine: TRegexEngine;
  lErrorPos, lMatchPos, lOffset: Integer;
  lErrorCode: TRegexError;

begin
  lEngine:=TRegexEngine.Create('as.*0');
  try
    AssertTrue('Parse', lEngine.Parse(lErrorPos, lErrorCode));
    lOffset:=1;
    AssertFalse('Match', lEngine.MatchString('ascii_lf1', lMatchPos, lOffset));
  finally
    lEngine.Free;
  end;
end;


procedure TTestRegexEngine.TestOldRegExprReplaceAll;

var
  lEngine: TRegExprEngine;
  lDest: AnsiString;

begin
  lEngine:=nil;
  try
    AssertTrue('Generate engine', GenerateRegExprEngine('foo', [], lEngine));
    AssertEquals('Count at start', 1, RegExprReplaceAll(lEngine, 'foo bur a', '@', lDest));
    AssertEquals('Result at start', '@ bur a', lDest);
    AssertEquals('Count after first character', 1, RegExprReplaceAll(lEngine, 'xfoo bur a', '@', lDest));
    AssertEquals('Result after first character', 'x@ bur a', lDest);
    AssertEquals('Count at start again', 1, RegExprReplaceAll(lEngine, 'foo bur a', '@', lDest));
    AssertEquals('Result at start again', '@ bur a', lDest);
  finally
    DestroyRegExprEngine(lEngine);
  end;
end;


initialization
  RegisterTest(TTestRegexEngine);
end.
