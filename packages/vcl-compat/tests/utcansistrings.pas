unit utcansistrings;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, system.ansistrings;

type

  { TTestAnsiStrings }

  TTestAnsiStrings = class(TTestCase)
  published
    procedure TestStrPas;
  end;

implementation

procedure TTestAnsiStrings.TestStrPas;
var
  Buf: array[0..7] of AnsiChar;
begin
  Buf := 'abc'#0'def';
  AssertEquals('text', 'abc', system.ansistrings.StrPas(@Buf[0]));
  AssertEquals('empty', '', system.ansistrings.StrPas(@Buf[3]));
  AssertEquals('nil', '', system.ansistrings.StrPas(nil));
end;

initialization
  RegisterTest(TTestAnsiStrings);
end.
