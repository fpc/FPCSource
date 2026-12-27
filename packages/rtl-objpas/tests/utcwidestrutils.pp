unit utcwidestrutils;

{$mode ObjFPC}{$H+}

interface

uses
  widestrutils, fpcunit, testregistry;

Type

  { TTestWideStrUtils }

  TTestWideStrUtils = class(TTestCase)
  Private
    procedure CheckPLCopy(const aSource: UnicodeString; aMaxLen: Integer; const aExpected: UnicodeString; const aMessage: string);
  Published
    procedure TestWStrPLCopy;
  end;

implementation

{ TTestWideStrUtils }

procedure TTestWideStrUtils.CheckPLCopy(const aSource: UnicodeString; aMaxLen: Integer; const aExpected: UnicodeString; const aMessage: string);

var
  lBuffer: array[0..9] of WideChar;
  I: Integer;

begin
  for I:=0 to High(lBuffer) do
    lBuffer[I]:='#';
  AssertTrue(aMessage+': returns the destination',WStrPLCopy(@lBuffer[0],aSource,aMaxLen)=PWideChar(@lBuffer[0]));
  for I:=1 to Length(aExpected) do
    AssertEquals(aMessage+': copied character',Ord(aExpected[I]),Ord(lBuffer[I-1]));
  AssertEquals(aMessage+': terminator',0,Ord(lBuffer[Length(aExpected)]));
  AssertEquals(aMessage+': character after the terminator is unchanged',Ord('#'),Ord(lBuffer[Length(aExpected)+1]));
end;


procedure TTestWideStrUtils.TestWStrPLCopy;

begin
  CheckPLCopy('abcdef',3,'abc','longer source');
  CheckPLCopy('ab',5,'ab','shorter source');
  CheckPLCopy('',5,'','empty source');
  CheckPLCopy('ab',0,'','no characters');
end;


initialization
  RegisterTest(TTestWideStrUtils);
end.
