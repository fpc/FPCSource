{ Tests of GetOpts. The options are parsed in a second run of the test program. }
unit utgetopts;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl, System.GetOpts;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl, getopts;
{$ENDIF FPC_DOTTEDUNITS}

const
  // First argument of a run that parses options
  ParseMarker = 'getopts-parse';

// Parses the options on the command line: the short options, the numbers of the long options, and the other arguments
function ParseOptions: string;

var
  lOptions: array[1..3] of TOption;
  lIndex: LongInt;
  lOption: AnsiChar;
  I: Integer;

begin
  Result:='';
  lOptions[1].SetOption('log',Required_Argument);
  lOptions[2].SetOption('debug');
  lOptions[3].SetOption('');
  OptErr:=False;
  lIndex:=0;
  repeat
    lOption:=GetLongOpts('l:d',@lOptions[1],lIndex);
    case lOption of
      EndOfOptions: ;
      #0: Result:=Result+IntToStr(lIndex);
    else
      Result:=Result+string(lOption);
    end;
    if lOption<>EndOfOptions then
      begin
      if OptArg<>'' then
        Result:=Result+':'+string(OptArg);
      Result:=Result+',';
      end;
  until lOption=EndOfOptions;
  // The marker and the expected result are the first two other arguments
  for I:=OptInd+2 to ParamCount do
    Result:=Result+'+'+ParamStr(I);
end;


// Returns whether the program runs to parse options
function IsParseRun: Boolean;

begin
  Result:=ParamStr(1)=ParseMarker;
end;


// Returns whether the parsed options are as expected
function CheckParsedOptions: Boolean;

var
  lExpected, lActual: string;

begin
  lExpected:=ParamStr(2);
  lActual:=ParseOptions;
  Result:=lActual=lExpected;
  if not Result then
    Writeln('Parsed options: ',lActual,', expected: ',lExpected);
end;


// Runs the program with aArguments and checks the options that it parses
procedure CheckOptions(const aName, aExpected: string; const aArguments: array of string);

var
  lArguments: array of RawByteString;
  I: Integer;

begin
  SetLength(lArguments,Length(aArguments)+2);
  lArguments[0]:=ParseMarker;
  lArguments[1]:=RawByteString(aExpected);
  for I:=0 to High(aArguments) do
    lArguments[I+2]:=RawByteString(aArguments[I]);
  AssertEquals(aName,0,ExecuteProcess(RawByteString(ParamStr(0)),lArguments));
end;


Function TestGetLongOpts : TTestString;

begin
  Result:='';
  CheckOptions('Long options','1:test.log,2,',['--log','test.log','--debug']);
  CheckOptions('Long option with = and a value','1:test.log,',['--log=test.log']);
  CheckOptions('Short options','l:test.log,d,',['-l','test.log','-d']);
  CheckOptions('Short option with a value in the same argument','l:test.log,',['-ltest.log']);
  CheckOptions('Short options in one argument','d,l:test.log,',['-dl','test.log']);
  CheckOptions('Other arguments between options','2,1:test.log,+first+second',['--debug','first','--log','test.log','second']);
  CheckOptions('Arguments after --','d,+-l+--debug',['-d','--','-l','--debug']);
  CheckOptions('Unknown options','?,?,d,',['--unknown','-x','-d']);
  CheckOptions('Long option without its value','?,',['--log']);
end;


initialization
  if IsParseRun then
    Halt(Ord(not CheckParsedOptions));
  AddTest('GetLongOpts',@TestGetLongOpts,EnsureSuite('GetOpts'));
end.
