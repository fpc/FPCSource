unit utstrtobool;

{$mode objfpc}{$H+}

Interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  utrtl, utsettings, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  utrtl, utsettings, punit;
{$ENDIF FPC_DOTTEDUNITS}

Function TestStrToBool : TTestString;

var
  b : boolean;
  FS : TFormatSettings;

begin
  Result:='';
  if not TryStrToBool('true',b) then
    exit('Test 1');
  if not b then
    exit('Test 2');
  if not TryStrToBool('false',b) then
    exit('Test 3');
  if b then
    exit('Test 4');

  if not TryStrToBool('True',b) then
    exit('Test 5');
  if not b then
    exit('Test 6');
  if not TryStrToBool('False',b) then
    exit('Test 7');
  if b then
    exit('Test 8');

  if not TryStrToBool('truE',b) then
    exit('Test 9');
  if not b then
    exit('Test 10');
  if not TryStrToBool('falsE',b) then
    exit('Test 11');
  if b then
    exit('Test 12');

  if not TryStrToBool('TRUE',b) then
    exit('Test 13');
  if not b then
    exit('Test 14');
  if not TryStrToBool('FALSE',b) then
    exit('Test 15');
  if b then
    exit('Test 16');

  if not TryStrToBool('3.1415',b) then
    exit('Test 17');
  if not b then
    exit('Test 18');
  if not TryStrToBool('0.0',b) then
    exit('Test 19');
  if b then
    exit('Test 19');

  if TryStrToBool('',b) then
    exit('Test 20');

  if TryStrToBool('asdf',b) then
    exit('Test 21');


  b:=StrToBool('truE');
  if not b then
    exit('Test 22');
  b:=StrToBool('falsE');
  if b then
    exit('Test 23');

  if not(StrToBoolDef('',true)) then
    exit('Test 24');

  if StrToBoolDef('asdf',false) then
    exit('Test 25');

  if not TryStrToBool('1'#0'x',b) then
    exit('Number 1 ended by #0');
  if not b then
    exit('Value of number 1 ended by #0');
  if not TryStrToBool('0'#0'x',b) then
    exit('Number 0 ended by #0');
  if b then
    exit('Value of number 0 ended by #0');

  FS:=DefaultFormatSettings;
  FS.DecimalSeparator:=',';
  If Not TryStrToBool('1,2',B,FS) then
    Exit('test 26');

end;


procedure TestBoolStrs;

const
  SNo = 'N'#227'o';

var
  lTrue,lFalse : Array of String;
  lValue : Boolean;
  I : Integer;

begin
  AssertEquals('tw16848: Default name of False','False',BoolToStr(False,True));
  AssertEquals('tw16848: Default name of True','True',BoolToStr(True,True));
  SetLength(lTrue,Length(TrueBoolStrs));
  for I:=0 to High(lTrue) do
    lTrue[I]:=TrueBoolStrs[I];
  SetLength(lFalse,Length(FalseBoolStrs));
  for I:=0 to High(lFalse) do
    lFalse[I]:=FalseBoolStrs[I];
  SetLength(TrueBoolStrs,1);
  SetLength(FalseBoolStrs,1);
  try
    TrueBoolStrs[0]:='Sim';
    FalseBoolStrs[0]:=SNo;
    AssertEquals('tw16848: Changed name of False',SNo,BoolToStr(False,True));
    AssertEquals('tw16848: Changed name of True','Sim',BoolToStr(True,True));
    AssertFalse('tw16848: Value of changed False name',StrToBool(SNo));
    AssertTrue('tw16848: Value of changed True name',StrToBool('Sim'));
    AssertFalse('tw16848: Default name accepted after change',TryStrToBool('True',lValue));
  finally
    SetLength(TrueBoolStrs,Length(lTrue));
    for I:=0 to High(lTrue) do
      TrueBoolStrs[I]:=lTrue[I];
    SetLength(FalseBoolStrs,Length(lFalse));
    for I:=0 to High(lFalse) do
      FalseBoolStrs[I]:=lFalse[I];
  end;
end;


begin
  SysUtilsTest('TestStrToBool',@TestStrToBool);
  SysUtilsTest('BoolStrs',@TestBoolStrs);
end.
