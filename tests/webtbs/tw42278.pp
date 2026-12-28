{ QWord division and modulo by zero raise EDivByZero }
program tw42278;

{$mode objfpc}

uses SysUtils;

procedure TestDivMod(aValue, aDivisor : QWord; aErrorBase : Integer);

var
  lResult : QWord;
  lRaised : Boolean;

begin
  lRaised:=False;
  try
    lResult:=aValue div aDivisor;
    WriteLn(aValue,' div ',aDivisor,' = ',lResult);
  except
    on E : EDivByZero do
      lRaised:=True;
  end;
  if not lRaised then
    Halt(aErrorBase);
  lRaised:=False;
  try
    lResult:=aValue mod aDivisor;
    WriteLn(aValue,' mod ',aDivisor,' = ',lResult);
  except
    on E : EDivByZero do
      lRaised:=True;
  end;
  if not lRaised then
    Halt(aErrorBase+1);
end;


{ The divisor is the lower half of a value that is not zero }
procedure TestDivLower(aValue : LongWord; aDivisor : QWord; aError : Integer);

var
  lResult : LongWord;
  lRaised : Boolean;

begin
  lRaised:=False;
  try
    lResult:=aValue div LongWord(aDivisor or QWord($100000000));
    WriteLn(aValue,' div ',aDivisor,' = ',lResult);
  except
    on E : EDivByZero do
      lRaised:=True;
  end;
  if not lRaised then
    Halt(aError);
  lRaised:=False;
  try
    lResult:=aValue mod LongWord(aDivisor or QWord($100000000));
    WriteLn(aValue,' mod ',aDivisor,' = ',lResult);
  except
    on E : EDivByZero do
      lRaised:=True;
  end;
  if not lRaised then
    Halt(aError+1);
end;


begin
  TestDivMod(17,0,1);
  TestDivLower(17,0,7);
  TestDivMod(0,0,3);
  TestDivMod(QWord($123456789A),0,5);
  WriteLn('ok');
end.
