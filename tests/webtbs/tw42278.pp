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


begin
  TestDivMod(17,0,1);
  TestDivMod(0,0,3);
  TestDivMod(QWord($123456789A),0,5);
  WriteLn('ok');
end.
