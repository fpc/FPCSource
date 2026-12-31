{ Tests of StrToInt and TryStrToInt. }
unit utstrtoint;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

// Checks that aText converts to aExpected
procedure CheckValue(const aText : String; aExpected : Integer);

var
  lValue : Integer;

begin
  AssertEquals('StrToInt of "'+aText+'"',aExpected,StrToInt(aText));
  AssertTrue('TryStrToInt of "'+aText+'"',TryStrToInt(aText,lValue) and (lValue=aExpected));
end;


// Checks that aText is no integer
procedure CheckInvalid(const aText : String);

var
  lError : String;
  lValue : Integer;

begin
  lError:='';
  try
    StrToInt(aText);
  except
    on E : Exception do
      lError:=E.ClassName;
  end;
  AssertEquals('Exception for "'+aText+'"','EConvertError',lError);
  AssertFalse('TryStrToInt of "'+aText+'"',TryStrToInt(aText,lValue));
end;


procedure TestDecimal;

var
  I,lValue : Integer;

begin
  CheckValue('92',92);
  CheckValue('1',1);
  CheckValue('10',10);
  CheckValue('210',210);
  CheckValue('3210',3210);
  CheckValue('43210',43210);
  CheckValue('543210',543210);
  CheckValue('6543210',6543210);
  CheckValue('76543210',76543210);
  CheckValue('876543210',876543210);
  CheckValue('2147483647',MaxInt);
  CheckValue('-1',-1);
  CheckValue('-10',-10);
  CheckValue('-210',-210);
  CheckValue('-3210',-3210);
  CheckValue('-43210',-43210);
  CheckValue('-543210',-543210);
  CheckValue('-6543210',-6543210);
  CheckValue('-76543210',-76543210);
  CheckValue('-876543210',-876543210);
  CheckValue('-2147483648',Low(Integer));
  CheckValue('            -10',-10);
  CheckValue(' 3210',3210);
  CheckValue('  43210',43210);
  CheckValue('   543210',543210);
  CheckValue('    6543210',6543210);
  CheckValue('                                                       76543210',76543210);
  for I:=-20000 to 20000 do
    CheckValue(IntToStr(I),I);
  for I:=1 to 20000 do
    begin
    lValue:=Random(MaxInt);
    CheckValue(IntToStr(lValue),lValue);
    CheckValue(IntToStr(-lValue),-lValue);
    end;
end;


procedure TestHexadecimal;

const
  Prefixes : Array[0..4] of String = ('$','0x','x','X','0X');

var
  I,J : Integer;

begin
  CheckValue('$1E',30);
  CheckValue('-$1E',-30);
  CheckValue('0x1E',30);
  CheckValue('-0x1E',-30);
  CheckValue('x1E',30);
  CheckValue('-x1E',-30);
  CheckValue('$1e',30);
  for J:=0 to High(Prefixes) do
    for I:=-22356 to 23457 do
      CheckValue(Prefixes[J]+IntToHex(I,1),I);
end;


procedure TestInvalid;

var
  I : Integer;
  lText : String;

begin
  CheckInvalid('');
  CheckInvalid(#0);
  for I:=1 to 1000 do
    begin
    CheckInvalid(IntToStr(Int64(MaxInt)+I));
    CheckInvalid(IntToStr(Int64(Low(Integer))-I));
    end;
  lText:=StringOfChar('1',1);
  PSizeInt(Pointer(lText)-SizeOf(SizeInt))^:=0;
  CheckInvalid(lText);
end;


procedure TestFirstCharacter;

var
  I,J,lValue : Integer;
  lZeroes,lText : String;

begin
  lZeroes:='';
  for I:=1 to 12 do
    begin
    for J:=0 to 255 do
      begin
      lText:=Char(J)+lZeroes;
      if TryStrToInt(lText,lValue) then
        CheckValue(lText,lValue)
      else
        CheckInvalid(lText);
      end;
    lZeroes:=lZeroes+'0';
    end;
end;


procedure TestNullCharacter;

begin
  CheckValue('0'#0,0);
  CheckValue('10'#0,10);
  CheckValue('210'#0,210);
  CheckValue('3210'#0'ABFG',3210);
  CheckValue('43210'#0'12',43210);
  CheckValue('-543210'#0,-543210);
  CheckValue('6543210'#0,6543210);
  CheckValue('76543210'#0,76543210);
  CheckValue('-876543210'#0,-876543210);
  CheckValue('2147483647'#0,MaxInt);
end;


begin
  SysUtilsTest('StrToIntDecimal',@TestDecimal);
  SysUtilsTest('StrToIntHexadecimal',@TestHexadecimal);
  SysUtilsTest('StrToIntInvalid',@TestInvalid);
  SysUtilsTest('StrToIntFirstCharacter',@TestFirstCharacter);
  SysUtilsTest('StrToIntNullCharacter',@TestNullCharacter);
end.
