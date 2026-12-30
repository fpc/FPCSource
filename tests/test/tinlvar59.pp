{ custom attributes on inline variables: typed, inferred, several names, several attributes }
program tinlvar59;

{$mode objfpc}{$H+}
{$modeswitch inlinevars}
{$modeswitch prefixedattributes}

type
  TMyAttribute = class(TCustomAttribute)
  end;

  TNameAttribute = class(TCustomAttribute)
    constructor Create(const aName: string);
  end;

constructor TNameAttribute.Create(const aName: string);
begin
end;

procedure Check(aCode: Integer; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

procedure Test;
begin
  var [TMy] lTyped: LongInt;
  lTyped := 1;
  Check(1, lTyped = 1);
  var [TMyAttribute] lInit: LongInt := 2;
  Check(2, lInit = 2);
  var [TMy] lInferred := 'abc';
  Check(3, lInferred = 'abc');
  var [TName('foo')] lOne, lTwo: string;
  Check(4, (lOne = '') and (lTwo = ''));
  var [TMy, TName('foo')] lList := 5;
  Check(5, lList = 5);
  var [TMy] [TName('foo')] lGroups := 6;
  Check(6, lGroups = 6);
end;

begin
  Test;
  { in the main block, where an inline variable is static }
  var [TName('main')] lMain := 7;
  Check(7, lMain = 7);
end.
