{ inline variables in mode objfpc: a string constant infers ShortString under {$H-} and
  AnsiString under {$H+}, a char constant AnsiChar, an integer constant LongInt }
program tinlvar6;

{$mode objfpc}
{$modeswitch inlinevars}
{$modeswitch implicitfunctionspecialization}

uses
  TypInfo;

generic function TI<T>(const aValue: T): PTypeInfo;
begin
  Result := TypeInfo(T);
end;

procedure Check(aOk: Boolean; aCode: Integer);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

{$H-}
procedure ShortStrings;
begin
  var S := 'abc';
  Check(TI(S) = TypeInfo(ShortString), 1);
  var S2 := 'a' + 'b';
  Check(TI(S2) = TypeInfo(ShortString), 2);
  var C := 'a';
  Check(TI(C) = TypeInfo(AnsiChar), 3);
  var N := 0;
  for var Ch in S do
    begin
      Check(TI(Ch) = TypeInfo(AnsiChar), 4);
      Inc(N);
    end;
  Check(N = 3, 5);
end;

{$H+}
procedure AnsiStrings;
begin
  var S := 'abc';
  Check(TI(S) = TypeInfo(AnsiString), 11);
  var C := 'a';
  Check(TI(C) = TypeInfo(AnsiChar), 12);
  var I := 5;
  Check(TI(I) = TypeInfo(LongInt), 13);
  var B := 3000000000;
  Check(TI(B) = TypeInfo(Cardinal), 14);
  var S2 := 'a' + 'b';
  Check(TI(S2) = TypeInfo(AnsiString), 15);
end;

{ a variable of a string constant's own array type stays an array: only a string constant,
  and a statement expression of string constants, infers a string }
procedure ConstStringArray;
var
  A: type of 'abc';
begin
  A := 'abc';
  var B := A;
  Check((SizeOf(B) = 3) and (B[0] = 'a') and (B[2] = 'c'), 16);
end;

begin
  ShortStrings;
  AnsiStrings;
  ConstStringArray;
  Writeln('ok');
end.
