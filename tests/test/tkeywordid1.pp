{ In Delphi, a reserved word is an identifier behind the name of a type or a unit }
program tkeywordid1;

{$mode delphi}

type
  TKind = (kOne, &Set, &Nil, &In, &Div, &As);
  TSubKind = TKind.Set .. TKind.In;

  TWords = class
  public const
    &Function = 7;
  public class var
    &Var: Integer;
    &Begin: PInteger;
  public
    class function &Unit: Integer; static;
  end;

  TRec = record
  public const
    &End = 4;
  public type
    &Type = Integer;
  end;

  TOuter = class
  public type
    TInner = record
    public const
      &End = 8;
    public type
      &Type = Int64;
    end;
  end;

  TAlias = TOuter.TInner.Type;

  THold<T> = class
  public const
    &End = SizeOf(T);
  public
    Field: TRec.Type;
    class function Get: Integer; static;
  end;

  TFunc = function: Integer;

const
  KindSet = Ord(TKind.Set) + 1;
  Kinds: set of TKind = [TKind.Set, TKind.In .. TKind.As];

var
  &Type, &String: Integer;

class function TWords.&Unit: Integer;
begin
  Result := 5;
end;

class function THold<T>.Get: Integer;
begin
  { read again when the generic is specialized }
  Result := THold<T>.End + TRec.End + TWords.Begin^;
end;

var
  Kind: TKind;
  Rec: TRec.Type;
  Func: TFunc;
  { a type of the unit System, but no identifier in it }
  Text: System.String;
begin
  if (Ord(TKind.Nil) <> 2) or (KindSet <> 2) or not (TKind.Div in Kinds) or (TKind.Nil in Kinds) then
    Halt(1);
  Kind := TKind.As;
  case Kind of
    TKind.Set: Halt(2);
    TKind.As: ;
  else
    Halt(3);
  end;
  TWords.Var := 3;
  if TWords.Function + TWords.Unit + TWords.Var <> 15 then
    Halt(4);
  Func := @TWords.Unit;
  if Func <> 5 then
    Halt(5);
  Rec := TRec.End;
  if Rec <> 4 then
    Halt(6);
  if (TOuter.TInner.End <> 8) or (SizeOf(TAlias) <> 8) then
    Halt(7);
  tkeywordid1.Type := 9;
  tkeywordid1.String := 10;
  if (&Type <> 9) or (&String <> 10) then
    Halt(9);
  { a caret behind the word }
  TWords.Begin := @&Type;
  TWords.Begin^ := 20;
  if &Type <> 20 then
    Halt(12);
  if (THold<Int64>.End <> 8) or (THold<Word>.Get <> 26) then
    Halt(8);
  Text := 'abc';
  if (Text <> 'abc') or (TypeInfo(System.String) <> TypeInfo(string)) then
    Halt(10);
  if (Ord(Low(TSubKind)) <> 1) or (Ord(High(TSubKind)) <> 3) then
    Halt(11);
  WriteLn('ok');
end.
