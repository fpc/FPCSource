{ a published section in a class compiled without $M+ enables RTTI for it }
program tw25058;

{$mode delphi}

uses
  TypInfo;

type
  TBase = class
  private
    FValue: Integer;
  published
    FObj: TObject;
    procedure DoIt;
    property Value: Integer read FValue write FValue;
  end;

  TChild = class(TBase)
  private
    FName: String;
  published
    procedure DoChild;
    property Name: String read FName write FName;
  end;

  TNoPublished = class
  private
    FValue: Integer;
  public
    property Value: Integer read FValue write FValue;
  end;

  TGen<T> = class
  private
    FData: T;
  published
    procedure DoGen;
    property Data: T read FData write FData;
  end;

  TGenInt = TGen<Integer>;

procedure TBase.DoIt;
begin
end;


procedure TChild.DoChild;
begin
end;


procedure TGen<T>.DoGen;
begin
end;


var
  b: TBase;
  c: TChild;
  g: TGenInt;
begin
  if GetPropInfo(TNoPublished,'Value')<>nil then
    Halt(1);
  if GetPropInfo(TBase,'Value')=nil then
    Halt(2);
  if GetPropInfo(TChild,'Value')=nil then
    Halt(3);
  if GetPropInfo(TChild,'Name')=nil then
    Halt(4);
  if GetPropInfo(TGenInt,'Data')=nil then
    Halt(5);
  if TBase.MethodAddress('DoIt')=nil then
    Halt(6);
  if TChild.MethodAddress('DoIt')=nil then
    Halt(7);
  if TChild.MethodAddress('DoChild')=nil then
    Halt(8);
  if TGenInt.MethodAddress('DoGen')=nil then
    Halt(9);
  b:=TBase.Create;
  if b.FieldAddress('FObj')<>@b.FObj then
    Halt(10);
  SetOrdProp(b,'Value',42);
  if b.Value<>42 then
    Halt(11);
  b.Free;
  c:=TChild.Create;
  if c.FieldAddress('FObj')<>@c.FObj then
    Halt(12);
  SetStrProp(c,'Name','abc');
  if c.Name<>'abc' then
    Halt(13);
  c.Free;
  g:=TGenInt.Create;
  SetOrdProp(g,'Data',7);
  if g.Data<>7 then
    Halt(14);
  g.Free;
  WriteLn('ok');
end.
