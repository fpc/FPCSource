program tcustomattr35;

{ TypeInfo of a class as the argument for a class reference parameter of an
  attribute's constructor passes the class, as Delphi does }

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  typinfo;

type
  TEvent = class
  end;

  KlassAttribute = class(TCustomAttribute)
  public
    Cls: TClass;
    constructor Create(aClass: TClass);
  end;

  [Klass(TypeInfo(TEvent))]
  TThing = class
  end;

  [Klass(TEvent)]
  TOther = class
  end;

constructor KlassAttribute.Create(aClass: TClass);
begin
  inherited Create;
  Cls := aClass;
end;

function OnlyAttribute(aInfo: Pointer; aError: Integer): TCustomAttribute;
var
  lTable: PAttributeTable;
begin
  lTable := GetAttributeTable(aInfo);
  if not Assigned(lTable) or (lTable^.AttributeCount <> 1) then
    Halt(aError);
  Result := GetAttribute(lTable, 0);
  if not Assigned(Result) then
    Halt(aError + 1);
end;

var
  gAttr: TCustomAttribute;
begin
  gAttr := OnlyAttribute(TThing.ClassInfo, 1);
  if (gAttr as KlassAttribute).Cls <> TEvent then
    Halt(3);
  gAttr.Free;
  gAttr := OnlyAttribute(TOther.ClassInfo, 4);
  if (gAttr as KlassAttribute).Cls <> TEvent then
    Halt(6);
  gAttr.Free;
  Writeln('ok');
end.
