program tcustomattr44;

{ TypeInfo of a type declared inside an ordinary routine is an attribute
  argument like any other }

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  typinfo;

type
  InfoAttribute = class(TCustomAttribute)
  public
    Info: PTypeInfo;
    constructor Create(aInfo: PTypeInfo);
  end;

constructor InfoAttribute.Create(aInfo: PTypeInfo);
begin
  inherited Create;
  Info := aInfo;
end;

function Check: Boolean;
type
  TE = (eA, eB);
  [Info(TypeInfo(TE))]
  TTagged = record
    X: LongInt;
  end;
var
  lAttr: TCustomAttribute;
begin
  lAttr := GetAttribute(GetAttributeTable(TypeInfo(TTagged)), 0);
  Result := (lAttr is InfoAttribute) and (InfoAttribute(lAttr).Info = TypeInfo(TE));
  lAttr.Free;
end;

begin
  if not Check then
    Halt(1);
  writeln('ok');
end.
