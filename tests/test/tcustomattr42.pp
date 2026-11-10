{ %FAIL }
{ %EXPECTMSGS=4052 }
program tcustomattr42;

{ TypeInfo of a type declared inside a generic routine is no attribute
  argument: it is not known before the routine is specialized }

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

procedure G<T>;
type
  TE = (eA, eB);
  [Info(TypeInfo(TE))]
  TTagged = record
    X: LongInt;
  end;
begin
end;

begin
end.
