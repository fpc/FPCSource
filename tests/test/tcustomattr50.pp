{ %FAIL }
{ %EXPECTMSGS=4052 }
program tcustomattr50;

{ TypeInfo of a generic's type parameter is no attribute argument: the type
  is not known before specialization (Delphi refuses it too) }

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

  TGen<T> = class
  public
    [Info(TypeInfo(T))]
    procedure M;
  end;

constructor InfoAttribute.Create(aInfo: PTypeInfo);
begin
  inherited Create;
  Info := aInfo;
end;

procedure TGen<T>.M;
begin
end;

begin
end.
