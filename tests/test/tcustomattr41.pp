{ %FAIL }
{ %EXPECTMSGS=4052 }
program tcustomattr41;

{ TypeInfo of a type declared inside a generic is no attribute argument: it
  is not known before the generic is specialized (Delphi refuses it too) }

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
    type
      TE = (eA, eB);
  public
    [Info(TypeInfo(TE))]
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
