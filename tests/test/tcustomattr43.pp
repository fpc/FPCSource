{ %FAIL }
{ %EXPECTMSGS=4052 }
program tcustomattr43;

{ TypeInfo of a type declared in a routine nested in a generic method is no
  attribute argument: it is not known before the method is specialized }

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

  TOuter = class
  public
    procedure G<T>;
  end;

constructor InfoAttribute.Create(aInfo: PTypeInfo);
begin
  inherited Create;
  Info := aInfo;
end;

procedure TOuter.G<T>;

  procedure Nested;
  type
    TE = (eA, eB);
    [Info(TypeInfo(TE))]
    TTagged = record
      X: LongInt;
    end;
  begin
  end;

begin
  Nested;
end;

begin
end.
