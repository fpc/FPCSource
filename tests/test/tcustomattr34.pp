{ %FAIL }
{ %EXPECTMSGS=4052 }
program tcustomattr34;

{ a class reference is an attribute argument only for a class reference
  parameter, not for a pointer (Delphi refuses it too) }

{$mode delphi}
{$modeswitch prefixedattributes}

type
  PtrAttribute = class(TCustomAttribute)
  public
    P: Pointer;
    constructor Create(aP: Pointer);
  end;

  TEvent = class
  end;

  [Ptr(TEvent)]
  TThing = class
  end;

constructor PtrAttribute.Create(aP: Pointer);
begin
  inherited Create;
  P := aP;
end;

begin
end.
