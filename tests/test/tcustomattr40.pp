{ %FAIL }
{ %EXPECTMSGS=4052 }
program tcustomattr40;

{ a conversion that does not keep the address, here a truncation, makes
  TypeInfo no attribute argument }

{$mode delphi}
{$modeswitch prefixedattributes}

type
  PtrAttribute = class(TCustomAttribute)
  public
    P: Pointer;
    constructor Create(aP: Pointer);
  end;

  [Ptr(Pointer(Byte(PtrUInt(TypeInfo(LongInt)))))]
  TThing = class
  end;

constructor PtrAttribute.Create(aP: Pointer);
begin
  inherited Create;
  P := aP;
end;

begin
end.
