{ %FAIL }
{ %EXPECTMSGS=4052 }
program tcustomattr33;

{ the address of a variable is no attribute argument (Delphi refuses it too) }

{$mode delphi}
{$modeswitch prefixedattributes}

var
  gVar: LongInt;

type
  PtrAttribute = class(TCustomAttribute)
  public
    P: Pointer;
    constructor Create(aP: Pointer);
  end;

  [Ptr(@gVar)]
  TThing = class
  end;

constructor PtrAttribute.Create(aP: Pointer);
begin
  inherited Create;
  P := aP;
end;

begin
end.
