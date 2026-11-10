{ %FAIL }
{ %EXPECTMSGS=3351 }
program tcustomattr38;

{ an attribute in a variant part that no field follows is bound to nothing }

{$mode delphi}
{$modeswitch prefixedattributes}

type
  MarkAttribute = class(TCustomAttribute)
  public
    constructor Create;
  end;

  TRec = record
    case LongInt of
      0: (A: LongInt; [Mark]);
      1: (B: Single);
  end;

constructor MarkAttribute.Create;
begin
  inherited Create;
end;

begin
end.
