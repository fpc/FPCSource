{ %FAIL }
{ %EXPECTMSGS=4052 }
program tcustomattr46;

{ a nil converted to a static array is no attribute argument: the argument
  data holds a nil only as a pointer }

{$mode delphi}
{$modeswitch prefixedattributes}

type
  TFour = array[0..3] of Byte;

  FourAttribute = class(TCustomAttribute)
  public
    F: TFour;
    constructor Create(const aF: TFour);
  end;

  [Four(TFour(PByte(nil)))]
  TThing = class
  end;

constructor FourAttribute.Create(const aF: TFour);
begin
  inherited Create;
  F := aF;
end;

begin
end.
