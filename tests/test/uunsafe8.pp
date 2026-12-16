unit uunsafe8;

{$mode delphi}
{$modeswitch prefixedattributes}

interface

type
  IPing = interface
    ['{4D1E3F20-7A8B-4C9D-AE0F-1B2C3D4E5F61}']
    function Ping: LongInt;
  end;

  TNoteAttribute = class(TCustomAttribute)
    constructor Create(const aText: AnsiString);
  end;

var
  uStrong: IPing;
  [TNote('kept'), Unsafe] uLoose: IPing;

procedure SetHere(const aValue: IPing);

implementation

constructor TNoteAttribute.Create(const aText: AnsiString);
begin
end;

procedure SetHere(const aValue: IPing);
begin
  uLoose := aValue;
end;

end.
