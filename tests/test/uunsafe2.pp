unit uunsafe2;

{$mode delphi}
{$modeswitch prefixedattributes}

interface

type
  IPing = interface
    ['{2B9C1D0E-5F6A-4B7C-8D9E-0A1B2C3D4E60}']
    function Ping: LongInt;
  end;

  TNoteAttribute = class(TCustomAttribute)
    constructor Create(const aText: AnsiString);
  end;

  THolder = class
  public
    Strong: IPing;
    [Unsafe] Loose: IPing;
    [Unsafe] Fixed: array[0..1] of IPing;
    [TNote('an attribute with an argument')] Noted: IPing;
    [TNote('and one beside Unsafe'), Unsafe] Both: IPing;
  end;

  TRec = record
    [Unsafe] Loose: IPing;
    Tail: IPing;
  end;

  TOnlyUnsafe = record
    [Unsafe] Loose: IPing;
  end;

implementation

constructor TNoteAttribute.Create(const aText: AnsiString);
begin
end;

end.
