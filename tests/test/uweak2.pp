unit uweak2;

{$mode delphi}
{$modeswitch prefixedattributes}

interface

type
  IPing = interface
    ['{6E0C4A52-91D3-4F7B-A8C5-2D3E4F5A6B02}']
    function Ping: LongInt;
  end;

  TNoteAttribute = class(TCustomAttribute)
    constructor Create(const aText: AnsiString);
  end;

  THolder = class
  public
    Strong: IPing;
    [Weak] Faint: IPing;
    [TNote('an attribute with an argument')] Noted: IPing;
    [TNote('and one beside Weak'), Weak] Both: IPing;
  end;

implementation

constructor TNoteAttribute.Create(const aText: AnsiString);
begin
end;

end.
