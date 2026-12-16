unit ucustomattr52a;

{$mode delphi}

interface

type
  TOldAttribute = class(TCustomAttribute)
  public
    constructor Create; deprecated;
  end;

  { the use in the attribute is the only one, and it is not reported here; a
    specialization must not report it again: the body the specializations replay is
    compiled with the warning on (tcustomattr52 has -Sew) }
{$push}
{$warn SYMBOL_DEPRECATED off}
  [TOld]
{$pop}
  TOldBox<T> = class
  end;

implementation

constructor TOldAttribute.Create;
begin
  inherited Create;
end;

end.
