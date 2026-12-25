{ %FAIL }

{ a constructor must not be accepted as the getter of a property }

program tw42084;

{$mode objfpc}

type
  TItem = class
    constructor Create;
    property Created: TItem read Create;
  end;

constructor TItem.Create;
begin
end;

begin
end.
