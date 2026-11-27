{ %FAIL }

{ a destructor must not be accepted as the setter of a property }

program tw42084a;

{$mode delphi}

type
  TItem = class
    destructor Destroy(AValue: LongInt);
    property Value: LongInt write Destroy;
  end;

destructor TItem.Destroy(AValue: LongInt);
begin
end;

begin
end.
