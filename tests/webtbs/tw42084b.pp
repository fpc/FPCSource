{ methods which are not constructors or destructors stay valid property accessors }

program tw42084b;

{$mode objfpc}

type
  TItem = class
  private
    FValue: LongInt;
    class var FTotal: LongInt;
    function GetValue: LongInt; virtual;
    procedure SetValue(AValue: LongInt); virtual;
    function GetShifted(AIndex: LongInt): LongInt;
    class function GetTotal: LongInt; static;
    class procedure SetTotal(AValue: LongInt); static;
  public
    function Clone: TItem;
    property Value: LongInt read GetValue write SetValue;
    property Shifted[AIndex: LongInt]: LongInt read GetShifted;
    property Copied: TItem read Clone;
    class property Total: LongInt read GetTotal write SetTotal;
  end;

function TItem.GetValue: LongInt;
begin
  Result := FValue;
end;

procedure TItem.SetValue(AValue: LongInt);
begin
  FValue := AValue;
end;

function TItem.GetShifted(AIndex: LongInt): LongInt;
begin
  Result := FValue + AIndex;
end;

class function TItem.GetTotal: LongInt;
begin
  Result := FTotal;
end;

class procedure TItem.SetTotal(AValue: LongInt);
begin
  FTotal := AValue;
end;

function TItem.Clone: TItem;
begin
  Result := TItem.Create;
  Result.FValue := FValue;
end;

var
  GItem: TItem;
  GCopy: TItem;
begin
  GItem := TItem.Create;
  GItem.Value := 3;
  TItem.Total := 7;
  GCopy := GItem.Copied;
  if (GItem.Value <> 3) or (GItem.Shifted[2] <> 5) or (TItem.Total <> 7) or (GCopy.Value <> 3) then
    Halt(1);
  GCopy.Free;
  GItem.Free;
end.
