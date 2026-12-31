{ %CPU=i386 }
{ %OPT=-O2 -Op80386 }
program tw34051;

{$mode objfpc}

type
  TItem = object
    Name: AnsiString;
    Count: LongInt;
    Targets: array of LongInt;
  end;

  TList = class
    Items: array[0..3] of TItem;
    procedure Check;
  end;

procedure TList.Check;
var
  Item: TItem;
  i: LongInt;
begin
  for i := 0 to High(Items) do
    SetLength(Items[i].Targets, 10 + i);
  i := 0;
  for Item in Items do
  begin
    if Length(Item.Targets) <> 10 + i then
      Halt(i + 1);
    Inc(i);
  end;
end;

var
  List: TList;
begin
  List := TList.Create;
  List.Check;
  List.Free;
end.
