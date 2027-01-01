{ an inferred "for var ... in" takes an enumerator operator as the typed loop does: first, chosen by
  its parameter, with the type of its Current; also before a class's own GetEnumerator }
program tinlvar19;

{$mode objfpc}
{$modeswitch inlinevars}

uses
  typinfo;

type
  TIntEnum = class
    stop: boolean;
    F: Integer;
    function MoveNext: Boolean;
    property Current: Integer read F;
  end;

  TStrEnum = class
    stop: boolean;
    F: string;
    function MoveNext: Boolean;
    property Current: string read F;
  end;

  Twice = type Integer;

  TBag = class
    function GetEnumerator: TIntEnum;
  end;

function TIntEnum.MoveNext: Boolean;
begin
  Result := not stop;
  stop := true;
end;

function TStrEnum.MoveNext: Boolean;
begin
  Result := not stop;
  stop := true;
end;

function TBag.GetEnumerator: TIntEnum;
begin
  Result := TIntEnum.Create;
  Result.F := 7;
end;

operator enumerator(a: Twice): TIntEnum;
begin
  Result := TIntEnum.Create;
  Result.F := a * 2;
end;

operator enumerator(a: TBag): TStrEnum;
begin
  Result := TStrEnum.Create;
  Result.F := 'op';
end;

var
  failed: Boolean;
  n: Integer;
  bag: TBag;

procedure Check(aOk: Boolean; const aRow: string);
begin
  if not aOk then
    begin
      writeln('failed: ', aRow);
      failed := true;
    end;
end;

begin
  failed := false;
  n := 0;
  for var j in Twice(1) do
    begin
      Check(TypeInfo(j) = TypeInfo(Integer), 'the type of an operator''s Current');
      Check(j = 2, 'the value from the operator');
      inc(n);
    end;
  Check(n = 1, 'the operator''s loop ran once');
  bag := TBag.Create;
  n := 0;
  for var s in bag do
    begin
      Check(TypeInfo(s) = TypeInfo(string), 'an operator before the class''s own enumerator');
      Check(s = 'op', 'the value from the operator, not GetEnumerator');
      inc(n);
    end;
  Check(n = 1, 'the bag''s loop ran once');
  bag.Free;
  if failed then
    halt(1);
  writeln('ok');
end.
