{ %RECOMPILE }
{ operators in the active helper of a record, which is in another unit }
program thlp50;

{$mode delphi}

uses
  uhlp50;

procedure Check(aGot, aWant: Integer; aCode: Integer);
begin
  if aGot <> aWant then
    begin
      Writeln(aCode, ': ', aGot, ' instead of ', aWant);
      Halt(aCode);
    end;
end;

function Value(const a: TA): Integer;
begin
  Result := a.v;
end;

procedure First;
var
  a: TA;
  b: TB;
  s: string;
begin
  a.v := 10;
  b.v := 10;
  { the helper's operator comes before the record's one }
  Check(a + a, 3, 1);
  Check('x' + a, 4, 2);
  { both are candidates }
  Check(a * 2, 1, 3);
  Check(a * a, 5, 4);
  Check(a - a, 2, 5);
  Check(-a, 6, 6);
  Inc(a);
  Check(a.v, 17, 7);
  Check(Ord(17 in a), 1, 8);
  Check(Ord(a = b), 0, 9);
  { conversions: in an assignment, for a parameter and as a cast }
  a := 1;
  Check(a.v, 9, 10);
  Check(Value(2), 10, 11);
  Check(Value(b), 19, 12);
  s := a;
  Check(Ord(s = '9'), 1, 13);
  Check(Round(Double(a) * 2), 19, 14);
end;

{ only the last helper is the active one }
type
  TASecondHelper = record helper for TA
    class operator Divide(const a, b: TA): Integer;
    class operator Implicit(a: Integer): TA;
  end;

class operator TASecondHelper.Divide(const a, b: TA): Integer;
begin
  Result := 20;
end;

class operator TASecondHelper.Implicit(a: Integer): TA;
begin
  Result.v := a + 21;
end;

procedure Second;
var
  a: TA;
begin
  a := 1;
  Check(a.v, 22, 15);
  Check(a / a, 20, 16);
  { the record's own operator }
  Check(a + a, -1, 17);
end;

begin
  First;
  Second;
end.
