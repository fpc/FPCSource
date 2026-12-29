unit uhlp50;

{$mode delphi}

interface

type
  TA = record
    v: Integer;
    class operator Add(const a, b: TA): Integer;
    class operator Multiply(const a: TA; b: Integer): Integer;
  end;

  TB = record
    v: Integer;
  end;

  TAHelper = record helper for TA
    class operator Subtract(const a, b: TA): Integer;
    class operator Add(const a, b: TA): Integer;
    class operator Add(const a: string; const b: TA): Integer;
    class operator Multiply(const a, b: TA): Integer; inline;
    class operator Negative(const a: TA): Integer;
    class operator Inc(const a: TA): TA;
    class operator In(a: Integer; const b: TA): Boolean;
    class operator Equal(const a: TA; const b: TB): Boolean;
    class operator Implicit(a: Integer): TA;
    class operator Implicit(const a: TA): string;
    class operator Explicit(const a: TA): Double;
    class operator Implicit(const a: TB): TA;
  end;

implementation

class operator TA.Add(const a, b: TA): Integer;
begin
  Result := -1;
end;

class operator TA.Multiply(const a: TA; b: Integer): Integer;
begin
  Result := 1;
end;

class operator TAHelper.Subtract(const a, b: TA): Integer;
begin
  Result := 2;
end;

class operator TAHelper.Add(const a, b: TA): Integer;
begin
  Result := 3;
end;

class operator TAHelper.Add(const a: string; const b: TA): Integer;
begin
  Result := 4;
end;

class operator TAHelper.Multiply(const a, b: TA): Integer;
begin
  Result := 5;
end;

class operator TAHelper.Negative(const a: TA): Integer;
begin
  Result := 6;
end;

class operator TAHelper.Inc(const a: TA): TA;
begin
  Result.v := a.v + 7;
end;

class operator TAHelper.In(a: Integer; const b: TA): Boolean;
begin
  Result := a = b.v;
end;

class operator TAHelper.Equal(const a: TA; const b: TB): Boolean;
begin
  Result := a.v = b.v;
end;

class operator TAHelper.Implicit(a: Integer): TA;
begin
  Result.v := a + 8;
end;

class operator TAHelper.Implicit(const a: TA): string;
begin
  Str(a.v, Result);
end;

class operator TAHelper.Explicit(const a: TA): Double;
begin
  Result := a.v + 0.5;
end;

class operator TAHelper.Implicit(const a: TB): TA;
begin
  Result.v := a.v + 9;
end;

end.
