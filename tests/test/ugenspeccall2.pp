unit ugenspeccall2;

{$mode objfpc}
{$modeswitch functionreferences}

interface

type
  { an array of const before the last parameter: legal with the default
    calling convention, not with cdecl }
  generic TRef<T> = reference to procedure(const a: array of const; b: T);

  { implements the reference with the calling convention of this unit }
  generic TRefImpl<T> = class(TInterfacedObject, specialize TRef<T>)
    procedure Invoke(const a: array of const; b: T);
  end;

generic procedure Put<T>(const a: array of const; b: T);

var
  Stored: LongInt;

type
  { as in an ordinary declaration, a switch before the hint directive takes
    effect after the reference is completed }
  generic TTailRef<T> = reference to procedure(const a: array of const; b: T); {$calling cdecl} deprecated;

{$calling default}

type
  generic TTailRefImpl<T> = class(TInterfacedObject, specialize TTailRef<T>)
    procedure Invoke(const a: array of const; b: T);
  end;

implementation

procedure TRefImpl.Invoke(const a: array of const; b: T);
begin
  Stored:=Length(a)*1000+b;
end;

procedure TTailRefImpl.Invoke(const a: array of const; b: T);
begin
  Stored:=Length(a)*10000+b;
end;

generic procedure Put<T>(const a: array of const; b: T);
begin
  Stored:=Length(a)*100+b;
end;

end.
