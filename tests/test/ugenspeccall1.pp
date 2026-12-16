unit ugenspeccall1;

{$mode objfpc}

interface

{ the target's own calling convention }
procedure StoreDefault(a: LongInt);

type
  { the default calling convention here is the target's own: as in an
    ordinary declaration, a switch before the hint directive takes effect
    after the type is completed }
  generic TTailCallback<T> = procedure(a: T); {$calling cdecl} deprecated;

  { and cdecl from here on }
  generic TCallback<T> = procedure(a: T);

  { a switch after the hint directive comes after the declaration }
  generic TLateCallback<T> = procedure(a: T); deprecated {$calling stdcall};

procedure Store(a: LongInt); cdecl;

var
  Stored: LongInt;

implementation

{$calling default}

procedure StoreDefault(a: LongInt);
begin
  Stored:=a;
end;

procedure Store(a: LongInt); cdecl;
begin
  Stored:=a;
end;

end.
