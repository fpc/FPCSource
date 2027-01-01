{ %fail }
{ %expectmsgs=3382 }

{ the address of an overloaded routine has no type: nothing selects the overload }

{$mode objfpc}
{$modeswitch inlinevars}

procedure Foo(a: Integer); overload;
begin
end;

procedure Foo(const a: String); overload;
begin
end;

procedure Test;
begin
  var p := @Foo;
end;

begin
  Test;
end.
