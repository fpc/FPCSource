program tanonfunc78;

{$mode objfpc}

{ the finalization of a unit can run without its initialization, here after a Halt
  in the initialization of another unit. It must not rely on the instance for the
  captured variables that the initialization creates }

uses
  uanonfunc78a, uanonfunc78b;

begin
  { uanonfunc78a halts before }
  halt(4);
end.
