{ arrays of anonymous function references in a unit interface and in generics }
unit uw42248a;

{$mode objfpc}
{$modeswitch functionreferences}

interface

type
  TProcArray = array of reference to procedure(aValue: LongInt);

  generic TGenHolder<T> = class
    Funcs: array of reference to function: T;
    Nested: array of array of reference to function: T;
    Grid: array[0..1, 0..2] of reference to function: T;
  end;

  generic TGenRec<T> = record
    Funcs: array of reference to function(aValue: T): T;
  end;

  generic TGenArray<T> = array of reference to function: T;

var
  gProcs: array of reference to procedure(aValue: LongInt);

implementation

end.
