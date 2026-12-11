unit ugenspeccall3;

{$mode objfpc}

interface

{$calling cdecl}

type
  generic TFirst<T> = procedure(a: T);

{$calling stdcall}

type
  generic TSecond<T> = procedure(a: T);

  { its declaration specializes the two procedural types in turn, each
    replayed inside its own replay }
  generic TPair<T> = class
  public
    First: specialize TFirst<T>;
    Second: specialize TSecond<T>;
  end;

implementation

end.
