{ the base types of tw40980; their nostackframe bodies are only compiled,
  never called }
unit uw40980;

{$mode objfpc}

interface

type
  TNsfBase = class
    procedure Foo; virtual;
    procedure Bar; virtual;
  end;

  TNsfObj = object
    constructor Init;
    procedure Foo; virtual;
  end;

implementation

var
  BarCalls: longint;

procedure TNsfBase.Foo; assembler; nostackframe;
asm
end;

procedure TNsfBase.Bar;
begin
  inc(BarCalls);
end;

constructor TNsfObj.Init;
begin
end;

procedure TNsfObj.Foo; assembler; nostackframe;
asm
end;

end.
