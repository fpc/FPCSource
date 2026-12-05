{ %RECOMPILE }
{ %skipcpu=jvm }

{ nostackframe is not compared when an override is matched with the method it
  overrides, so with the base types in another unit an override need not
  repeat it (1, 3) and may add it (2). Rows 1 and 3 call a Pascal override;
  row 2 only takes the address in the VMT, so no nostackframe body is called }
program tw40980;

{$mode objfpc}

uses
  uw40980;

type
  TOverFoo = class(TNsfBase)
    procedure Foo; override;
  end;

  TOverBar = class(TNsfBase)
    procedure Bar; override; assembler; nostackframe;
  end;

  TOverObj = object(TNsfObj)
    procedure Foo; virtual;
  end;

var
  FooCalls, ObjFooCalls: longint;

procedure TOverFoo.Foo;
begin
  inc(FooCalls);
end;

procedure TOverBar.Bar; assembler; nostackframe;
asm
end;

procedure TOverObj.Foo;
begin
  inc(ObjFooCalls);
end;

var
  b: TNsfBase;
  m: procedure of object;
  ob: TOverObj;
  pob: ^TNsfObj;
begin
  b:=TOverFoo.Create;
  b.Foo;
  b.Free;
  if FooCalls<>1 then
    halt(1);

  b:=TOverBar.Create;
  m:=@b.Bar;
  if TMethod(m).Code<>CodePointer(@TOverBar.Bar) then
    halt(2);
  b.Free;

  ob.Init;
  pob:=@ob;
  pob^.Foo;
  if ObjFooCalls<>1 then
    halt(3);
end.
