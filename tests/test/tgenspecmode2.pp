{ a class specialized from a generic declared in another mode follows the
  generic's mode also when it is specialized inside the declaration of a
  Delphi-mode generic }
program tgenspecmode2;

{$mode objfpc}{$H+}

uses
  ugenspecmode2;

type
  TW = specialize TWrap<TObject>;

var
  w: TW;
begin
  w:=TW.Create;
  if w.Get<>'intstr' then
    halt(1);
  w.Free;
end.
