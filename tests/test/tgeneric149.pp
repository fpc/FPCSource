{ TypeInfo of another unit's anonymous dynamic array, inferred as a generic
  parameter, is the table of that unit }
program tgeneric149;

{$mode delphi}
{$modeswitch implicitfunctionspecialization}

uses
  typinfo, ugeneric149;

type
  TMine = record
    class function Get<T>(const aValue: T): Pointer; static;
  end;

class function TMine.Get<T>(const aValue: T): Pointer;
begin
  Result:=TypeInfo(T);
end;

var
  lInfo: Pointer;
begin
  lInfo:=TMine.Get(ugeneric149.gDyn);
  if lInfo=nil then
    halt(1);
  if PTypeInfo(lInfo)^.Kind<>tkDynArray then
    halt(2);
  writeln('ok');
end.
