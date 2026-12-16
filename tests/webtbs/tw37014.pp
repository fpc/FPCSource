{ %RECOMPILE }

program tw37014;

{$mode objfpc}

uses
  uw37014;

type
  TAC = specialize TSetGen<Integer, [oA, oC]>;
  TSingle = specialize TSingleGen<1.5>;
  TDouble = specialize TDoubleGen<2.5>;
  TExtended = specialize TExtendedGen<3.5>;
  TStr = specialize TStrGen<'hello'>;

var
  lAC: TAC;
  lSingle: TSingle;
  lDouble: TDouble;
  lExtended: TExtended;
  lStr: TStr;

begin
  lAC:=TAC.Create;
  lSingle:=TSingle.Create;
  lDouble:=TDouble.Create;
  lExtended:=TExtended.Create;
  lStr:=TStr.Create;
  if not lAC.Has(oA) or lAC.Has(oB) or not lAC.Has(oC) then
    Halt(1);
  if lSingle.Value<>1.5 then
    Halt(2);
  if lDouble.Value<>2.5 then
    Halt(3);
  if lExtended.Value<>3.5 then
    Halt(4);
  if lStr.Value<>'hello' then
    Halt(5);
  lAC.Free;
  lSingle.Free;
  lDouble.Free;
  lExtended.Free;
  lStr.Free;
  Writeln('ok');
end.
