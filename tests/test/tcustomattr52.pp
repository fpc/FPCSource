{ %RECOMPILE }
{ %OPT=-Sew }
program tcustomattr52;

{ a program that declares no attribute of its own gets the attributes of the generic types it specializes,
  also when their unit is loaded from its PPU; a deprecated constructor is reported where the attribute
  is written, not again for each specialization }

{$mode delphi}

uses
  TypInfo, ucustomattr51a, ucustomattr52a;

function Count(aInfo: PTypeInfo): LongInt;
var
  table: PAttributeTable;
begin
  table := GetAttributeTable(aInfo);
  if Assigned(table) then
    Result := table^.AttributeCount
  else
    Result := 0;
end;

begin
  if Count(TypeInfo(TPair<Word>)) <> 1 then
    Halt(1);
  if Count(TypeInfo(TArr<Int64>)) <> 1 then
    Halt(2);
  if Count(TypeInfo(TBox<Int64>)) <> 2 then
    Halt(3);
  if Count(TypeInfo(TOldBox<Int64>)) <> 1 then
    Halt(4);
  if Count(TypeInfo(TRef<Int64>)) <> 1 then
    Halt(5);
  Writeln('ok');
end.
