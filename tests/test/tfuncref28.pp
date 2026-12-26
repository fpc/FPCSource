program tfuncref28;

{$mode objfpc}{$H+}
{$modeswitch functionreferences}

uses
  TypInfo;

type
  {$M+}
  TFunc = reference to function: LongInt;
  {$M-}
  TFunc2 = reference to function: LongInt;
  IInvoke = interface
    ['{5B0E1A3C-7F1D-4C58-9E37-2D1F6A4B8C90}']
    procedure Invoke;
  end;
  IDerived = interface(TFunc)
  end;

var
  ti: PTypeInfo;
  td: PTypeData;
  intf: PInterfaceData;
  methods: PIntfMethodTable;
begin
  ti := PTypeInfo(TypeInfo(TFunc));
  td := GetTypeData(ti);
  intf := PInterfaceData(td);
  methods := intf^.MethodTable;
  if methods^.Count <> 1 then
    Halt(1);
  if methods^.RTTICount <> 1 then
    Halt(2);
  ti := PTypeInfo(TypeInfo(TFunc2));
  td := GetTypeData(ti);
  intf := PInterfaceData(td);
  methods := intf^.MethodTable;
  if methods^.Count <> 1 then
    Halt(3);
  if methods^.RTTICount <> High(Word) then
    Halt(4);
  { bit 6, as in Delphi }
  if (SizeOf(TIntfFlagsBase) <> 1) or (Ord(ifMethRef) <> 6) then
    Halt(5);
  if not (ifMethRef in GetTypeData(PTypeInfo(TypeInfo(TFunc)))^.IntfFlags) then
    Halt(6);
  if not (ifMethRef in td^.IntfFlags) then
    Halt(7);
  if GetTypeData(PTypeInfo(TypeInfo(IInvoke)))^.IntfFlags * [ifHasGuid, ifMethRef] <> [ifHasGuid] then
    Halt(8);
  if ifMethRef in GetTypeData(PTypeInfo(TypeInfo(IDerived)))^.IntfFlags then
    Halt(9);
end.
