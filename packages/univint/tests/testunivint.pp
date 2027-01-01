{ %PUNIT }
{ %TARGET=darwin }
{ Unit tests of univint: an mwpascal procedure as callback of CFArrayApplyFunction }
program testunivint;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, MacOsApi.MacOSAll;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, MacOSAll;
{$ENDIF FPC_DOTTEDUNITS}

const
  ItemCount = 3;

type
  TItems = record
    Count: Integer;
    Values: array[1..ItemCount] of Pointer;
  end;
  PItems = ^TItems;


// Stores aData in the TItems record aContext
procedure StoreItem(aData: Pointer; aContext: Pointer); mwpascal;

begin
  Inc(PItems(aContext)^.Count);
  if PItems(aContext)^.Count<=ItemCount then
    PItems(aContext)^.Values[PItems(aContext)^.Count]:=aData;
end;


Function TestArrayApply : TTestString;

var
  lArray: CFMutableArrayRef;
  lData: array[1..ItemCount] of Integer;
  lItems: TItems;
  i: Integer;

begin
  Result:='';
  FillChar(lItems,SizeOf(lItems),0);
  lArray:=CFArrayCreateMutable(nil,0,nil);
  AssertNotNull('CFArrayCreateMutable',lArray);
  CFArrayApplyFunction(lArray,CFRangeMake(0,CFArrayGetCount(lArray)),CFArrayApplierFunction(@StoreItem),@lItems);
  AssertEquals('No calls for an empty array',0,lItems.Count);
  for i:=1 to ItemCount do
    CFArrayAppendValue(lArray,@lData[i]);
  CFArrayApplyFunction(lArray,CFRangeMake(0,CFArrayGetCount(lArray)),CFArrayApplierFunction(@StoreItem),@lItems);
  CFRelease(lArray);
  AssertEquals('One call for each element',ItemCount,lItems.Count);
  for i:=1 to ItemCount do
    AssertEquals('Elements in order',Pointer(@lData[i]),lItems.Values[i]);
end;


var
  Suite : PSuite;

begin
  Suite:=AddSuite('CFArray');
  AddTest('ApplyFunction',@TestArrayApply,Suite);
  RunAllSysTests;
end.
