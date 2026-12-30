unit uttypinfo;

{$mode objfpc}
{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.PUnit, utrtl, System.TypInfo;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, punit, utrtl, TypInfo;
{$ENDIF FPC_DOTTEDUNITS}

implementation

Type
  TMyEnum = (one,two,three);
  TMyInt = Integer;

Var
  MyEnumInfo : PtypeInfo;

Function RegisterAliasesNotEnumerated : TtestString;

begin
  Result:='';
  ExpectException('Type information points to non-enumerated type',EArgumentException);
  AddEnumElementAliases(TypeInfo(TMyInt),['a','b','c'],0)
end;

Function RegisterAliasesNoElements : TTestString;

begin
  Result:='';
  ExpectException('Invalid number of enumerated values',EArgumentException);
  AddEnumElementAliases(MyEnumInfo,[],0)
end;

Function RegisterAliasesTooManyElements : TTestString;

begin
  Result:='';
  ExpectException('Invalid number of enumerated values',EArgumentException);
  AddEnumElementAliases(MyEnumInfo,['a','b','c','d'],0)
end;

Function RegisterAliasesTooManyElementsOffset : TTestString;

begin
  Result:='';
  ExpectException('Invalid number of enumerated values',EArgumentException);
  AddEnumElementAliases(MyEnumInfo,['a','b','c'],2)
end;

Function RegisterAliasesDuplicate : TTestString;


begin
  Result:='';
  ExpectException('Duplicate alias for enumerated value',EArgumentException);
  AddEnumElementAliases(MyEnumInfo,['a','b','a'],2)
end;

function TestGetEnumeratedAliasValue : TTestString;

begin
  Result:='';
  AddEnumElementAliases(MyEnumInfo,['a','b','c']);
  if not AssertEquals('Correct value',0,GetEnumeratedAliasValue(MyEnumInfo,'a')) then
    exit;
  if not AssertEquals('Correct value',1,GetEnumeratedAliasValue(MyEnumInfo,'b')) then
    exit;
  if not AssertEquals('Correct value',2,GetEnumeratedAliasValue(MyEnumInfo,'c')) then
    exit;
end;

function TestGetRemoveEnumeratedAliases : TTestString;

begin
  Result:='';
  RemoveEnumElementAliases(MyEnumInfo);
  AddEnumElementAliases(MyEnumInfo,['a','b','c']);
  if not AssertEquals('Correct value',0,GetEnumeratedAliasValue(MyEnumInfo,'a')) then
    exit;
  RemoveEnumElementAliases(MyEnumInfo);
  if not AssertEquals('Correct value',-1,GetEnumeratedAliasValue(MyEnumInfo,'a')) then
    exit;
end;

function TestGetRemoveEnumeratedAliasesOffset : TTestString;

begin
  Result:='';
  RemoveEnumElementAliases(MyEnumInfo);
  AddEnumElementAliases(MyEnumInfo,['b','c'],1);
  if not AssertEquals('Correct value',-1,GetEnumeratedAliasValue(MyEnumInfo,'a')) then
    exit;
  if not AssertEquals('Correct value',1,GetEnumeratedAliasValue(MyEnumInfo,'b')) then
    exit;
  if not AssertEquals('Correct value',2,GetEnumeratedAliasValue(MyEnumInfo,'c')) then
    exit;
end;

function TestGetEnumeratedValue : TTestString;

begin
  Result:='';
  RemoveEnumElementAliases(MyEnumInfo);
  AddEnumElementAliases(MyEnumInfo,['b','c'],1);
  if not AssertEquals('Correct value',-1,GetEnumValue(MyEnumInfo,'a')) then
    exit;
  if not AssertEquals('Correct value',0,GetEnumValue(MyEnumInfo,'one')) then
    exit;
  if not AssertEquals('Correct value',1,GetEnumValue(MyEnumInfo,'two')) then
    exit;
  if not AssertEquals('Correct value',1,GetEnumValue(MyEnumInfo,'b')) then
    exit;
  if not AssertEquals('Correct value',2,GetEnumValue(MyEnumInfo,'three')) then
    exit;
  if not AssertEquals('Correct value',2,GetEnumValue(MyEnumInfo,'c')) then
    exit;
end;

type
  TMyObj = class(TPersistent)
  private
    fUInt32: UInt32;
    fUInt16: UInt16;
    fUInt8: UInt8;
  published
    property UInt32: UInt32 read fUInt32 write fUInt32;
    property UInt16: UInt16 read fUInt16 write fUInt16;
    property UInt8: UInt8 read fUInt8 write fUInt8;
  end;

function testGetInt64Prop : TTestString;

var
  O: TMyObj;
begin
  Result:='';
  O := TMyObj.Create;
  try
    SetInt64Prop(O, 'UInt8', High(UInt8));
    if GetInt64Prop(O, 'UInt8')<>O.UInt8 then
      Exit('Error at UINT8');

    SetInt64Prop(O, 'UInt16', High(UInt16));
    if GetInt64Prop(O, 'UInt16')<>O.UInt16 then
      Exit('Error at UINT16');

    SetInt64Prop(O, 'UInt32', High(UInt32));
    if GetInt64Prop(O, 'UInt32')<>O.UInt32 then
      Exit('Error at UINT32');

  finally
    O.Free;
  end;
end;


Procedure RegisterTests;

Var
  P : Psuite;
begin
  P:=EnsureSuite('TypInfo');
  AddTest('RegisterAliasesNotEnumerated',@RegisterAliasesNoElements,P);
  AddTest('RegisterAliasesNoElements',@RegisterAliasesNoElements,P);
  AddTest('RegisterAliasesTooManyElements',@RegisterAliasesTooManyElements,P);
  AddTest('RegisterAliasesTooManyElementsOffset',@RegisterAliasesTooManyElementsOffset,P);
  AddTest('RegisterAliasesDuplicate',@RegisterAliasesDuplicate,P);
  AddTest('TestGetEnumeratedAliasValue',@TestGetEnumeratedAliasValue,P);
  AddTest('TestGetRemoveEnumeratedAliases',@TestGetRemoveEnumeratedAliases,P);
  AddTest('TestGetRemoveEnumeratedAliasesOffset',@TestGetRemoveEnumeratedAliasesOffset,P);
  AddTest('TestGetEnumeratedValue',@TestGetEnumeratedValue,P);
  AddTest('testGetInt64Prop',@testGetInt64Prop,P);
end;

begin
  MyEnumInfo:=TypeInfo(TMyEnum);
  RegisterTests;
end.
