{ Aliases of enumeration elements, and GetInt64Prop and SetInt64Prop for unsigned properties }
program ttypinfo1;

{$mode objfpc}{$H+}

uses
  Classes, SysUtils, TypInfo, uexrttiutil;

const
  SNotEnumerated = 'Type information points to non-enumerated type';
  SInvalidCount = 'Invalid number of enumerated values';
  SDuplicate = 'Duplicate alias for enumerated value';

type
  TMyEnum = (one,two,three);
  TMyInt = Integer;

  TMyObj = class(TPersistent)
  private
    FUInt32: UInt32;
    FUInt16: UInt16;
    FUInt8: UInt8;
  published
    property UInt32: UInt32 read FUInt32 write FUInt32;
    property UInt16: UInt16 read FUInt16 write FUInt16;
    property UInt8: UInt8 read FUInt8 write FUInt8;
  end;

var
  EnumInfo : PTypeInfo;

// Checks that adding aliases raises EArgumentException with the given message
procedure CheckInvalid(aInfo : PTypeInfo; const aNames : array of string; aStart : Integer; const aMessage : String);

var
  lMessage : String;

begin
  lMessage:='';
  try
    AddEnumElementAliases(aInfo,aNames,aStart);
  except
    on E : EArgumentException do
      lMessage:=E.Message;
  end;
  AssertEquals('Exception message',aMessage,lMessage);
  RemoveEnumElementAliases(aInfo);
end;


procedure TestInvalidAliases;

begin
  CheckInvalid(TypeInfo(TMyInt),['a','b','c'],0,SNotEnumerated);
  CheckInvalid(EnumInfo,[],0,SInvalidCount);
  CheckInvalid(EnumInfo,['a','b','c','d'],0,SInvalidCount);
  CheckInvalid(EnumInfo,['a','b','c'],2,SInvalidCount);
  CheckInvalid(EnumInfo,['a','b','a'],0,SDuplicate);
end;


procedure TestAliases;

begin
  AddEnumElementAliases(EnumInfo,['a','b','c']);
  AssertEquals('Alias of element 0',0,GetEnumeratedAliasValue(EnumInfo,'a'));
  AssertEquals('Alias of element 1',1,GetEnumeratedAliasValue(EnumInfo,'b'));
  AssertEquals('Alias of element 2',2,GetEnumeratedAliasValue(EnumInfo,'c'));
  RemoveEnumElementAliases(EnumInfo);
  AssertEquals('Removed alias',-1,GetEnumeratedAliasValue(EnumInfo,'a'));
  AddEnumElementAliases(EnumInfo,['b','c'],1);
  AssertEquals('Offset 1, no alias',-1,GetEnumeratedAliasValue(EnumInfo,'a'));
  AssertEquals('Offset 1, alias of element 1',1,GetEnumeratedAliasValue(EnumInfo,'b'));
  AssertEquals('Offset 1, alias of element 2',2,GetEnumeratedAliasValue(EnumInfo,'c'));
  AssertEquals('GetEnumValue, no alias',-1,GetEnumValue(EnumInfo,'a'));
  AssertEquals('GetEnumValue, element 0',0,GetEnumValue(EnumInfo,'one'));
  AssertEquals('GetEnumValue, element 1',1,GetEnumValue(EnumInfo,'two'));
  AssertEquals('GetEnumValue, alias of element 1',1,GetEnumValue(EnumInfo,'b'));
  AssertEquals('GetEnumValue, element 2',2,GetEnumValue(EnumInfo,'three'));
  AssertEquals('GetEnumValue, alias of element 2',2,GetEnumValue(EnumInfo,'c'));
  RemoveEnumElementAliases(EnumInfo);
end;


procedure TestInt64Prop;

var
  lObj : TMyObj;

begin
  lObj:=TMyObj.Create;
  try
    SetInt64Prop(lObj,'UInt8',High(UInt8));
    AssertEquals('Set UInt8',True,lObj.UInt8=High(UInt8));
    AssertEquals('Get UInt8',True,GetInt64Prop(lObj,'UInt8')=High(UInt8));
    SetInt64Prop(lObj,'UInt16',High(UInt16));
    AssertEquals('Set UInt16',True,lObj.UInt16=High(UInt16));
    AssertEquals('Get UInt16',True,GetInt64Prop(lObj,'UInt16')=High(UInt16));
    SetInt64Prop(lObj,'UInt32',High(UInt32));
    AssertEquals('Set UInt32',True,lObj.UInt32=High(UInt32));
    AssertEquals('Get UInt32',True,GetInt64Prop(lObj,'UInt32')=High(UInt32));
  finally
    lObj.Free;
  end;
end;


begin
  EnumInfo:=TypeInfo(TMyEnum);
  TestInvalidAliases;
  TestAliases;
  TestInt64Prop;
end.
