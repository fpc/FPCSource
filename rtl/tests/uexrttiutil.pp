unit uexrttiutil;

{$mode ObjFPC}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.TypInfo, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, TypInfo, punit;
{$ENDIF FPC_DOTTEDUNITS}


// Combined tests
Procedure CheckProperty(aIdx : Integer; aData: TPropInfoEx; aName : String; aKind : TTypeKind; aVisibility : TVisibilityClass; isStrict : Boolean = False);
Procedure CheckField(aIdx : Integer; aData: PExtendedVmtFieldEntry; aName : String; aKind : TTypeKind; aVisibility : TVisibilityClass; aStrict : Boolean = False);
Procedure CheckMethod(aPrefix : string; aIdx : Integer; aData: PVmtMethodExEntry; aName : String; aVisibility : TVisibilityClass; aStrict : Boolean = False);
Procedure CheckMethod(aPrefix : string; aIdx : Integer; aData: PRecMethodExEntry; aName : String; aVisibility : TVisibilityClass; aStrict : Boolean = False);
Function AssertEquals(AMessage : TTestString; const AExpected, AActual : TVisibilityClass): Boolean; overload;
Function AssertEquals(AMessage : TTestString; const AExpected, AActual : TTypeKind): Boolean; overload;

implementation

Function AssertEquals(AMessage : TTestString; const AExpected, AActual : TTypeKind): Boolean;

begin
  Result:=AssertEquals(aMessage,GetEnumName(TypeInfo(TTypeKind),Ord(AExpected)),
                                GetEnumName(TypeInfo(TTypeKind),Ord(AActual)));
end;

Function AssertEquals(AMessage : TTestString; const AExpected, AActual : TVisibilityClass): Boolean;

begin
  Result:=AssertEquals(aMessage,GetEnumName(TypeInfo(TVisibilityClass),Ord(AExpected)),
                                GetEnumName(TypeInfo(TVisibilityClass),Ord(AActual)));
end;

Procedure CheckMethod(aPrefix : string; aIdx : Integer; aData: PRecMethodExEntry; aName : String; aVisibility : TVisibilityClass; aStrict : Boolean = False);

Var
  Msg : String;

begin
  Msg:=aPrefix+': Checking method '+IntToStr(aIdx)+' ('+aName+') ';
  if not AssertEquals(Msg+'name',aData^.Name,aName) then exit;
  if not AssertEquals(Msg+'visibility',aVisibility,aData^.MethodVisibility) then exit;
  if not AssertEquals(Msg+'strict',aData^.StrictVisibility,aStrict) then exit;
end;


Procedure CheckMethod(aPrefix : string; aIdx : Integer; aData: PVmtMethodExEntry; aName : String; aVisibility : TVisibilityClass; aStrict : Boolean = False);

Var
  Msg : String;

begin
  Msg:=aPrefix+': Checking method '+IntToStr(aIdx)+' ('+aName+') ';
  AssertEquals(Msg+'name',aData^.Name,aName);
  AssertEquals(Msg+'visibility',aVisibility,aData^.MethodVisibility);
  AssertEquals(Msg+'strict',aData^.StrictVisibility,aStrict);
end;

Procedure CheckProperty(aIdx : Integer; aData: TPropInfoEx; aName : String; aKind : TTypeKind; aVisibility : TVisibilityClass; isStrict : Boolean = False);

Var
  Msg : String;

begin
  Msg:='Checking prop '+IntToStr(aIdx)+' ('+aName+') ';
  AssertEquals(Msg+'name',aName, aData.Info^.Name);
  AssertEquals(Msg+'kind',aKind, aData.Info^.PropType^.Kind);
  AssertEquals(Msg+'visibility',aVisibility,aData.Visibility);
  AssertEquals(Msg+'strict',isStrict,aData.StrictVisibility);
end;


Procedure CheckField(aIdx : Integer; aData: PExtendedVmtFieldEntry; aName : String; aKind : TTypeKind; aVisibility : TVisibilityClass; aStrict : Boolean = False);

Var
  Msg : String;

begin
  Msg:='Checking field '+IntToStr(aIdx)+' ('+aName+') ';
  AssertEquals(Msg+'name',aName,aData^.Name^);
  AssertEquals(Msg+'kind',aKind,PPTypeInfo(aData^.FieldType)^^.Kind);
  AssertEquals(Msg+'visibility',aVisibility,aData^.FieldVisibility);
  AssertEquals(Msg+'strict',aStrict,aData^.StrictVisibility);
end;

end.
