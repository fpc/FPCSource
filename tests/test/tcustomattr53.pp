{ Attributes of fields, properties and methods with each visibility, in classes and records }
program tcustomattr53;

{$mode objfpc}
{$ModeSwitch prefixedattributes}
{$modeswitch advancedrecords}

uses
  TypInfo, uexrttiutil;

Type
   {$RTTI Explicit Fields[vcPrivate,vcPublic,vcProtected,vcPublished]
                   Properties[vcPrivate,vcPublic,vcProtected,vcPublished]
                   Methods[vcPrivate,vcPublic,vcProtected,vcPublished]
   }

   WeakAttribute = class(TCustomAttribute)
     Constructor Create;
   end;

   TIntAttribute = class(TCustomAttribute)
   Private
     FInt : Integer;
   Public
     Constructor Create(aInt: Integer);
     Property Int : Integer Read FInt;
   end;

   MyAttribute = class(TIntAttribute)
   end;

   My2Attribute = class(TIntAttribute);
   My3Attribute = class(TIntAttribute);
   My4Attribute = class(TIntAttribute);

   TFieldObject = Class(TObject)
   Private
     [Weak]
     [my(1)]
     [my2(2)]
     PrivateField : Integer;
   Protected
     [my2(3)]
     ProtectedField : Integer;
   Public
     [my3(4)]
     PublicField : Integer;
   Public
     [my3(4)]
     A, B : Integer;
   end;

   {$M+}
   TPropertyObject = Class(TObject)
   Private
     PrivateField : Integer;
     [Weak]
     [my(1)]
     [my2(2)]
     Property PrivateProperty : Integer Read PrivateField;
   Protected
     ProtectedField : Integer;
     [my2(3)]
     Property ProtectedProperty : Integer Read ProtectedField;
   Public
     PublicField : Integer;
     PublishedField : Integer;
     [my3(4)]
     Property PublicProperty : Integer Read PublicField;
   Published
     [my3(5)]
     Property PublishedProperty : Integer Read PublishedField;
   end;

   TFieldRecord = Record
   Private
     [Weak]
     [my(1)]
     [my2(2)]
     PrivateField : Integer;
   Public
     [my3(3)]
     PublicField : Integer;
   Public
     [my3(4)]
     A,B : Integer;
   end;

   TMethodObject = Class(TObject)
   Private
     [my2(2)]
     Procedure PrivateMethod;
   Protected
     [my3(3)]
     Procedure ProtectedMethod;
   Public
     [my(1)]
     Procedure PublicMethod;
   Published
     [my3(4)]
     Procedure PublishedMethod;
   end;

   TMethodRecord = Record
   Private
     [my2(2)]
     Procedure PrivateMethod;
   Public
     [my(1)]
     Procedure PublicMethod;
   end;

constructor WeakAttribute.Create;
begin
end;

constructor TIntAttribute.Create(aInt: Integer);
begin
  Fint:=aInt;
end;

procedure TMethodObject.PrivateMethod;
begin
end;

procedure TMethodObject.ProtectedMethod;
begin
end;

procedure TMethodObject.PublicMethod;
begin
end;

procedure TMethodObject.PublishedMethod;
begin
end;

procedure TMethodRecord.PrivateMethod;
begin
end;

procedure TMethodRecord.PublicMethod;
begin
end;


procedure TestClassPrivateFieldAttributes;

var
  info : PExtendedFieldInfoTable;
  Fld : PExtendedVmtFieldEntry;
  aCount : Integer;
  O : TObject;
  M2 : My2Attribute absolute O;

begin
  aCount:=GetFieldInfos(PTypeInfo(TFieldObject.ClassInfo),Nil,[vcPrivate]);
  AssertEquals('Field count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  Try
    aCount:=GetFieldInfos(PTypeInfo(TFieldObject.ClassInfo),Info,[vcPrivate]);
    Fld:=Info^[0];
    AssertNotNull('Have field',Fld);
    AssertNotNull('Have attribute data',Fld^.AttributeTable);
    AssertEquals('attribute count',3,Fld^.AttributeTable^.AttributeCount);
    AssertEquals('Attribute 1 name','WeakAttribute',Fld^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    AssertEquals('Attribute 2 name','MyAttribute',Fld^.AttributeTable^.AttributesList[1].AttrType^^.Name);
    AssertEquals('Attribute 2 name','My2Attribute',Fld^.AttributeTable^.AttributesList[2].AttrType^^.Name);
    O:=GetAttribute(Fld^.AttributeTable,2);
    AssertNotNull('Attribute class ',O);
    AssertSame('Attribute class ',My2Attribute,O.ClassType);
    AssertEquals('Attribute value ',2,M2.FInt);
  Finally
    M2.Free;
    FreeMem(Info);
  end;
end;


procedure TestClassProtectedFieldAttributes;

var
  info : PExtendedFieldInfoTable;
  Fld : PExtendedVmtFieldEntry;
  aCount : Integer;
  O : TObject;
  M2 : My2Attribute absolute O;

begin
  aCount:=GetFieldInfos(PTypeInfo(TFieldObject.ClassInfo),Nil,[vcProtected]);
  AssertEquals('Field count',1,aCount);
  M2:=Nil;
  GetMem(Info,aCount*SizeOf(Pointer));
  Try
    aCount:=GetFieldInfos(PTypeInfo(TFieldObject.ClassInfo),Info,[vcProtected]);
    Fld:=Info^[0];
    AssertNotNull('Have field',Fld);
    AssertNotNull('Have attribute data',Fld^.AttributeTable);
    AssertEquals('attribute count',1,Fld^.AttributeTable^.AttributeCount);
    AssertEquals('Attribute 1 name','My2Attribute',Fld^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Fld^.AttributeTable,0);
    AssertNotNull('Attribute class ',O);
    AssertSame('Attribute class ',My2Attribute,O.ClassType);
    AssertEquals('Attribute value ',3,M2.FInt);
  Finally
    M2.Free;
    FreeMem(Info);
  end;
end;


procedure TestClassPublicFieldAttributes;

var
  info : PExtendedFieldInfoTable;
  Fld : PExtendedVmtFieldEntry;
  aCount : Integer;
  O : TObject;
  M3 : My3Attribute absolute O;

begin
  aCount:=GetFieldInfos(PTypeInfo(TFieldObject.ClassInfo),Nil,[vcPublic]);
  AssertEquals('Field count',3,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  m3:=Nil;
  aCount:=GetFieldInfos(PTypeInfo(TFieldObject.ClassInfo),Info,[vcPublic]);
  Try
    Fld:=Info^[0];
    AssertNotNull('Have field',Fld);
    AssertNotNull('Have attribute data',Fld^.AttributeTable);
    AssertEquals('attribute count',1,Fld^.AttributeTable^.AttributeCount);
    AssertEquals('Attribute 1 name','My3Attribute',Fld^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Fld^.AttributeTable,0);
    AssertNotNull('Attribute class ',O);
    AssertSame('Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('Attribute value ',4,M3.FInt);
    // A
    Fld:=Info^[1];
    AssertNotNull('Have field A',Fld);
    AssertEquals('Have field name','A',Fld^.Name^);
    AssertNotNull('A: Have attribute data',Fld^.AttributeTable);
    AssertEquals('A: attribute count',1,Fld^.AttributeTable^.AttributeCount);
    AssertEquals('A: Attribute 1 name','My3Attribute',Fld^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Fld^.AttributeTable,0);
    AssertNotNull('A: Attribute class ',O);
    AssertSame('A: Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('A: Attribute value ',4,M3.FInt);
    // B
    Fld:=Info^[2];
    AssertNotNull('Have field',Fld);
    AssertEquals('Have field name','B',Fld^.Name^);
    AssertNotNull('B: Have attribute data',Fld^.AttributeTable);
    AssertEquals('B: Attribute count',1,Fld^.AttributeTable^.AttributeCount);
    AssertEquals('B: Attribute 1 name','My3Attribute',Fld^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Fld^.AttributeTable,0);
    AssertNotNull('B: Attribute class ',O);
    AssertSame('B: Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('B: Attribute value ',4,M3.FInt);

  finally
    M3.Free;
    FreeMem(Info);
  end;
end;


procedure TestClassPrivatePropertyAttributes;

var
  info : PPropListEx;
  PropEx : PPropInfoEx;
  Prop : PPropInfo;
  aCount : Integer;
  O : TObject;
  M2 : My2Attribute absolute O;

begin
  aCount:=GetPropInfosEx(PTypeInfo(TPropertyObject.ClassInfo),Nil,[vcPrivate]);
  AssertEquals('Property count',1,aCount);
  M2:=Nil;
  GetMem(Info,aCount*SizeOf(PPropInfoEx));
  try
    aCount:=GetPropInfosEx(PTypeInfo(TPropertyObject.ClassInfo),Info,[vcPrivate]);
    PropEx:=Info^[0];
    AssertNotNull('Have propex',Propex);
    AssertNotNull('Have propinfo',Propex^.Info);
    Prop:=Propex^.Info;
    AssertEquals('Property name ','PrivateProperty', Prop^.Name);
    AssertNotNull('Have attribute data',Prop^.AttributeTable);
    AssertEquals('attribute count',3,Prop^.AttributeTable^.AttributeCount);
    AssertEquals('Attribute 1 name','WeakAttribute',Prop^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    AssertEquals('Attribute 2 name','MyAttribute',Prop^.AttributeTable^.AttributesList[1].AttrType^^.Name);
    AssertEquals('Attribute 2 name','My2Attribute',Prop^.AttributeTable^.AttributesList[2].AttrType^^.Name);
    O:=GetAttribute(Prop^.AttributeTable,2);
    AssertNotNull('Attribute class ',O);
    AssertSame('Attribute class ',My2Attribute,O.ClassType);
    AssertEquals('Attribute value ',2,M2.FInt);
  Finally
    M2.Free;
    FreeMem(Info);
  end;
end;


procedure TestClassProtectedPropertyAttributes;

var
  info : PPropListEx;
  PropEx : PPropInfoEx;
  Prop : PPropInfo;
  aCount : Integer;
  O : TObject;
  M2 : My2Attribute absolute O;

begin
  aCount:=GetPropInfosEx(PTypeInfo(TPropertyObject.ClassInfo),nil,[vcProtected]);
  AssertEquals('Field count',1,aCount);
  M2:=Nil;
  GetMem(Info,aCount*SizeOf(Pointer));
  try
    aCount:=GetPropInfosEx(PTypeInfo(TPropertyObject.ClassInfo),Info,[vcProtected]);
    PropEx:=Info^[0];
    AssertNotNull('Have propex',Propex);
    AssertNotNull('Have propinfo',Propex^.Info);
    Prop:=Propex^.Info;
    AssertNotNull('Have attribute data',Prop^.AttributeTable);
    AssertEquals('attribute count',1,Prop^.AttributeTable^.AttributeCount);
    AssertEquals('Attribute 1 name','My2Attribute',Prop^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Prop^.AttributeTable,0);
    AssertNotNull('Attribute class ',O);
    AssertSame('Attribute class ',My2Attribute,O.ClassType);
    AssertEquals('Attribute value ',3,M2.FInt);
  Finally
    M2.Free;
  end;
end;


procedure TestClassPublicPropertyAttributes;

var
  info : PPropListEx;
  PropEx : PPropInfoEx;
  Prop : PPropInfo;
  aCount : Integer;
  O : TObject;
  M3 : My3Attribute absolute O;

begin
  aCount:=GetPropInfosEx(PTypeInfo(TPropertyObject.ClassInfo),Nil,[vcPublic]);
  AssertEquals('Field count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  try
    aCount:=GetPropInfosEx(PTypeInfo(TPropertyObject.ClassInfo),Info,[vcPublic]);
    PropEx:=Info^[0];
    AssertNotNull('Have propex',Propex);
    AssertNotNull('Have propinfo',Propex^.Info);
    Prop:=Propex^.Info;
    AssertNotNull('Have attribute data',Prop^.AttributeTable);
    AssertEquals('attribute count',1,Prop^.AttributeTable^.AttributeCount);
    AssertEquals('Attribute 1 name','My3Attribute',Prop^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Prop^.AttributeTable,0);
    AssertNotNull('Attribute class ',O);
    AssertSame('Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('Attribute value ',4,M3.FInt);
  Finally
    M3.Free;
    FreeMem(Info)
  end;
end;


procedure TestClassPublishedPropertyAttributes;

var
  info : PPropListEx;
  PropEx : PPropInfoEx;
  Prop : PPropInfo;
  aCount : Integer;
  O : TObject;
  M3 : My3Attribute absolute O;

begin
  aCount:=GetPropInfosEx(PTypeInfo(TPropertyObject.ClassInfo),Nil,[vcPublished]);
  AssertEquals('Field count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  try
    aCount:=GetPropInfosEx(PTypeInfo(TPropertyObject.ClassInfo),Info,[vcPublished]);
    PropEx:=Info^[0];
    AssertNotNull('Have propex',Propex);
    AssertNotNull('Have propinfo',Propex^.Info);
    Prop:=Propex^.Info;
    AssertNotNull('Have attribute data',Prop^.AttributeTable);
    AssertEquals('attribute count',1,Prop^.AttributeTable^.AttributeCount);
    AssertEquals('Attribute 1 name','My3Attribute',Prop^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Prop^.AttributeTable,0);
    AssertNotNull('Attribute class ',O);
    AssertSame('Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('Attribute value ',5,M3.FInt);
  Finally
    M3.Free;
    FreeMem(Info)
  end;
end;


procedure TestRecordPrivateFieldAttributes;

var
  info : PExtendedFieldInfoTable;
  Fld : PExtendedVmtFieldEntry;
  aCount : Integer;
  O : TObject;
  M2 : My2Attribute absolute O;

begin
  aCount:=GetFieldInfos(PTypeInfo(TypeInfo(TFieldRecord)),Nil,[vcPrivate]);
  AssertEquals('Field count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  Try
    aCount:=GetFieldInfos(PTypeInfo(TypeInfo(TFieldRecord)),Info,[vcPrivate]);
    Fld:=Info^[0];
    AssertNotNull('Have field',Fld);
    AssertNotNull('Have attribute data',Fld^.AttributeTable);
    AssertEquals('attribute count',3,Fld^.AttributeTable^.AttributeCount);
    AssertEquals('Attribute 1 name','WeakAttribute',Fld^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    AssertEquals('Attribute 2 name','MyAttribute',Fld^.AttributeTable^.AttributesList[1].AttrType^^.Name);
    AssertEquals('Attribute 2 name','My2Attribute',Fld^.AttributeTable^.AttributesList[2].AttrType^^.Name);
    O:=GetAttribute(Fld^.AttributeTable,2);
    AssertNotNull('Attribute class ',O);
    AssertSame('Attribute class ',My2Attribute,O.ClassType);
    AssertEquals('Attribute value ',2,M2.FInt);
  Finally
    M2.Free;
    FreeMem(Info);
  end;
end;


procedure TestRecordPublicFieldAttributes;

var
  info : PExtendedFieldInfoTable;
  Fld : PExtendedVmtFieldEntry;
  aCount : Integer;
  O : TObject;
  M3 : My3Attribute absolute O;

begin
  aCount:=GetFieldInfos(PTypeInfo(TypeInfo(TFieldRecord)),Nil,[vcPublic]);
  AssertEquals('Field count',3,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  m3:=Nil;
  aCount:=GetFieldInfos(PTypeInfo(TypeInfo(TFieldRecord)),Info,[vcPublic]);
  Try
    Fld:=Info^[0];
    AssertNotNull('Have field',Fld);
    AssertEquals('Have field name','PublicField',Fld^.Name^);
    AssertNotNull('PublicField: Have attribute data',Fld^.AttributeTable);
    AssertEquals('PublicField: attribute count',1,Fld^.AttributeTable^.AttributeCount);
    AssertEquals('PublicField: Attribute 1 name','My3Attribute',Fld^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Fld^.AttributeTable,0);
    AssertNotNull('PublicField: Attribute class ',O);
    AssertSame('PublicField: Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('PublicField: Attribute value ',3,M3.FInt);
    // A
    Fld:=Info^[1];
    AssertNotNull('Have field A',Fld);
    AssertEquals('Have field name','A',Fld^.Name^);
    AssertNotNull('A: Have attribute data',Fld^.AttributeTable);
    AssertEquals('A: attribute count',1,Fld^.AttributeTable^.AttributeCount);
    AssertEquals('A: Attribute 1 name','My3Attribute',Fld^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Fld^.AttributeTable,0);
    AssertNotNull('A: Attribute class ',O);
    AssertSame('A: Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('A: Attribute value ',4,M3.FInt);
    // B
    Fld:=Info^[2];
    AssertNotNull('Have field',Fld);
    AssertEquals('Have field name','B',Fld^.Name^);
    AssertNotNull('B: Have attribute data',Fld^.AttributeTable);
    AssertEquals('B: Attribute count',1,Fld^.AttributeTable^.AttributeCount);
    AssertEquals('B: Attribute 1 name','My3Attribute',Fld^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Fld^.AttributeTable,0);
    AssertNotNull('B: Attribute class ',O);
    AssertSame('B: Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('B: Attribute value ',4,M3.FInt);
  finally
    M3.Free;
    FreeMem(Info);
  end;
end;


procedure TestClassPrivateMethodAttributes;

var
  info : PExtendedMethodInfoTable;
  Method : PVmtMethodExEntry;
  aCount : Integer;
  O : TObject;
  M2 : My2Attribute absolute O;

begin
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodObject)),PExtendedMethodInfoTable(Nil),[vcPrivate]);
  AssertEquals('Method count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  M2:=nil;
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodObject)),Info,[vcPrivate]);
  Try
    Method:=Info^[0];
    AssertNotNull('Have field',Method);
    AssertEquals('Have field name','PrivateMethod',Method^.Name);
    AssertNotNull('PrivateMethod: Have attribute data',Method^.AttributeTable);
    AssertEquals('PrivateMethod: attribute count',1,Method^.AttributeTable^.AttributeCount);
    AssertEquals('PrivateMethod: Attribute 1 name','My2Attribute',Method^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Method^.AttributeTable,0);
    AssertNotNull('PrivateMethod: Attribute class ',O);
    AssertSame('PrivateMethod: Attribute class ',My2Attribute,O.ClassType);
    AssertEquals('PrivateMethod: Attribute value ',2,M2.Int);
  finally
    FreeMem(Info);
    M2.Free;
  end;
end;


procedure TestClassProtectedMethodAttributes;

var
  info : PExtendedMethodInfoTable;
  Method : PVmtMethodExEntry;
  aCount : Integer;
  O : TObject;
  M3 : MyAttribute absolute O;

begin
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodObject)),PExtendedMethodInfoTable(Nil),[vcProtected]);
  AssertEquals('Method count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  M3:=nil;
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodObject)),Info,[vcProtected]);
  Try
    Method:=Info^[0];
    AssertNotNull('Have field',Method);
    AssertEquals('Have field name','ProtectedMethod',Method^.Name);
    AssertNotNull('ProtectedMethod: Have attribute data',Method^.AttributeTable);
    AssertEquals('ProtectedMethod: attribute count',1,Method^.AttributeTable^.AttributeCount);
    AssertEquals('ProtectedMethod: Attribute 1 name','My3Attribute',Method^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Method^.AttributeTable,0);
    AssertNotNull('ProtectedMethod: Attribute class ',O);
    AssertSame('ProtectedMethod: Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('ProtectedMethod: Attribute value ',3,M3.Int);
  finally
    FreeMem(Info);
    M3.Free;
  end;
end;


procedure TestClassPublicMethodAttributes;

var
  info : PExtendedMethodInfoTable;
  Method : PVmtMethodExEntry;
  aCount : Integer;
  O : TObject;
  M : MyAttribute absolute O;

begin
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodObject)),PExtendedMethodInfoTable(Nil),[vcPublic]);
  AssertEquals('Method count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  M:=nil;
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodObject)),Info,[vcPublic]);
  Try
    Method:=Info^[0];
    AssertNotNull('Have Method',Method);
    AssertEquals('Have Method name','PublicMethod',Method^.Name);
    AssertNotNull('PublicMethod: Have attribute data',Method^.AttributeTable);
    AssertEquals('PublicMethod: attribute count',1,Method^.AttributeTable^.AttributeCount);
    AssertEquals('PublicMethod: Attribute 1 name','MyAttribute',Method^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Method^.AttributeTable,0);
    AssertNotNull('PublicMethod: Attribute class ',O);
    AssertSame('PublicMethod: Attribute class ',MyAttribute,O.ClassType);
    AssertEquals('PublicMethod: Attribute value ',1,M.Int);
  finally
    FreeMem(Info);
    M.Free;
  end;
end;


procedure TestClassPublishedMethodAttributes;

var
  info : PExtendedMethodInfoTable;
  Method : PVmtMethodExEntry;
  aCount : Integer;
  O : TObject;
  M3 : MyAttribute absolute O;

begin
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodObject)),PExtendedMethodInfoTable(Nil),[vcPublished]);
  AssertEquals('Method count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  M3:=nil;
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodObject)),Info,[vcPublished]);
  Try
    Method:=Info^[0];
    AssertNotNull('Have field',Method);
    AssertEquals('Have field name','PublishedMethod',Method^.Name);
    AssertNotNull('PublishedMethod: Have attribute data',Method^.AttributeTable);
    AssertEquals('PublishedMethod: attribute count',1,Method^.AttributeTable^.AttributeCount);
    AssertEquals('PublishedMethod: Attribute 1 name','My3Attribute',Method^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Method^.AttributeTable,0);
    AssertNotNull('PublishedMethod: Attribute class ',O);
    AssertSame('PublishedMethod: Attribute class ',My3Attribute,O.ClassType);
    AssertEquals('PublishedMethod: Attribute value ',4,M3.Int);
  finally
    FreeMem(Info);
    M3.Free;
  end;
end;


procedure TestRecordPrivateMethodAttributes;

var
  info : PRecordMethodInfoTable;
  Method : PRecMethodExEntry;
  aCount : Integer;
  O : TObject;
  M2 : My2Attribute absolute O;

begin
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodRecord)),PRecordMethodInfoTable(Nil),[vcPrivate]);
  AssertEquals('Method count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  M2:=nil;
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodRecord)),Info,[vcPrivate]);
  Try
    Method:=Info^[0];
    AssertNotNull('Have field',Method);
    AssertEquals('Have field name','PrivateMethod',Method^.Name);
    AssertNotNull('PrivateMethod: Have attribute data',Method^.AttributeTable);
    AssertEquals('PrivateMethod: attribute count',1,Method^.AttributeTable^.AttributeCount);
    AssertEquals('PrivateMethod: Attribute 1 name','My2Attribute',Method^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Method^.AttributeTable,0);
    AssertNotNull('PrivateMethod: Attribute class ',O);
    AssertSame('PrivateMethod: Attribute class ',My2Attribute,O.ClassType);
    AssertEquals('PrivateMethod: Attribute value ',2,M2.Int);
  finally
    FreeMem(Info);
    M2.Free;
  end;
end;


procedure TestRecordPublicMethodAttributes;

var
  info : PRecordMethodInfoTable;
  Method : PRecMethodExEntry;
  aCount : Integer;
  O : TObject;
  M : MyAttribute absolute O;

begin
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodRecord)),PRecordMethodInfoTable(Nil),[vcPublic]);
  AssertEquals('Method count',1,aCount);
  GetMem(Info,aCount*SizeOf(Pointer));
  M:=nil;
  aCount:=GetMethodInfos(PTypeInfo(TypeInfo(TMethodRecord)),Info,[vcPublic]);
  Try
    Method:=Info^[0];
    AssertNotNull('Have Method',Method);
    AssertEquals('Have Method name','PublicMethod',Method^.Name);
    AssertNotNull('PublicMethod: Have attribute data',Method^.AttributeTable);
    AssertEquals('PublicMethod: attribute count',1,Method^.AttributeTable^.AttributeCount);
    AssertEquals('PublicMethod: Attribute 1 name','MyAttribute',Method^.AttributeTable^.AttributesList[0].AttrType^^.Name);
    O:=GetAttribute(Method^.AttributeTable,0);
    AssertNotNull('PublicMethod: Attribute class ',O);
    AssertSame('PublicMethod: Attribute class ',MyAttribute,O.ClassType);
    AssertEquals('PublicMethod: Attribute value ',1,M.Int);
  finally
    FreeMem(Info);
    M.Free;
  end;
end;


begin
  TestClassPrivateFieldAttributes;
  TestClassProtectedFieldAttributes;
  TestClassPublicFieldAttributes;
  TestClassPrivatePropertyAttributes;
  TestClassProtectedPropertyAttributes;
  TestClassPublicPropertyAttributes;
  TestClassPublishedPropertyAttributes;
  TestRecordPrivateFieldAttributes;
  TestRecordPublicFieldAttributes;
  TestClassPrivateMethodAttributes;
  TestClassProtectedMethodAttributes;
  TestClassPublicMethodAttributes;
  TestClassPublishedMethodAttributes;
  TestRecordPrivateMethodAttributes;
  TestRecordPublicMethodAttributes;
end.
