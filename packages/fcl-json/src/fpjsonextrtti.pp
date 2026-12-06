{$IFNDEF FPC_DOTTEDUNITS}
unit fpJsonExtRtti;
{$ENDIF FPC_DOTTEDUNITS}
{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by Michael Van Canneyt and other members of the
    Free Pascal development team

    JSON streaming of fields, non-published members and records using extended RTTI

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$mode objfpc}
{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.TypInfo, System.Rtti, FpJson.Data, FpJson.Rtti;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, TypInfo, Rtti, fpjson, fpjsonrtti;
{$ENDIF FPC_DOTTEDUNITS}

Type

  { JSONIncludeAttribute }

  // Include the member in the map, whatever the member selection.
  JSONIncludeAttribute = Class(TCustomAttribute);

  { JSONExcludeAttribute }

  // Leave the member out of the map.
  JSONExcludeAttribute = Class(TCustomAttribute);

  { JSONNameAttribute }

  JSONNameAttribute = Class(TCustomAttribute)
  Private
    FName: String;
  Public
    // Use aName as the JSON member name
    Constructor Create(const aName : String);
    // JSON member name
    Property Name : String Read FName;
  end;

  { JSONDirectionAttribute }

  JSONDirectionAttribute = Class(TCustomAttribute)
  Private
    FDirection: TJSONMapDirection;
  Public
    // Handle the member in aDirection only
    Constructor Create(aDirection : TJSONMapDirection);
    // Directions in which the member is handled
    Property Direction : TJSONMapDirection Read FDirection;
  end;

  { JSONConverterAttribute }

  JSONConverterAttribute = Class(TCustomAttribute)
  Private
    FConverterName: String;
  Public
    // Use the converter class named aConverterName, see RegisterJSONClass
    Constructor Create(const aConverterName : String);
    // Name of the converter class
    Property ConverterName : String Read FConverterName;
  end;

  { JSONItemClassAttribute }

  JSONItemClassAttribute = Class(TCustomAttribute)
  Private
    FItemClassName: String;
  Public
    // Create list items of the class named aClassName, see RegisterJSONClass
    Constructor Create(const aClassName : String);
    // Name of the item class
    Property ItemClassName : String Read FItemClassName;
  end;

  { JSONDateTimeFormatAttribute }

  JSONDateTimeFormatAttribute = Class(TCustomAttribute)
  Private
    FFormat: String;
  Public
    // Format and parse the member with aFormat
    Constructor Create(const aFormat : String);
    // Date/time format
    Property Format : String Read FFormat;
  end;

  { JSONMembersAttribute }

  JSONMembersAttribute = Class(TCustomAttribute)
  Private
    FKinds: TJSONMemberKinds;
    FVisibilities: TVisibilityClasses;
  Public
    // Map the members of kinds aKinds with a visibility in aVisibilities
    Constructor Create(aKinds : TJSONMemberKinds; aVisibilities : TVisibilityClasses);
    // Kinds of members to map
    Property Kinds : TJSONMemberKinds Read FKinds;
    // Visibilities of members to map
    Property Visibilities : TVisibilityClasses Read FVisibilities;
  end;

  { TJSONExtPropertyMap }

  TJSONExtPropertyMap = Class(TJSONPropertyMap)
  Private
    FMember: TRttiDataMember;
  Public
    // Creates the entry for aMember of aClassMap
    Constructor CreateExt(aClassMap : TJSONClassMap; aMember : TRttiDataMember);
    // Extended RTTI of the member
    Property Member : TRttiDataMember Read FMember;
  end;

  { TJSONExtClassMap }

  TJSONExtClassMap = Class(TJSONClassMap)
  Private
    procedure ApplyAttributes(aEntry : TJSONExtPropertyMap);
    function IncludeMember(aMember : TRttiDataMember; aKind : TJSONMemberKind; const aSelection : TJSONMemberSelection) : Boolean;
  Protected
    // Add the members selected by Selection, a JSONMembers attribute and member attributes
    procedure AddMembers; override;
  Public
    // True: maps of record types are supported
    Class Function CanMapRecords : Boolean; override;
  end;

  { TJSONExtStreamer }

  TJSONExtStreamer = Class(TJSONStreamer)
  Private
    function GetMemberKinds: TJSONMemberKinds;
    function GetMemberVisibilities: TVisibilityClasses;
    procedure SetMemberKinds(aValue: TJSONMemberKinds);
    procedure SetMemberVisibilities(aValue: TVisibilityClasses);
  Protected
    // TJSONExtClassMap
    function ClassMapClass : TJSONClassMapClass; override;
    // Value of aEntry; members read through a method and not handled by the base class use extended RTTI
    function StreamMemberValue(aInstance : Pointer; aEntry : TJSONPropertyMap) : TJSONData; override;
  Public
    // Stream the record aValue of type T
    generic Function StreamRecord<T>(const aValue : T) : TJSONObject;
  Published
    // Kinds of members of the local maps
    Property MemberKinds : TJSONMemberKinds Read GetMemberKinds Write SetMemberKinds default [jmkProperties];
    // Visibilities of members of the local maps
    Property MemberVisibilities : TVisibilityClasses Read GetMemberVisibilities Write SetMemberVisibilities default [vcPublic,vcPublished];
  end;

  { TJSONExtDeStreamer }

  TJSONExtDeStreamer = Class(TJSONDeStreamer)
  Private
    function GetMemberKinds: TJSONMemberKinds;
    function GetMemberVisibilities: TVisibilityClasses;
    procedure SetMemberKinds(aValue: TJSONMemberKinds);
    procedure SetMemberVisibilities(aValue: TVisibilityClasses);
    function NeedsValue(aInstance : Pointer; aEntry : TJSONPropertyMap) : Boolean;
  Protected
    // TJSONExtClassMap
    function ClassMapClass : TJSONClassMapClass; override;
    // Store aData in aEntry; members written through a method and not handled by the base class use extended RTTI
    procedure RestoreMemberValue(aInstance : Pointer; aEntry : TJSONPropertyMap; aData : TJSONData); override;
    // Clear aEntry; members written through a method and not handled by the base class use extended RTTI
    procedure ClearMemberValue(aInstance : Pointer; aEntry : TJSONPropertyMap); override;
  Public
    // Fill the record aValue of type T from JSON
    generic Procedure DestreamRecord<T>(const JSON : TJSONObject; var aValue : T);
  Published
    // Kinds of members of the local maps
    Property MemberKinds : TJSONMemberKinds Read GetMemberKinds Write SetMemberKinds default [jmkProperties];
    // Visibilities of members of the local maps
    Property MemberVisibilities : TVisibilityClasses Read GetMemberVisibilities Write SetMemberVisibilities default [vcPublic,vcPublished];
  end;

// Make aClass known by name to the JSONConverter and JSONItemClass attributes
Procedure RegisterJSONClass(aClass : TClass);
// Class registered with RegisterJSONClass or Classes.RegisterClass under aName, Nil if there is none
Function FindJSONClass(const aName : String) : TClass;

implementation

ResourceString
  SErrUnknownJSONClass = 'Unknown class "%s" in attribute of member "%s"';
  SErrNotAConverter = 'Class "%s" in attribute of member "%s" is not a TJSONPropertyConverter';

Const
  // Type kinds JSON cannot represent: members of these kinds are skipped unless enabled in a cloned map.
  SkipKinds = [tkUnknown,tkPointer,tkProcVar,tkMethod,tkInterface,tkInterfaceRaw,tkObject,tkHelper,tkFile];

Var
  GContext : TRttiContext;
  GClasses : TFPList;
{$IF DECLARED(InitCriticalSection)}
  GLock : TRTLCriticalSection;
{$ENDIF}


// Enter the lock for building maps and the class registry.
procedure LockBuild;

begin
{$IF DECLARED(InitCriticalSection)}
  EnterCriticalSection(GLock);
{$ENDIF}
end;


// Leave the lock for building maps and the class registry.
procedure UnlockBuild;

begin
{$IF DECLARED(InitCriticalSection)}
  LeaveCriticalSection(GLock);
{$ENDIF}
end;


Procedure RegisterJSONClass(aClass : TClass);

begin
  LockBuild;
  try
    if GClasses.IndexOf(aClass)<0 then
      GClasses.Add(aClass);
  finally
    UnlockBuild;
  end;
end;


Function FindJSONClass(const aName : String) : TClass;

Var
  I : Integer;

begin
  Result:=Nil;
  LockBuild;
  try
    I:=GClasses.Count-1;
    While (Result=Nil) and (I>=0) do
      begin
      if SameText(TClass(GClasses[I]).ClassName,aName) then
        Result:=TClass(GClasses[I]);
      Dec(I);
      end;
  finally
    UnlockBuild;
  end;
  if Result=Nil then
    Result:=GetClass(aName);
end;


{ JSONNameAttribute }

constructor JSONNameAttribute.Create(const aName: String);

begin
  FName:=aName;
end;


{ JSONDirectionAttribute }

constructor JSONDirectionAttribute.Create(aDirection: TJSONMapDirection);

begin
  FDirection:=aDirection;
end;


{ JSONConverterAttribute }

constructor JSONConverterAttribute.Create(const aConverterName: String);

begin
  FConverterName:=aConverterName;
end;


{ JSONItemClassAttribute }

constructor JSONItemClassAttribute.Create(const aClassName: String);

begin
  FItemClassName:=aClassName;
end;


{ JSONDateTimeFormatAttribute }

constructor JSONDateTimeFormatAttribute.Create(const aFormat: String);

begin
  FFormat:=aFormat;
end;


{ JSONMembersAttribute }

constructor JSONMembersAttribute.Create(aKinds: TJSONMemberKinds; aVisibilities: TVisibilityClasses);

begin
  FKinds:=aKinds;
  FVisibilities:=aVisibilities;
end;


{ TJSONExtPropertyMap }

constructor TJSONExtPropertyMap.CreateExt(aClassMap: TJSONClassMap; aMember: TRttiDataMember);

begin
  FMember:=aMember;
  if aMember is TRttiProperty then
    CreateMember(aClassMap,aMember.Name,aMember.DataType.Handle,PPropInfo(aMember.Handle),-1)
  else
    CreateMember(aClassMap,aMember.Name,aMember.DataType.Handle,Nil,TRttiField(aMember).Offset);
end;


{ TJSONExtClassMap }

class function TJSONExtClassMap.CanMapRecords: Boolean;

begin
  Result:=True;
end;


function TJSONExtClassMap.IncludeMember(aMember: TRttiDataMember; aKind: TJSONMemberKind;
  const aSelection: TJSONMemberSelection): Boolean;

begin
  if (aMember.DataType=Nil) or aMember.HasAttribute(JSONExcludeAttribute) then
    Exit(False);
  if aMember.HasAttribute(JSONIncludeAttribute) then
    Exit(True);
  Result:=(aKind in aSelection.Kinds) and (TVisibilityClass(Ord(aMember.Visibility)) in aSelection.Visibilities);
end;


procedure TJSONExtClassMap.ApplyAttributes(aEntry: TJSONExtPropertyMap);

Var
  lAttr : TCustomAttribute;
  lClass : TClass;
  lMember : TRttiDataMember;

begin
  lMember:=aEntry.Member;
  if aEntry.Kind in SkipKinds then
    aEntry.Direction:=jmdSkip
  else if not lMember.IsReadable then
    aEntry.Direction:=jmdDestreamOnly
  else if not lMember.IsWritable and (aEntry.Kind<>tkClass) then
    aEntry.Direction:=jmdStreamOnly;
  For lAttr in lMember.GetAttributes do
    if lAttr is JSONNameAttribute then
      aEntry.JSONName:=JSONNameAttribute(lAttr).Name
    else if lAttr is JSONDirectionAttribute then
      aEntry.Direction:=JSONDirectionAttribute(lAttr).Direction
    else if lAttr is JSONDateTimeFormatAttribute then
      aEntry.DateTimeFormat:=JSONDateTimeFormatAttribute(lAttr).Format
    else if lAttr is JSONConverterAttribute then
      begin
      lClass:=FindJSONClass(JSONConverterAttribute(lAttr).ConverterName);
      if lClass=Nil then
        Raise EJSONRTTI.CreateFmt(SErrUnknownJSONClass,[JSONConverterAttribute(lAttr).ConverterName,lMember.Name]);
      if not lClass.InheritsFrom(TJSONPropertyConverter) then
        Raise EJSONRTTI.CreateFmt(SErrNotAConverter,[lClass.ClassName,lMember.Name]);
      aEntry.Converter:=TJSONPropertyConverterClass(lClass);
      end
    else if lAttr is JSONItemClassAttribute then
      begin
      lClass:=FindJSONClass(JSONItemClassAttribute(lAttr).ItemClassName);
      if lClass=Nil then
        Raise EJSONRTTI.CreateFmt(SErrUnknownJSONClass,[JSONItemClassAttribute(lAttr).ItemClassName,lMember.Name]);
      aEntry.ItemClass:=lClass;
      end;
end;


procedure TJSONExtClassMap.AddMembers;

Var
  lType : TRttiType;
  lSelection : TJSONMemberSelection;
  lMembersAttr : JSONMembersAttribute;
  lNames : TStringList;
  lProp : TRttiProperty;
  lField : TRttiField;
  lIsRecord : Boolean;

  procedure AddEntryFor(aMember : TRttiDataMember);

  Var
    lEntry : TJSONExtPropertyMap;

  begin
    if lNames.IndexOf(aMember.Name)>=0 then
      Exit;
    lNames.Add(aMember.Name);
    lEntry:=TJSONExtPropertyMap.CreateExt(Self,aMember);
    AddEntry(lEntry);
    ApplyAttributes(lEntry);
  end;

begin
  if TypeInfo=Nil then
    Exit;
  LockBuild;
  try
    lType:=GContext.GetType(TypeInfo);
    if lType=Nil then
      Exit;
    lIsRecord:=InstanceClass=Nil;
    lSelection:=Selection;
    lMembersAttr:=JSONMembersAttribute(lType.GetAttribute(JSONMembersAttribute));
    if Assigned(lMembersAttr) then
      begin
      lSelection.Kinds:=lMembersAttr.Kinds;
      lSelection.Visibilities:=lMembersAttr.Visibilities;
      end
    else if lIsRecord then
      lSelection.Kinds:=[jmkFields];
    lNames:=TStringList.Create;
    try
      lNames.CaseSensitive:=False;
      lNames.Sorted:=True;
      For lProp in lType.GetProperties do
        if not lProp.IsClassProperty and IncludeMember(lProp,jmkProperties,lSelection) then
          AddEntryFor(lProp);
      For lField in lType.GetFields do
        if IncludeMember(lField,jmkFields,lSelection) then
          AddEntryFor(lField);
    finally
      lNames.Free;
    end;
    SortEntries;
  finally
    UnlockBuild;
  end;
end;


{ TJSONExtStreamer }

function TJSONExtStreamer.GetMemberKinds: TJSONMemberKinds;

begin
  Result:=MemberSelection.Kinds;
end;


function TJSONExtStreamer.GetMemberVisibilities: TVisibilityClasses;

begin
  Result:=MemberSelection.Visibilities;
end;


procedure TJSONExtStreamer.SetMemberKinds(aValue: TJSONMemberKinds);

Var
  lSelection : TJSONMemberSelection;

begin
  lSelection:=MemberSelection;
  lSelection.Kinds:=aValue;
  MemberSelection:=lSelection;
end;


procedure TJSONExtStreamer.SetMemberVisibilities(aValue: TVisibilityClasses);

Var
  lSelection : TJSONMemberSelection;

begin
  lSelection:=MemberSelection;
  lSelection.Visibilities:=aValue;
  MemberSelection:=lSelection;
end;


function TJSONExtStreamer.ClassMapClass: TJSONClassMapClass;

begin
  Result:=TJSONExtClassMap;
end;


function TJSONExtStreamer.StreamMemberValue(aInstance: Pointer; aEntry: TJSONPropertyMap): TJSONData;

Var
  lValue : TValue;

begin
  if (aEntry is TJSONExtPropertyMap) and not UsePropertyAccess(aEntry) and (MemberAddress(aInstance,aEntry)=Nil) then
    begin
    lValue:=TJSONExtPropertyMap(aEntry).Member.GetValue(aInstance);
    Result:=StreamElement(lValue.GetReferenceToRawData,aEntry.TypeInfo);
    end
  else
    Result:=inherited StreamMemberValue(aInstance,aEntry);
end;


generic function TJSONExtStreamer.StreamRecord<T>(const aValue: T): TJSONObject;

begin
  Result:=RecordToJSON(aValue,TypeInfo(T));
end;


{ TJSONExtDeStreamer }

function TJSONExtDeStreamer.GetMemberKinds: TJSONMemberKinds;

begin
  Result:=MemberSelection.Kinds;
end;


function TJSONExtDeStreamer.GetMemberVisibilities: TVisibilityClasses;

begin
  Result:=MemberSelection.Visibilities;
end;


procedure TJSONExtDeStreamer.SetMemberKinds(aValue: TJSONMemberKinds);

Var
  lSelection : TJSONMemberSelection;

begin
  lSelection:=MemberSelection;
  lSelection.Kinds:=aValue;
  MemberSelection:=lSelection;
end;


procedure TJSONExtDeStreamer.SetMemberVisibilities(aValue: TVisibilityClasses);

Var
  lSelection : TJSONMemberSelection;

begin
  lSelection:=MemberSelection;
  lSelection.Visibilities:=aValue;
  MemberSelection:=lSelection;
end;


function TJSONExtDeStreamer.ClassMapClass: TJSONClassMapClass;

begin
  Result:=TJSONExtClassMap;
end;


function TJSONExtDeStreamer.NeedsValue(aInstance: Pointer; aEntry: TJSONPropertyMap): Boolean;

begin
  Result:=(aEntry is TJSONExtPropertyMap) and not UsePropertyAccess(aEntry) and (MemberWriteAddress(aInstance,aEntry)=Nil);
end;


procedure TJSONExtDeStreamer.RestoreMemberValue(aInstance: Pointer; aEntry: TJSONPropertyMap; aData: TJSONData);

Var
  lMember : TRttiDataMember;
  lValue : TValue;
  lOwner : TObject;

begin
  if not NeedsValue(aInstance,aEntry) then
    begin
    inherited RestoreMemberValue(aInstance,aEntry,aData);
    Exit;
    end;
  if aData.JSONType=jtNull then
    begin
    if jdoNullClearsProperty in ActiveOptions then
      ClearMemberValue(aInstance,aEntry);
    Exit;
    end;
  lMember:=TJSONExtPropertyMap(aEntry).Member;
  if lMember.IsReadable then
    lValue:=lMember.GetValue(aInstance)
  else
    TValue.Make(Nil,aEntry.TypeInfo,lValue);
  if Assigned(aEntry.ClassMap.InstanceClass) then
    lOwner:=TObject(aInstance)
  else
    lOwner:=Nil;
  DestreamElement(lOwner,Nil,lValue.GetReferenceToRawData,aEntry.TypeInfo,aData);
  lMember.SetValue(aInstance,lValue);
end;


procedure TJSONExtDeStreamer.ClearMemberValue(aInstance: Pointer; aEntry: TJSONPropertyMap);

Var
  lValue : TValue;

begin
  if not NeedsValue(aInstance,aEntry) then
    begin
    inherited ClearMemberValue(aInstance,aEntry);
    Exit;
    end;
  TValue.Make(Nil,aEntry.TypeInfo,lValue);
  TJSONExtPropertyMap(aEntry).Member.SetValue(aInstance,lValue);
end;


generic procedure TJSONExtDeStreamer.DestreamRecord<T>(const JSON: TJSONObject; var aValue: T);

begin
  JSONToRecord(JSON,aValue,TypeInfo(T));
end;


initialization
{$IF DECLARED(InitCriticalSection)}
  InitCriticalSection(GLock);
{$ENDIF}
  GContext:=TRttiContext.Create(False);
  GClasses:=TFPList.Create;
finalization
  FreeAndNil(GClasses);
  GContext.Free;
{$IF DECLARED(InitCriticalSection)}
  DoneCriticalSection(GLock);
{$ENDIF}
end.
