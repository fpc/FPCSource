{$IFNDEF FPC_DOTTEDUNITS}
unit fpJsonRtti;
{$ENDIF FPC_DOTTEDUNITS}
{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2022 by Michael van Canney and other members of the
    Free Pascal development team

    Json RTTI support

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$mode objfpc}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Contnrs, System.TypInfo, FpJson.Data, Fcl.RttiUtils, FpJson.Parser;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, contnrs, typinfo, fpjson, rttiutils, jsonparser;
{$ENDIF FPC_DOTTEDUNITS}

Const
  RFC3339DateTimeFormat = 'yyyy"-"mm"-"dd"T"hh":"nn":"ss';
  RFC3339DateTimeFormatMsec = RFC3339DateTimeFormat+'.zzz';
  RFC3339DateFormat = 'yyyy"-"mm"-"dd';
  RFC3339TimeFormat = 'hh":"nn":"ss';


Type
  // Kind of date/time value a float type represents.
  TJSONDateTimeKind = (dtkNone,dtkDateTime,dtkDate,dtkTime);

  TJSONStreamEvent = Procedure (Sender : TObject; AObject : TObject; JSON : TJSONObject) of object;
  TJSONPropertyEvent = Procedure (Sender : TObject; AObject : TObject; Info : PPropInfo; var Res : TJSONData) of object;

  TJSONStreamOption = (jsoStreamChildren,         // If set, children will be streamed in 'Children' Property
                       jsoEnumeratedAsInteger,    // Write enumerated as integer. Default is string.
                       jsoSetAsString,            // Write Set as a string. Default is an array.
                       jsoSetEnumeratedAsInteger, // Write enumerateds in set array as integers.
                       jsoSetBrackets,            // Use brackets when creating set as array
                       jsoComponentsInline,       // Always stream components inline. Default is to stream name, unless csSubcomponent in ComponentStyle
                       jsoTStringsAsArray,        // Stream TStrings as an array of strings. Associated objects are not streamed.
                       jsoTStringsAsObject,       // Stream TStrings as an object : string = { object }
                       jsoDateTimeAsString,       // Format a TDateTime value as a string
                       jsoUseFormatString,        // Use FormatString when creating JSON strings.
                       jsoCheckEmptyDateTime,     // If TDateTime value is empty and jsoDateTimeAsString is used, 0 date returns empty string
                       jsoLegacyDateTime,         // Set this to enable old date/time formatting. Current behaviour is to save date/time as a ISO 9601 value.
                       jsoLowerPropertyNames,     // Set this to force lowercase names when streaming to JSON.
                       jsoStreamTList,            // Set this to assume that TList contains a list of TObjects. Use with care!
                       jsoStripUnderscorePrefix   // Remove a leading underscore from property names when streaming to JSON.
                       );
  TJSONStreamOptions = Set of TJSONStreamOption;

  TJSONDestreamOption = (jdoCaseInsensitive,
                         jdoIgnorePropertyErrors,
                         jdoIgnoreNulls,
                         jdoNullClearsProperty,      // Null clears the property: frees owned objects, empties dynamic arrays.
                         jdoErrorOnUnknownProperty,  // Raise an error for JSON members without a matching property.
                         jdoStripUnderscorePrefix,   // Property _Name also matches JSON member Name.
                         jdoFreeReplacedObjects      // Free the objects in a dynamic array that is replaced or cleared.
                         );
  TJSONDestreamOptions = set of TJSONDestreamOption;

  TJSONStreamer = Class;
  TJSONDeStreamer = Class;
  TJSONPropertyMap = Class;
  TJSONClassMap = Class;

  // Directions in which a mapped property is handled.
  TJSONMapDirection = (jmdBoth, jmdStreamOnly, jmdDestreamOnly, jmdSkip);

  // Settings of a class or property map.
  TJSONMapSetting = (jmsStreamOptions, jmsDestreamOptions, jmsDateTimeFormat);
  TJSONMapSettingSet = set of TJSONMapSetting;

  // Value of property aEntry of aObject. Nil omits the property.
  TJSONStreamPropertyHandler = Function (aStreamer : TJSONStreamer; aObject : TObject; aEntry : TJSONPropertyMap) : TJSONData of object;
  // Store aData in property aEntry of aObject.
  TJSONDestreamPropertyHandler = Procedure (aDestreamer : TJSONDeStreamer; aObject : TObject; aEntry : TJSONPropertyMap; aData : TJSONData) of object;

  { TJSONPropertyConverter }

  TJSONPropertyConverter = Class
  Public
    // Value of property aEntry of aObject. Nil omits the property.
    Class Function StreamValue(aStreamer : TJSONStreamer; aObject : TObject; aEntry : TJSONPropertyMap) : TJSONData; virtual;
    // Store aData in property aEntry of aObject.
    Class Procedure DestreamValue(aDestreamer : TJSONDeStreamer; aObject : TObject; aEntry : TJSONPropertyMap; aData : TJSONData); virtual;
  end;
  TJSONPropertyConverterClass = Class of TJSONPropertyConverter;

  { TJSONListManipulator }

  TJSONListManipulator = Class
  Public
    // Number of items in aList
    Function Count(aList : TObject) : Integer; virtual; abstract;
    // Item aIndex of aList
    Function GetItem(aList : TObject; aIndex : Integer) : TObject; virtual; abstract;
    // Append aItem to aList
    Procedure AddItem(aList, aItem : TObject); virtual; abstract;
    // Remove all items from aList
    Procedure Clear(aList : TObject); virtual; abstract;
    // Class of the items of aList, Nil if unknown
    Function ItemClass(aList : TObject) : TClass; virtual;
    // New item of class aClass for aList, Nil if this manipulator cannot create it
    Function CreateItem(aList : TObject; aClass : TClass) : TObject; virtual;
    // True if Clear frees the items of aList
    Function OwnsItems(aList : TObject) : Boolean; virtual;
  end;

  { TJSONObjectListManipulator }

  TJSONObjectListManipulator = Class(TJSONListManipulator)
  Public
    // Number of items in the TObjectList aList
    Function Count(aList : TObject) : Integer; override;
    // Item aIndex of the TObjectList aList
    Function GetItem(aList : TObject; aIndex : Integer) : TObject; override;
    // Append aItem to the TObjectList aList
    Procedure AddItem(aList, aItem : TObject); override;
    // Remove all items from the TObjectList aList
    Procedure Clear(aList : TObject); override;
    // OwnsObjects of the TObjectList aList
    Function OwnsItems(aList : TObject) : Boolean; override;
  end;

  { TJSONFPObjectListManipulator }

  TJSONFPObjectListManipulator = Class(TJSONListManipulator)
  Public
    // Number of items in the TFPObjectList aList
    Function Count(aList : TObject) : Integer; override;
    // Item aIndex of the TFPObjectList aList
    Function GetItem(aList : TObject; aIndex : Integer) : TObject; override;
    // Append aItem to the TFPObjectList aList
    Procedure AddItem(aList, aItem : TObject); override;
    // Remove all items from the TFPObjectList aList
    Procedure Clear(aList : TObject); override;
    // OwnsObjects of the TFPObjectList aList
    Function OwnsItems(aList : TObject) : Boolean; override;
  end;

  { TJSONGObjectListManipulator }

  // Manipulator for any list class TList with Add, Count, Items[] and Clear, holding TItem instances.
  // OwnsItems returns True: override it for lists that do not free their items.
  generic TJSONGObjectListManipulator<TList; TItem : class> = Class(TJSONListManipulator)
  Public
    // Number of items in aList
    Function Count(aList : TObject) : Integer; override;
    // Item aIndex of aList
    Function GetItem(aList : TObject; aIndex : Integer) : TObject; override;
    // Append aItem to aList
    Procedure AddItem(aList, aItem : TObject); override;
    // Remove all items from aList
    Procedure Clear(aList : TObject); override;
    // TItem
    Function ItemClass(aList : TObject) : TClass; override;
    // TItem.Create when aClass is Nil or TItem
    Function CreateItem(aList : TObject; aClass : TClass) : TObject; override;
    // True
    Function OwnsItems(aList : TObject) : Boolean; override;
  end;

  { TJSONListDef }

  TJSONListDef = Class
  Private
    FItemClass: TClass;
    FListClass: TClass;
    FManipulator: TJSONListManipulator;
  Public
    // Creates a definition; it owns aManipulator.
    Constructor Create(aListClass : TClass; aManipulator : TJSONListManipulator; aItemClass : TClass);
    // Frees the manipulator
    Destructor Destroy; override;
    // Registered list class
    Property ListClass : TClass Read FListClass;
    // Manipulator for lists of ListClass and its descendants
    Property Manipulator : TJSONListManipulator Read FManipulator;
    // Class of new items when destreaming, Nil if not registered
    Property ItemClass : TClass Read FItemClass;
  end;

  { TJSONMapSettings }

  TJSONMapSettings = Class
  Private
    FData: Pointer;
    FDateTimeFormat: TJSONStringType;
    FDestreamOptions: TJSONDestreamOptions;
    FStreamOptions: TJSONStreamOptions;
    procedure SetDateTimeFormat(const aValue: TJSONStringType);
    procedure SetDestreamOptions(aValue: TJSONDestreamOptions);
    procedure SetStreamOptions(aValue: TJSONStreamOptions);
  Protected
    procedure CheckWritable; virtual; abstract;
    procedure SettingChanged(aSetting : TJSONMapSetting); virtual;
  Public
    // Options used when streaming
    Property StreamOptions : TJSONStreamOptions Read FStreamOptions Write SetStreamOptions;
    // Options used when destreaming
    Property DestreamOptions : TJSONDestreamOptions Read FDestreamOptions Write SetDestreamOptions;
    // Date/time format, see TJSONStreamer.DateTimeFormat and TJSONDeStreamer.DateTimeFormat
    Property DateTimeFormat : TJSONStringType Read FDateTimeFormat Write SetDateTimeFormat;
    // Free for use by the application
    Property Data : Pointer Read FData Write FData;
  end;

  { TJSONPropertyMap }

  TJSONPropertyMap = Class(TJSONMapSettings)
  Private
    FClassMap: TJSONClassMap;
    FConverter: TJSONPropertyConverterClass;
    FDateTimeKind: TJSONDateTimeKind;
    FDirection: TJSONMapDirection;
    FHasJSONName: Boolean;
    FItemClass: TClass;
    FJSONName: TJSONStringType;
    FOnDestream: TJSONDestreamPropertyHandler;
    FOnStream: TJSONStreamPropertyHandler;
    FOwnSettings: TJSONMapSettingSet;
    FPropInfo: PPropInfo;
    FPropertyName: TJSONStringType;
    FReadAltName: TJSONStringType;
    FReadName: TJSONStringType;
    FReadNameUnique: Boolean;
    FStreamName: TJSONStringType;
    function GetJSONName: TJSONStringType;
    function GetKind: TTypeKind;
    procedure SetConverter(aValue: TJSONPropertyConverterClass);
    procedure SetDirection(aValue: TJSONMapDirection);
    procedure SetItemClass(aValue: TClass);
    procedure SetJSONName(const aValue: TJSONStringType);
    procedure SetOnDestream(aValue: TJSONDestreamPropertyHandler);
    procedure SetOnStream(aValue: TJSONStreamPropertyHandler);
  Protected
    procedure CheckWritable; override;
    procedure SettingChanged(aSetting : TJSONMapSetting); override;
    procedure Prepare;
    procedure AssignEntry(aSource : TJSONPropertyMap);
  Public
    // Creates the entry for property aPropInfo, with the settings of aClassMap.
    Constructor Create(aClassMap : TJSONClassMap; aPropInfo : PPropInfo);
    // Class map this entry belongs to
    Property ClassMap : TJSONClassMap Read FClassMap;
    // Property information
    Property PropInfo : PPropInfo Read FPropInfo;
    // Name of the property
    Property PropertyName : TJSONStringType Read FPropertyName;
    // Type kind of the property
    Property Kind : TTypeKind Read GetKind;
    // Date/time kind of the property, dtkNone for other types
    Property DateTimeKind : TJSONDateTimeKind Read FDateTimeKind;
    // Name of the JSON member, in both directions. Defaults to the property name, adapted to StreamOptions.
    Property JSONName : TJSONStringType Read GetJSONName Write SetJSONName;
    // Directions in which the property is handled
    Property Direction : TJSONMapDirection Read FDirection Write SetDirection;
    // Converter for the value, used when no handler is set
    Property Converter : TJSONPropertyConverterClass Read FConverter Write SetConverter;
    // Handler producing the JSON value
    Property OnStream : TJSONStreamPropertyHandler Read FOnStream Write SetOnStream;
    // Handler storing the JSON value
    Property OnDestream : TJSONDestreamPropertyHandler Read FOnDestream Write SetOnDestream;
    // Class of the items created when destreaming a list property, Nil to use the list registration
    Property ItemClass : TClass Read FItemClass Write SetItemClass;
    // Name written when streaming; set when the class map is frozen
    Property StreamName : TJSONStringType Read FStreamName;
  end;

  // Member of a JSON object matched to a class map entry.
  TJSONNameSlot = record
    Name : TJSONStringType;
    Entry : Integer;
    Quality : Byte;
  end;
  TJSONNameSlotArray = Array of TJSONNameSlot;

  { TJSONClassMap }

  TJSONClassMap = Class(TJSONMapSettings)
  Private
    FAutoCreated: Boolean;
    FEntries: Array of TJSONPropertyMap;
    FFrozen: Boolean;
    FInstanceClass: TClass;
    FLowerNames: TJSONNameSlotArray;
    FNames: TJSONNameSlotArray;
    function GetCount: Integer;
    function GetEntry(aIndex : Integer): TJSONPropertyMap;
  Protected
    procedure CheckWritable; override;
    procedure SettingChanged(aSetting : TJSONMapSetting); override;
  Public
    // Creates entries for the published properties of aClass, in alphabetical order.
    Constructor Create(aClass : TClass; aStreamOptions : TJSONStreamOptions; aDestreamOptions : TJSONDestreamOptions; const aDateTimeFormat : TJSONStringType);
    // Frees the entries
    Destructor Destroy; override;
    // Unfrozen copy of this map
    Function Clone : TJSONClassMap;
    // Make the map read-only and prepare the names for lookup
    Procedure Freeze;
    // Entry for property aPropertyName (case insensitive), Nil if there is none
    Function Find(const aPropertyName : TJSONStringType) : TJSONPropertyMap;
    // Class whose properties are mapped
    Property InstanceClass : TClass Read FInstanceClass;
    // Number of entries
    Property Count : Integer Read GetCount;
    // Entries, in alphabetical order of the property names
    Property Entries[aIndex : Integer] : TJSONPropertyMap Read GetEntry; default;
    // True once the map is read-only
    Property Frozen : Boolean Read FFrozen;
    // True if the map was created by TJSONMapping for a class that was not registered
    Property AutoCreated : Boolean Read FAutoCreated;
  end;

  { TJSONClassMapTable }

  TJSONClassMapTable = Class
  Private
    FCount: Integer;
    FSlots: Array of TJSONClassMap;
    procedure Grow;
    procedure Insert(aMap : TJSONClassMap);
  Public
    // Creates a table with room for aCount maps.
    Constructor Create(aCount : Integer);
    // Map for aClass, Nil if there is none
    Function Find(aClass : TClass) : TJSONClassMap;
    // Map for aClass with exactly the given class settings, Nil if there is none
    Function FindSettings(aClass : TClass; aStreamOptions : TJSONStreamOptions; aDestreamOptions : TJSONDestreamOptions; const aDateTimeFormat : TJSONStringType) : TJSONClassMap;
    // Add aMap; its class must not be in the table yet
    Procedure Add(aMap : TJSONClassMap);
    // Free all maps in the table
    Procedure FreeMaps;
    // Number of maps
    Property Count : Integer Read FCount;
  end;

  { TJSONMapping }

  TJSONMapping = Class
  Private
    Type
      TRebuildMode = (rmKeep, rmDropAuto, rmDropAll);
  Private
    FDateTimeFormat: TJSONStringType;
    FDestreamOptions: TJSONDestreamOptions;
    FListDefs: TFPList;
    FListTable: TObject;
    FLock: TRTLCriticalSection;
    FRetired: TFPList;
    FStreamOptions: TJSONStreamOptions;
    FTable: TJSONClassMapTable;
    procedure Rebuild(aRemove : TClass; aMode : TRebuildMode; aAdd : TJSONClassMap);
    procedure PublishListTable(aTable : TObject);
    function IndexOfListDef(aListClass : TClass) : Integer;
    procedure SetDateTimeFormat(const aValue: TJSONStringType);
    procedure SetDestreamOptions(aValue: TJSONDestreamOptions);
    procedure SetStreamOptions(aValue: TJSONStreamOptions);
  Protected
    // Shared map of aClass with the given settings, created and published on first use
    Function GetSettingsMap(aClass : TClass; aStreamOptions : TJSONStreamOptions; aDestreamOptions : TJSONDestreamOptions; const aDateTimeFormat : TJSONStringType) : TJSONClassMap;
  Public
    // Creates an empty mapping
    Constructor Create;
    // Frees all maps, including replaced ones
    Destructor Destroy; override;
    // New, unfrozen map for aClass with the default settings
    Function CreateClassMap(aClass : TClass) : TJSONClassMap;
    // Freeze aMap and publish it, replacing the map of its class. The mapping owns aMap afterwards.
    Procedure RegisterClassMap(aMap : TJSONClassMap);
    // Remove the map of aClass
    Procedure UnregisterClass(aClass : TClass);
    // Registered map of aClass, Nil if there is none. Does not lock.
    Function FindClassMap(aClass : TClass) : TJSONClassMap;
    // Map of aClass, registered with the default settings if there is none
    Function GetClassMap(aClass : TClass) : TJSONClassMap;
    // Remove all maps. List registrations are kept.
    Procedure Clear;
    // Use aManipulator for lists of class aListClass and its descendants, replacing an earlier registration.
    // The mapping owns aManipulator. aItemClass is the class of new items when destreaming.
    Function RegisterListClass(aListClass : TClass; aManipulator : TJSONListManipulator; aItemClass : TClass = Nil) : TJSONListDef;
    // Remove the registration of aListClass
    Procedure UnregisterListClass(aListClass : TClass);
    // Definition for aClass or its nearest registered ancestor, Nil if aClass is no registered list
    Function FindListDef(aClass : TClass) : TJSONListDef;
    // Default stream options for new maps. Setting it removes the automatically created maps.
    Property StreamOptions : TJSONStreamOptions Read FStreamOptions Write SetStreamOptions;
    // Default destream options for new maps. Setting it removes the automatically created maps.
    Property DestreamOptions : TJSONDestreamOptions Read FDestreamOptions Write SetDestreamOptions;
    // Default date/time format for new maps. Setting it removes the automatically created maps.
    Property DateTimeFormat : TJSONStringType Read FDateTimeFormat Write SetDateTimeFormat;
  end;

  { TJSONFiler }

  TJSONFiler = Class(TComponent)
  Private
    FActiveSettings: TJSONMapSettings;
    FDepth: Integer;
    FLocalMaps: TJSONClassMapTable;
    FLocalMapsStale: Boolean;
    FUseGlobalMapping: Boolean;
    procedure ClearLocalMaps;
  Protected
    Procedure Error(Const Msg : String);
    Procedure Error(Const FMT : String;  Args : Array of const);
    // Discard the local class maps once no object is being handled.
    procedure InvalidateLocalMaps;
    // Unfrozen local map for aClass, built from the instance settings.
    function CreateLocalClassMap(aClass : TClass) : TJSONClassMap; virtual; abstract;
    // Process-wide map for aClass with the instance settings, Nil if the instance needs a map of its own.
    function GetSharedClassMap(aClass : TClass) : TJSONClassMap; virtual; abstract;
    // Class map for aClass: global or local depending on UseGlobalMapping.
    function GetClassMap(aClass : TClass) : TJSONClassMap;
    procedure EnterObject;
    procedure LeaveObject;
    // Settings of the class or property being handled, Nil outside an object
    Property ActiveSettings : TJSONMapSettings Read FActiveSettings Write FActiveSettings;
  Public
    // Frees the private class maps
    Destructor Destroy; override;
  Published
    // Use the class maps of JSONMapping instead of maps built from the instance settings.
    Property UseGlobalMapping : Boolean Read FUseGlobalMapping Write FUseGlobalMapping default False;
  end;

  { TJSONStreamer }

  TJSONStreamer = Class(TJSONFiler)
  private
    FAfterStreamObject: TJSONStreamEvent;
    FBeforeStreamObject: TJSONStreamEvent;
    FChildProperty: String;
    FDateTimeFormat: String;
    FOnStreamProperty: TJSONPropertyEvent;
    FOptions: TJSONStreamOptions;
    function GetChildProperty: String;
    function IsChildStored: boolean;
    function StreamChildren(AComp: TComponent): TJSONArray;
    function GetActiveOptions: TJSONStreamOptions;
    function GetActiveDateTimeFormat: String;
    procedure SetDateTimeFormat(const aValue: String);
    procedure SetOptions(aValue: TJSONStreamOptions);
    function ExportPropertyNameOverridden: Boolean;
  protected
    function CreateLocalClassMap(aClass : TClass) : TJSONClassMap; override;
    function GetSharedClassMap(aClass : TClass) : TJSONClassMap; override;
    // Value of mapped property aEntry of AObject: handler, converter or RTTI.
    function StreamMappedProperty(Const AObject : TObject; aEntry : TJSONPropertyMap) : TJSONData; virtual;
    function StreamClassProperty(Const AObject: TObject): TJSONData; virtual;
    Function StreamProperty(Const AObject : TObject; Const PropertyName : String) : TJSONData;
    Function StreamProperty(Const AObject : TObject; PropertyInfo : PPropInfo) : TJSONData;
    Function FormatDateProp(const DateTime : TDateTime) : TJSONString;
    Function FormatDateProp(const DateTime : TDateTime; aKind : TJSONDateTimeKind) : TJSONString;
    function StreamEnumValue(aTypeInfo : PTypeInfo; aValue : Integer) : TJSONData;
    function StreamSetElements(aTypeInfo : PTypeInfo; const aElements : TBytes) : TJSONData;
    function StreamFloatValue(aTypeInfo : PTypeInfo; aValue : Extended) : TJSONData;
    // Stream the dynamic array aArray of type aTypeInfo.
    function StreamDynArray(aArray : Pointer; aTypeInfo : PTypeInfo) : TJSONArray; virtual;
    // Stream the value of type aTypeInfo located at aElement.
    function StreamElement(aElement : Pointer; aTypeInfo : PTypeInfo) : TJSONData; virtual;
    // Name used in JSON for property aName.
    function ExportPropertyName(const aName : TJSONStringType) : TJSONStringType; virtual;
    // Options in effect for the object or property being streamed
    Property ActiveOptions : TJSONStreamOptions Read GetActiveOptions;
    // Date/time format in effect for the object or property being streamed
    Property ActiveDateTimeFormat : String Read GetActiveDateTimeFormat;
  Public
    Constructor Create(AOwner : TComponent); override;
    Destructor Destroy;override;
    //
    // Basic functions
    //
    // Use RTTI to stream object.
    // If AObject is of type TStrings or TCollection, special treatment occurs:
    // TStrings results in { Strings: [S,S,S] } or { Strings: { "S1" : O1, "S2" : O2 }} depending on Options.
    // Collection results in { Items: [I,I,I] }
    Function ObjectToJSON(Const AObject : TObject) : TJSONObject;
    // Stream a collection - always returns an array
    function StreamCollection(Const ACollection: TCollection): TJSONArray;
    // Stream an objectlist - always returns an array
    function StreamObjectList(Const AnObjectList: TObjectList): TJSONArray;
    // Stream the items of aList with aManipulator - always returns an array. Nil items become null.
    function StreamList(Const aList: TObject; aManipulator : TJSONListManipulator): TJSONArray;
    // Stream a List - always returns an array
    function StreamTList(Const AList: TList): TJSONArray;
    // Stream a TStrings instance as an array
    function StreamTStringsArray(Const AStrings: TStrings): TJSONArray;
    // Stream a TStrings instance as an object
    function StreamTStringsObject(Const AStrings: TStrings): TJSONObject;
    // Stream a TStrings instance. Takes into account Options.
    function StreamTStrings(Const AStrings: TStrings): TJSONData;
    // Stream a variant as JSON.
    function StreamVariant(const Data: Variant): TJSONData; virtual;
    //
    // Some utility functions.
    //
    // Call ObjectToJSON and convert result to JSON String.
    Function ObjectToJSONString(AObject : TObject) : TJSONStringType;
    // Convert TSTrings to JSON string with array or Object.
    Function StringsToJSON(Const Strings : TStrings; AsObject : Boolean = False) : TJSONStringType;
    // Convert collection to JSON string
    Function CollectionToJSON(Const ACollection : TCollection) : TJSONStringType;
    // Convert variant to JSON String
    Function VariantToJSON(Const Data : Variant) : TJSONStringType;
  Published
    // Format used when formatting DateTime values. Only used in conjunction with jsoDateTimeToString
    Property DateTimeFormat : String Read FDateTimeFormat Write SetDateTimeFormat;
    // Options to use when streaming
    Property Options : TJSONStreamOptions Read FOptions Write SetOptions;
    // Called before streaming an object with ObjectToJSON
    Property BeforeStreamObject : TJSONStreamEvent Read FBeforeStreamObject Write FBeforeStreamObject;
    // Called After streaming an object with ObjectToJSON
    Property AfterStreamObject : TJSONStreamEvent Read FAfterStreamObject Write FAfterStreamObject;
    // Called whenever a property was streamed. If Res is nil on return, no property is added.
    Property OnStreamProperty : TJSONPropertyEvent Read FOnStreamProperty Write FOnStreamProperty;
    // Property name to use when streaming child components. Default is "Children"
    Property ChildProperty : String Read GetChildProperty Write FChildProperty Stored IsChildStored;
  end;

  { TJSONDeStreamer }
  TJSONRestorePropertyEvent = Procedure (Sender : TObject; AObject : TObject; Info : PPropInfo; AValue : TJSONData; Var Handled : Boolean) of object;
  TJSONPropertyErrorEvent = Procedure (Sender : TObject; AObject : TObject; Info : PPropInfo; AValue : TJSONData; Error : Exception; Var Continue : Boolean) of object;
  TJSONGetObjectEvent = Procedure (Sender : TOBject; AObject : TObject; Info : PPropInfo; AData : TJSONObject; DataName : TJSONStringType; Var AValue : TObject) of object;
  TJSONUnknownPropertyEvent = Procedure (Sender : TObject; AObject : TObject; const AName : TJSONStringType; AValue : TJSONData; Var Handled : Boolean) of object;

  TJSONDeStreamer = Class(TJSONFiler)
  private
    FAfterReadObject: TJSONStreamEvent;
    FBeforeReadObject: TJSONStreamEvent;
    FDateTimeFormat: String;
    FOnGetObject: TJSONGetObjectEvent;
    FOnPropError: TJSONpropertyErrorEvent;
    FOnRestoreProp: TJSONRestorePropertyEvent;
    FOnUnknownProperty: TJSONUnknownPropertyEvent;
    FOptions: TJSONDestreamOptions;
    procedure DeStreamClassProperty(AObject: TObject; PropInfo: PPropInfo; PropData: TJSONData);
    function GetCaseInsensitive: Boolean;
    procedure SetCaseInsensitive(AValue: Boolean);
    function GetActiveOptions: TJSONDestreamOptions;
    function GetActiveDateTimeFormat: String;
    procedure SetDateTimeFormat(const aValue: String);
    procedure SetOptions(aValue: TJSONDestreamOptions);
    function MapPropertyOverridden: Boolean;
    procedure RestoreByProperty(const JSON: TJSONObject; AObject: TObject; aMap: TJSONClassMap);
    procedure RestoreByMember(const JSON: TJSONObject; AObject: TObject; aMap: TJSONClassMap);
  protected
    function CreateLocalClassMap(aClass : TClass) : TJSONClassMap; override;
    function GetSharedClassMap(aClass : TClass) : TJSONClassMap; override;
    // True if destreaming continues after aError in property aPropInfo.
    function ContinueAfterError(aObject : TObject; aPropInfo : PPropInfo; aData : TJSONData; aError : Exception) : Boolean;
    // Store aData in mapped property aEntry of AObject: handler, converter or RTTI.
    procedure RestoreMappedProperty(AObject : TObject; aEntry : TJSONPropertyMap; aData : TJSONData); virtual;
    // Options in effect for the object or property being destreamed
    Property ActiveOptions : TJSONDestreamOptions Read GetActiveOptions;
    // Date/time format in effect for the object or property being destreamed
    Property ActiveDateTimeFormat : String Read GetActiveDateTimeFormat;
    // Try to parse a date.
    Function ExtractDateTime(const S : String): TDateTime;
    Function ExtractDateTime(const S : String; aKind : TJSONDateTimeKind): TDateTime;
    function GetObject(AInstance : TObject; const APropName: TJSONStringType; D: TJSONObject; PropInfo: PPropInfo): TObject;
    // Instance of aClass for aData via OnGetObject, else a TComponent owned by aInstance; Nil if neither applies.
    function CreateObject(aInstance : TObject; aPropInfo : PPropInfo; aClass : TClass; const aName : TJSONStringType; aData : TJSONObject) : TObject; virtual;
    function JSONToEnumValue(aTypeInfo : PTypeInfo; aData : TJSONData; const aName : String) : Integer;
    function JSONToSetElements(aTypeInfo : PTypeInfo; aData : TJSONArray; const aName : String) : TBytes;
    procedure FreeArrayObjects(aArray : Pointer; aTypeInfo : PTypeInfo);
    // Empty aList; its items are freed first when jdoFreeReplacedObjects is set and the list does not own them.
    procedure ClearList(aList : TObject; aDef : TJSONListDef);
    // Replace aArray of type aTypeInfo with the values in aData (array or null).
    procedure DestreamDynArray(aInstance : TObject; aPropInfo : PPropInfo; var aArray : Pointer; aTypeInfo : PTypeInfo; aData : TJSONData); virtual;
    // Store aData as a value of type aTypeInfo at aElement.
    procedure DestreamElement(aInstance : TObject; aPropInfo : PPropInfo; aElement : Pointer; aTypeInfo : PTypeInfo; aData : TJSONData); virtual;
    procedure DoUnknownProperty(aObject : TObject; const aName : TJSONStringType; aValue : TJSONData); virtual;
    procedure DoClearProperty(AObject: TObject; PropInfo: PPropInfo); virtual;
    procedure DoRestoreProperty(AObject: TObject; PropInfo: PPropInfo;  PropData: TJSONData); virtual;
    function DoMapProperty(AObject: TObject; PropInfo: PPropInfo; JSON: TJSONObject): TJSONData; virtual;
    procedure DoBeforeReadObject(Const JSON: TJSONObject; AObject: TObject); virtual;
    procedure DoAfterReadObject(Const JSON: TJSONObject; AObject: TObject); virtual;
    Function ObjectFromString(Const JSON : TJSONStringType) : TJSONData; virtual;
    procedure RestoreProperty(AObject: TObject; PropInfo: PPropInfo; PropData: TJSONData);
  Public
    Constructor Create(AOwner : TComponent); override;
    Destructor Destroy; override;
    // Convert JSON object to properties of AObject
    Procedure JSONToObject(Const JSON : TJSONStringType; AObject : TObject);
    Procedure JSONToObject(Const JSON : TJSONObject; AObject : TObject);
    // Convert JSON object/array to collection.
    Procedure JSONToCollection(Const JSON : TJSONStringType; ACollection : TCollection);
    Procedure JSONToCollection(Const JSON : TJSONData; ACollection : TCollection);
    // Convert JSON array/object/string to TStrings
    Procedure JSONToStrings(Const JSON : TJSONStringType; AStrings : TSTrings);
    Procedure JSONToStrings(Const JSON : TJSONData; AStrings : TSTrings);
    // Convert JSON array or { "Objects": [] } to a TObjectList. See JSONToList for the creation of items.
    Procedure JSONToObjectList(Const JSON : TJSONData; aList : TObjectList; aPropInfo : PPropInfo = Nil);
    // Convert JSON array or { "Objects": [] } to the registered list aList.
    // Items are created by OnGetObject, as TComponent owned by aOwner, or by the list manipulator.
    // Their class is the ItemClass of the property map, of the list registration or of the manipulator.
    // Null elements add Nil.
    Procedure JSONToList(Const JSON : TJSONData; aList : TObject; aDef : TJSONListDef; aPropInfo : PPropInfo = Nil; aOwner : TObject = Nil);
    // Convert JSON data to a variant. Supports simple data types and arrays.
    Function JSONToVariant(Data: TJSONData): Variant;
    Function JSONToVariant(Data: TJSONStringType): Variant;
    // Triggered at the start of each call to JSONToObject
    Property BeforeReadObject : TJSONStreamEvent Read FBeforeReadObject Write FBeforeReadObject;
    // Triggered at the end of each call to JSONToObject (not if exception happens)
    Property AfterReadObject : TJSONStreamEvent Read FAfterReadObject Write FAfterReadObject;
    // Called when a property will be restored. If 'Handled' is True on return, property is considered restored.
    Property OnRestoreProperty : TJSONRestorePropertyEvent Read FOnRestoreProp Write FOnRestoreProp;
    // Called when an error occurs when restoring a property. If Continue is False on return, exception is re-raised.
    Property OnPropertyError : TJSONpropertyErrorEvent Read FOnPropError Write FOnPropError;
    // Called when a object-typed property must be restored, and the property is Nil. Must return an instance for the property.
    // Published Properties of the instance will be further restored with available data.
    Property OngetObject : TJSONGetObjectEvent Read FOnGetObject Write FOnGetObject;
    // Called for a JSON member without matching property. If Handled is False on return and jdoErrorOnUnknownProperty is set, an error is raised.
    Property OnUnknownProperty : TJSONUnknownPropertyEvent Read FOnUnknownProperty Write FOnUnknownProperty;
    // JSON is by definition case sensitive. Should properties be looked up case-insensitive ?
    Property CaseInsensitive : Boolean Read GetCaseInsensitive Write SetCaseInsensitive ; deprecated;
    // DateTime format. If not set, RFC3339DateTimeFormat is assumed.
    // If set, it will be used as an argument to ScanDateTime. If that fails, StrToDateTime is used.
    Property DateTimeFormat : String Read FDateTimeFormat Write SetDateTimeFormat;
    // Options covering the behaviour
    Property Options : TJSONDestreamOptions Read FOptions Write SetOptions;
  end;

  EJSONRTTI = Class(Exception);

// Process-wide class maps, used by streamers with UseGlobalMapping set.
Function JSONMapping : TJSONMapping;


implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.DateUtils, System.Variants, System.RtlConsts;
{$ELSE FPC_DOTTEDUNITS}
uses dateutils, variants, rtlconsts;
{$ENDIF FPC_DOTTEDUNITS}

ResourceString
  SErrUnknownPropertyKind     = 'Unknown property kind for property : "%s"';
  SErrUnsupportedPropertyKind = 'Unsupported property kind for property: "%s"';
  SErrUnsupportedVariantType  = 'Unsupported variant type : %d';
  SErrUnsupportedArrayType    = 'JSON array cannot be streamed to object of class "%s"';
  SErrUnsupportedJSONType     = 'Cannot destream object from JSON data of type "%s"';
  SErrUnsupportedCollectionType = 'Unsupported JSON type for collections: "%s"';
  SErrUnsupportedCollectionItemType = 'Array element %d is not a valid type for a collection item: "%s"';
  SErrUnsupportedStringsItemType = 'Array element %d is not a valid type for a stringlist item: "%s"';
  SErrUnsupportedStringsType = 'Unsupported JSON type for stringlists: "%s"';
  SErrUnsupportedStringsObjectType = 'Object Element %s is not a valid type for a stringlist object: "%s"';
  SErrUnSupportedEnumDataType = 'Unsupported JSON type for enumerated property "%s" : "%s"';
  SErrUnsupportedVariantJSONType = 'Unsupported JSON type for variant value : "%s"';
  SErrUnsupportedObjectData = 'Unsupported JSON type for object property: "%s"';
  SErrUnsupportedArrayElementType = 'Unsupported element type "%s" in dynamic array type "%s"';
  SErrUnsupportedArrayData = 'Unsupported JSON type for dynamic array "%s": "%s"';
  SErrInvalidEnumName = 'Invalid value "%s" for enumerated property "%s"';
  SErrEnumValueOutOfRange = 'Value %d out of range for enumerated property "%s"';
  SErrInvalidSetValue = 'Invalid value %s for set property "%s"';
  SErrUnknownProperty = 'Class "%s" has no property "%s"';
  SErrCannotCreateObject = 'Cannot create object for JSON data in "%s"';
  SErrUnsupportedObjectListType = 'Unsupported JSON type for object list: "%s"';
  SErrUnsupportedObjectListItemType = 'Array element %d is not a valid type for an object list item: "%s"';
  SErrClassMapFrozen = 'The class map of "%s" is frozen and cannot be changed';
  SErrClassMapRegistered = 'The class map of "%s" is already registered';
  SErrNeedListClass = 'A list class is needed to register a list manipulator';
  SErrNeedManipulator = 'A manipulator is needed to register list class "%s"';
  SErrNoItemClass = 'Cannot determine the item class for list "%s"';

{ TStreamChildrenHelper }

Type

  TStreamChildrenHelper = Class
  Private
   FChildren : TJSONArray;
   FStreamer:TJSONStreamer;
   procedure StreamChild(AChild: TComponent);
  public
    Function StreamChildren(AComponent : TComponent; AStreamer : TJSONStreamer): TJSONArray;
  end;

  { TComponentHelper }

  TComponentHelper = Class helper for TComponent
    procedure GetStreamChildren(Proc: TGetChildProc; Root: TComponent);
  end;

{ TComponentHelper }

procedure TComponentHelper.GetStreamChildren(Proc: TGetChildProc; Root: TComponent);
begin
  GetChildren(Proc,Root);
end;

// Date/time kind of float type aTypeInfo.
function DateTimeKind(aTypeInfo : PTypeInfo) : TJSONDateTimeKind;

begin
  if aTypeInfo=TypeInfo(TDateTime) then
    Result:=dtkDateTime
  else if aTypeInfo=TypeInfo(TDate) then
    Result:=dtkDate
  else if aTypeInfo=TypeInfo(TTime) then
    Result:=dtkTime
  else
    Result:=dtkNone;
end;


// Ordinal value of size aOrdType at aPtr.
function ReadOrdinal(aPtr : Pointer; aOrdType : TOrdType) : Int64;

begin
  case aOrdType of
    otSByte : Result:=PShortInt(aPtr)^;
    otUByte : Result:=PByte(aPtr)^;
    otSWord : Result:=PSmallInt(aPtr)^;
    otUWord : Result:=PWord(aPtr)^;
    otSLong : Result:=PLongInt(aPtr)^;
    otULong : Result:=PLongWord(aPtr)^;
    otSQWord : Result:=PInt64(aPtr)^;
    otUQWord : Result:=Int64(PQWord(aPtr)^);
  end;
end;


// Store aValue with size aOrdType at aPtr.
procedure WriteOrdinal(aPtr : Pointer; aOrdType : TOrdType; aValue : Int64);

begin
  case aOrdType of
    otSByte : PShortInt(aPtr)^:=aValue;
    otUByte : PByte(aPtr)^:=aValue;
    otSWord : PSmallInt(aPtr)^:=aValue;
    otUWord : PWord(aPtr)^:=aValue;
    otSLong : PLongInt(aPtr)^:=aValue;
    otULong : PLongWord(aPtr)^:=aValue;
    otSQWord : PInt64(aPtr)^:=aValue;
    otUQWord : PQWord(aPtr)^:=QWord(aValue);
  end;
end;


// Float value of type aFloatType at aPtr.
function ReadFloat(aPtr : Pointer; aFloatType : TFloatType) : Extended;

begin
  case aFloatType of
    ftSingle : Result:=PSingle(aPtr)^;
    ftDouble : Result:=PDouble(aPtr)^;
    ftExtended : Result:=PExtended(aPtr)^;
    ftComp : Result:=PComp(aPtr)^;
    ftCurr : Result:=PCurrency(aPtr)^;
  end;
end;


// Store aValue as type aFloatType at aPtr.
procedure WriteFloat(aPtr : Pointer; aFloatType : TFloatType; aValue : Extended);

begin
  case aFloatType of
    ftSingle : PSingle(aPtr)^:=aValue;
    ftDouble : PDouble(aPtr)^:=aValue;
    ftExtended : PExtended(aPtr)^:=aValue;
    ftComp : PComp(aPtr)^:=Round(aValue);
    ftCurr : PCurrency(aPtr)^:=aValue;
  end;
end;


// Name of set element aValue of component type aCompType.
function SetElementName(aCompType : PTypeInfo; aValue : Integer) : TJSONStringType;

begin
  if aCompType^.Kind=tkEnumeration then
    Result:=GetEnumName(aCompType,aValue)
  else
    Result:=IntToStr(aValue);
end;


Const
  // Match quality of a JSON member name, best first.
  mqName = 4;
  mqLowerName = 3;
  mqAltName = 2;
  mqLowerAltName = 1;

Type
  // Member matched to a class map entry; Quality 0 means no match.
  TJSONMemberMatch = record
    Member : Integer;
    Quality : Byte;
  end;
  PJSONMemberMatch = ^TJSONMemberMatch;

  TJSONDoMapPropertyMethod = function(AObject: TObject; PropInfo: PPropInfo; JSON: TJSONObject): TJSONData of object;
  TJSONExportPropertyNameMethod = function(const aName : TJSONStringType) : TJSONStringType of object;

Var
  GJSONMapping : TJSONMapping;
  // Maps of instances that do not use the global mapping, shared per class and settings.
  GSharedMaps : TJSONMapping;


Function JSONMapping : TJSONMapping;

begin
  Result:=GJSONMapping;
end;


// Date/time kind of aTypeInfo, callable where DateTimeKind names a property.
function TypeDateTimeKind(aTypeInfo : PTypeInfo) : TJSONDateTimeKind;

begin
  Result:=DateTimeKind(aTypeInfo);
end;


{$PUSH}{$Q-}{$R-}
// FNV-1a hash of aName.
function NameHash(const aName : TJSONStringType) : LongWord;

Var
  I : Integer;

begin
  Result:=2166136261;
  For I:=1 to Length(aName) do
    Result:=(Result xor Ord(aName[I]))*16777619;
end;
{$POP}


// Smallest power of 2 that is at least 2*aCount, minimum 8.
function TableSize(aCount : Integer) : Integer;

begin
  Result:=8;
  While Result<2*aCount do
    Result:=Result*2;
end;


// Add aName for entry aEntry with quality aQuality to the open addressing table aSlots.
procedure AddNameSlot(var aSlots : TJSONNameSlotArray; const aName : TJSONStringType; aEntry : Integer; aQuality : Byte);

Var
  lMask,I : Integer;

begin
  lMask:=Length(aSlots)-1;
  I:=NameHash(aName) and lMask;
  While aSlots[I].Quality<>0 do
    I:=(I+1) and lMask;
  aSlots[I].Name:=aName;
  aSlots[I].Entry:=aEntry;
  aSlots[I].Quality:=aQuality;
end;


// Number of slots in aSlots with name aName.
function CountNameSlots(const aSlots : TJSONNameSlotArray; const aName : TJSONStringType) : Integer;

Var
  lMask,I : Integer;

begin
  Result:=0;
  if Length(aSlots)=0 then
    Exit;
  lMask:=Length(aSlots)-1;
  I:=NameHash(aName) and lMask;
  While aSlots[I].Quality<>0 do
    begin
    if aSlots[I].Name=aName then
      Inc(Result);
    I:=(I+1) and lMask;
    end;
end;


// Record member aMember for entry aEntry if aQuality improves the current match.
procedure OfferMatch(aMatches : PJSONMemberMatch; aEntry, aMember : Integer; aQuality : Byte);

begin
  With aMatches[aEntry] do
    if aQuality>Quality then
      begin
      Member:=aMember;
      Quality:=aQuality;
      end;
end;


// Offer member aMember to every entry with name aName in aSlots.
procedure MatchNameSlots(const aSlots : TJSONNameSlotArray; const aName : TJSONStringType; aMember : Integer; aMatches : PJSONMemberMatch);

Var
  lMask,I : Integer;

begin
  lMask:=Length(aSlots)-1;
  I:=NameHash(aName) and lMask;
  While aSlots[I].Quality<>0 do
    begin
    if aSlots[I].Name=aName then
      OfferMatch(aMatches,aSlots[I].Entry,aMember,aSlots[I].Quality);
    I:=(I+1) and lMask;
    end;
end;


Type

  { TJSONListTable }

  // Immutable lookup of list classes: aClass with the definition found for it, Nil if it is no list.
  TJSONListSlot = record
    Key : TClass;
    Def : TJSONListDef;
  end;

  TJSONListTable = Class
  Private
    FCount : Integer;
    FSlots : Array of TJSONListSlot;
  Public
    // Creates a table with room for aCount entries
    Constructor Create(aCount : Integer);
    // True if aClass is in the table; aDef is its definition
    Function Find(aClass : TClass; out aDef : TJSONListDef) : Boolean;
    // Add aClass with definition aDef; aClass must not be in the table yet
    Procedure Add(aClass : TClass; aDef : TJSONListDef);
    // Copy with room for one more entry
    Function Copy : TJSONListTable;
    // Number of entries
    Property Count : Integer Read FCount;
  end;


{ TJSONListTable }

constructor TJSONListTable.Create(aCount: Integer);

begin
  SetLength(FSlots,TableSize(aCount));
end;


function TJSONListTable.Find(aClass: TClass; out aDef: TJSONListDef): Boolean;

Var
  lMask,I : Integer;

begin
  lMask:=Length(FSlots)-1;
  I:=(PtrUInt(aClass) shr 4) and lMask;
  While (FSlots[I].Key<>Nil) do
    begin
    if FSlots[I].Key=aClass then
      begin
      aDef:=FSlots[I].Def;
      Exit(True);
      end;
    I:=(I+1) and lMask;
    end;
  aDef:=Nil;
  Result:=False;
end;


procedure TJSONListTable.Add(aClass: TClass; aDef: TJSONListDef);

Var
  lMask,I : Integer;

begin
  lMask:=Length(FSlots)-1;
  I:=(PtrUInt(aClass) shr 4) and lMask;
  While (FSlots[I].Key<>Nil) do
    I:=(I+1) and lMask;
  FSlots[I].Key:=aClass;
  FSlots[I].Def:=aDef;
  Inc(FCount);
end;


function TJSONListTable.Copy: TJSONListTable;

Var
  I : Integer;

begin
  Result:=TJSONListTable.Create(FCount+1);
  For I:=0 to Length(FSlots)-1 do
    if FSlots[I].Key<>Nil then
      Result.Add(FSlots[I].Key,FSlots[I].Def);
end;


{ TJSONListManipulator }

function TJSONListManipulator.ItemClass(aList: TObject): TClass;

begin
  Result:=Nil;
end;


function TJSONListManipulator.CreateItem(aList: TObject; aClass: TClass): TObject;

begin
  Result:=Nil;
end;


function TJSONListManipulator.OwnsItems(aList: TObject): Boolean;

begin
  Result:=True;
end;


{ TJSONObjectListManipulator }

function TJSONObjectListManipulator.Count(aList: TObject): Integer;

begin
  Result:=TObjectList(aList).Count;
end;


function TJSONObjectListManipulator.GetItem(aList: TObject; aIndex: Integer): TObject;

begin
  Result:=TObjectList(aList).Items[aIndex];
end;


procedure TJSONObjectListManipulator.AddItem(aList, aItem: TObject);

begin
  TObjectList(aList).Add(aItem);
end;


procedure TJSONObjectListManipulator.Clear(aList: TObject);

begin
  TObjectList(aList).Clear;
end;


function TJSONObjectListManipulator.OwnsItems(aList: TObject): Boolean;

begin
  Result:=TObjectList(aList).OwnsObjects;
end;


{ TJSONFPObjectListManipulator }

function TJSONFPObjectListManipulator.Count(aList: TObject): Integer;

begin
  Result:=TFPObjectList(aList).Count;
end;


function TJSONFPObjectListManipulator.GetItem(aList: TObject; aIndex: Integer): TObject;

begin
  Result:=TFPObjectList(aList).Items[aIndex];
end;


procedure TJSONFPObjectListManipulator.AddItem(aList, aItem: TObject);

begin
  TFPObjectList(aList).Add(aItem);
end;


procedure TJSONFPObjectListManipulator.Clear(aList: TObject);

begin
  TFPObjectList(aList).Clear;
end;


function TJSONFPObjectListManipulator.OwnsItems(aList: TObject): Boolean;

begin
  Result:=TFPObjectList(aList).OwnsObjects;
end;


{ TJSONGObjectListManipulator }

function TJSONGObjectListManipulator.Count(aList: TObject): Integer;

begin
  Result:=TList(aList).Count;
end;


function TJSONGObjectListManipulator.GetItem(aList: TObject; aIndex: Integer): TObject;

begin
  Result:=TList(aList).Items[aIndex];
end;


procedure TJSONGObjectListManipulator.AddItem(aList, aItem: TObject);

begin
  TList(aList).Add(TItem(aItem));
end;


procedure TJSONGObjectListManipulator.Clear(aList: TObject);

begin
  TList(aList).Clear;
end;


function TJSONGObjectListManipulator.ItemClass(aList: TObject): TClass;

begin
  Result:=TItem;
end;


function TJSONGObjectListManipulator.CreateItem(aList: TObject; aClass: TClass): TObject;

begin
  if (aClass=Nil) or (aClass=TClass(TItem)) then
    Result:=TItem.Create
  else
    Result:=Nil;
end;


function TJSONGObjectListManipulator.OwnsItems(aList: TObject): Boolean;

begin
  Result:=True;
end;


{ TJSONListDef }

constructor TJSONListDef.Create(aListClass: TClass; aManipulator: TJSONListManipulator; aItemClass: TClass);

begin
  FListClass:=aListClass;
  FManipulator:=aManipulator;
  FItemClass:=aItemClass;
end;


destructor TJSONListDef.Destroy;

begin
  FreeAndNil(FManipulator);
  inherited Destroy;
end;


{ TJSONPropertyConverter }

class function TJSONPropertyConverter.StreamValue(aStreamer: TJSONStreamer; aObject: TObject; aEntry: TJSONPropertyMap): TJSONData;

begin
  Result:=Nil;
end;


class procedure TJSONPropertyConverter.DestreamValue(aDestreamer: TJSONDeStreamer; aObject: TObject; aEntry: TJSONPropertyMap;
  aData: TJSONData);

begin
  // Nothing stored by default.
end;


{ TJSONMapSettings }

procedure TJSONMapSettings.SetDateTimeFormat(const aValue: TJSONStringType);

begin
  CheckWritable;
  FDateTimeFormat:=aValue;
  SettingChanged(jmsDateTimeFormat);
end;


procedure TJSONMapSettings.SetDestreamOptions(aValue: TJSONDestreamOptions);

begin
  CheckWritable;
  FDestreamOptions:=aValue;
  SettingChanged(jmsDestreamOptions);
end;


procedure TJSONMapSettings.SetStreamOptions(aValue: TJSONStreamOptions);

begin
  CheckWritable;
  FStreamOptions:=aValue;
  SettingChanged(jmsStreamOptions);
end;


procedure TJSONMapSettings.SettingChanged(aSetting: TJSONMapSetting);

begin
  // Nothing to do by default.
end;


{ TJSONPropertyMap }

constructor TJSONPropertyMap.Create(aClassMap: TJSONClassMap; aPropInfo: PPropInfo);

begin
  FClassMap:=aClassMap;
  FPropInfo:=aPropInfo;
  FPropertyName:=aPropInfo^.Name;
  FDateTimeKind:=TypeDateTimeKind(aPropInfo^.PropType);
  FStreamOptions:=aClassMap.StreamOptions;
  FDestreamOptions:=aClassMap.DestreamOptions;
  FDateTimeFormat:=aClassMap.DateTimeFormat;
end;


function TJSONPropertyMap.GetJSONName: TJSONStringType;

begin
  if FHasJSONName then
    Exit(FJSONName);
  Result:=FPropertyName;
  if (jsoStripUnderscorePrefix in StreamOptions) and (Length(Result)>1) and (Result[1]='_') then
    Delete(Result,1,1);
  if jsoLowerPropertyNames in StreamOptions then
    Result:=LowerCase(Result);
end;


function TJSONPropertyMap.GetKind: TTypeKind;

begin
  Result:=FPropInfo^.PropType^.Kind;
end;


procedure TJSONPropertyMap.SetConverter(aValue: TJSONPropertyConverterClass);

begin
  CheckWritable;
  FConverter:=aValue;
end;


procedure TJSONPropertyMap.SetDirection(aValue: TJSONMapDirection);

begin
  CheckWritable;
  FDirection:=aValue;
end;


procedure TJSONPropertyMap.SetItemClass(aValue: TClass);

begin
  CheckWritable;
  FItemClass:=aValue;
end;


procedure TJSONPropertyMap.SetJSONName(const aValue: TJSONStringType);

begin
  CheckWritable;
  FJSONName:=aValue;
  FHasJSONName:=True;
end;


procedure TJSONPropertyMap.SetOnDestream(aValue: TJSONDestreamPropertyHandler);

begin
  CheckWritable;
  FOnDestream:=aValue;
end;


procedure TJSONPropertyMap.SetOnStream(aValue: TJSONStreamPropertyHandler);

begin
  CheckWritable;
  FOnStream:=aValue;
end;


procedure TJSONPropertyMap.CheckWritable;

begin
  FClassMap.CheckWritable;
end;


procedure TJSONPropertyMap.SettingChanged(aSetting: TJSONMapSetting);

begin
  Include(FOwnSettings,aSetting);
end;


procedure TJSONPropertyMap.Prepare;

begin
  FStreamName:=GetJSONName;
  if FHasJSONName then
    FReadName:=FJSONName
  else
    FReadName:=FPropertyName;
  FReadAltName:='';
  if not FHasJSONName and (jdoStripUnderscorePrefix in DestreamOptions)
     and (Length(FPropertyName)>1) and (FPropertyName[1]='_') then
    FReadAltName:=Copy(FPropertyName,2,Length(FPropertyName)-1);
end;


procedure TJSONPropertyMap.AssignEntry(aSource: TJSONPropertyMap);

begin
  FStreamOptions:=aSource.FStreamOptions;
  FDestreamOptions:=aSource.FDestreamOptions;
  FDateTimeFormat:=aSource.FDateTimeFormat;
  FOwnSettings:=aSource.FOwnSettings;
  FData:=aSource.FData;
  FJSONName:=aSource.FJSONName;
  FHasJSONName:=aSource.FHasJSONName;
  FDirection:=aSource.FDirection;
  FConverter:=aSource.FConverter;
  FOnStream:=aSource.FOnStream;
  FOnDestream:=aSource.FOnDestream;
  FItemClass:=aSource.FItemClass;
end;


{ TJSONClassMap }

constructor TJSONClassMap.Create(aClass: TClass; aStreamOptions: TJSONStreamOptions; aDestreamOptions: TJSONDestreamOptions;
  const aDateTimeFormat: TJSONStringType);

Var
  lList : PPropList;
  lCount,I : Integer;

begin
  FInstanceClass:=aClass;
  FStreamOptions:=aStreamOptions;
  FDestreamOptions:=aDestreamOptions;
  FDateTimeFormat:=aDateTimeFormat;
  if aClass.ClassInfo=Nil then
    Exit;
  lCount:=GetPropList(PTypeInfo(aClass.ClassInfo),tkProperties,Nil,False);
  if lCount=0 then
    Exit;
  GetMem(lList,lCount*SizeOf(Pointer));
  try
    GetPropList(PTypeInfo(aClass.ClassInfo),tkProperties,lList,True);
    SetLength(FEntries,lCount);
    For I:=0 to lCount-1 do
      FEntries[I]:=TJSONPropertyMap.Create(Self,lList^[I]);
  finally
    FreeMem(lList);
  end;
end;


destructor TJSONClassMap.Destroy;

Var
  I : Integer;

begin
  For I:=0 to Length(FEntries)-1 do
    FEntries[I].Free;
  inherited Destroy;
end;


function TJSONClassMap.GetCount: Integer;

begin
  Result:=Length(FEntries);
end;


function TJSONClassMap.GetEntry(aIndex: Integer): TJSONPropertyMap;

begin
  Result:=FEntries[aIndex];
end;


procedure TJSONClassMap.CheckWritable;

begin
  if FFrozen then
    Raise EJSONRTTI.CreateFmt(SErrClassMapFrozen,[FInstanceClass.ClassName]);
end;


procedure TJSONClassMap.SettingChanged(aSetting: TJSONMapSetting);

Var
  I : Integer;
  lEntry : TJSONPropertyMap;

begin
  For I:=0 to Length(FEntries)-1 do
    begin
    lEntry:=FEntries[I];
    if not (aSetting in lEntry.FOwnSettings) then
      Case aSetting of
        jmsStreamOptions : lEntry.FStreamOptions:=FStreamOptions;
        jmsDestreamOptions : lEntry.FDestreamOptions:=FDestreamOptions;
        jmsDateTimeFormat : lEntry.FDateTimeFormat:=FDateTimeFormat;
      end;
    end;
end;


function TJSONClassMap.Clone: TJSONClassMap;

Var
  I : Integer;

begin
  Result:=TJSONClassMap.Create(FInstanceClass,FStreamOptions,FDestreamOptions,FDateTimeFormat);
  Result.FData:=FData;
  For I:=0 to Length(FEntries)-1 do
    Result.FEntries[I].AssignEntry(FEntries[I]);
end;


procedure TJSONClassMap.Freeze;

Var
  I,lCount,lLowerCount : Integer;
  lEntry : TJSONPropertyMap;
  lUnique : Boolean;

begin
  if FFrozen then
    Exit;
  lCount:=0;
  lLowerCount:=0;
  For I:=0 to Length(FEntries)-1 do
    begin
    lEntry:=FEntries[I];
    lEntry.Prepare;
    Inc(lCount);
    if lEntry.FReadAltName<>'' then
      Inc(lCount);
    if jdoCaseInsensitive in lEntry.DestreamOptions then
      begin
      Inc(lLowerCount);
      if lEntry.FReadAltName<>'' then
        Inc(lLowerCount);
      end;
    end;
  SetLength(FNames,TableSize(lCount));
  if lLowerCount>0 then
    SetLength(FLowerNames,TableSize(lLowerCount));
  For I:=0 to Length(FEntries)-1 do
    begin
    lEntry:=FEntries[I];
    AddNameSlot(FNames,lEntry.FReadName,I,mqName);
    if lEntry.FReadAltName<>'' then
      AddNameSlot(FNames,lEntry.FReadAltName,I,mqAltName);
    if jdoCaseInsensitive in lEntry.DestreamOptions then
      begin
      AddNameSlot(FLowerNames,LowerCase(lEntry.FReadName),I,mqLowerName);
      if lEntry.FReadAltName<>'' then
        AddNameSlot(FLowerNames,LowerCase(lEntry.FReadAltName),I,mqLowerAltName);
      end;
    end;
  For I:=0 to Length(FEntries)-1 do
    begin
    lEntry:=FEntries[I];
    lUnique:=CountNameSlots(FNames,lEntry.FReadName)=1;
    if lUnique and (Length(FLowerNames)>0) then
      lUnique:=CountNameSlots(FLowerNames,LowerCase(lEntry.FReadName))<=1;
    lEntry.FReadNameUnique:=lUnique;
    end;
  FFrozen:=True;
end;


function TJSONClassMap.Find(const aPropertyName: TJSONStringType): TJSONPropertyMap;

Var
  I : Integer;

begin
  For I:=0 to Length(FEntries)-1 do
    if SameText(FEntries[I].FPropertyName,aPropertyName) then
      Exit(FEntries[I]);
  Result:=Nil;
end;


{ TJSONClassMapTable }

constructor TJSONClassMapTable.Create(aCount: Integer);

begin
  SetLength(FSlots,TableSize(aCount));
end;


procedure TJSONClassMapTable.Insert(aMap: TJSONClassMap);

Var
  lMask,I : Integer;

begin
  lMask:=Length(FSlots)-1;
  I:=(PtrUInt(aMap.InstanceClass) shr 4) and lMask;
  While FSlots[I]<>Nil do
    I:=(I+1) and lMask;
  FSlots[I]:=aMap;
end;


procedure TJSONClassMapTable.Grow;

Var
  lOld : Array of TJSONClassMap;
  I : Integer;

begin
  lOld:=FSlots;
  FSlots:=Nil;
  SetLength(FSlots,Length(lOld)*2);
  For I:=0 to Length(lOld)-1 do
    if lOld[I]<>Nil then
      Insert(lOld[I]);
end;


function TJSONClassMapTable.Find(aClass: TClass): TJSONClassMap;

Var
  lMask,I : Integer;

begin
  lMask:=Length(FSlots)-1;
  I:=(PtrUInt(aClass) shr 4) and lMask;
  Result:=FSlots[I];
  While (Result<>Nil) and (Result.FInstanceClass<>aClass) do
    begin
    I:=(I+1) and lMask;
    Result:=FSlots[I];
    end;
end;


function TJSONClassMapTable.FindSettings(aClass: TClass; aStreamOptions: TJSONStreamOptions;
  aDestreamOptions: TJSONDestreamOptions; const aDateTimeFormat: TJSONStringType): TJSONClassMap;

Var
  lMask,I : Integer;

begin
  lMask:=Length(FSlots)-1;
  I:=(PtrUInt(aClass) shr 4) and lMask;
  Result:=FSlots[I];
  While (Result<>Nil) do
    begin
    if (Result.FInstanceClass=aClass) and (Result.FStreamOptions=aStreamOptions)
       and (Result.FDestreamOptions=aDestreamOptions) and (Result.FDateTimeFormat=aDateTimeFormat) then
      Exit;
    I:=(I+1) and lMask;
    Result:=FSlots[I];
    end;
end;


procedure TJSONClassMapTable.Add(aMap: TJSONClassMap);

begin
  if 2*(FCount+1)>Length(FSlots) then
    Grow;
  Insert(aMap);
  Inc(FCount);
end;


procedure TJSONClassMapTable.FreeMaps;

Var
  I : Integer;

begin
  For I:=0 to Length(FSlots)-1 do
    FreeAndNil(FSlots[I]);
  FCount:=0;
end;


{ TJSONMapping }

constructor TJSONMapping.Create;

begin
  InitCriticalSection(FLock);
  FRetired:=TFPList.Create;
  FTable:=TJSONClassMapTable.Create(0);
  FListDefs:=TFPList.Create;
  FListTable:=TJSONListTable.Create(0);
end;


destructor TJSONMapping.Destroy;

Var
  I : Integer;

begin
  FTable.FreeMaps;
  FTable.Free;
  For I:=0 to FListDefs.Count-1 do
    TObject(FListDefs[I]).Free;
  FListDefs.Free;
  FListTable.Free;
  For I:=0 to FRetired.Count-1 do
    TObject(FRetired[I]).Free;
  FRetired.Free;
  DoneCriticalSection(FLock);
  inherited Destroy;
end;


procedure TJSONMapping.Rebuild(aRemove: TClass; aMode: TRebuildMode; aAdd: TJSONClassMap);

Var
  lOld,lNew : TJSONClassMapTable;
  lMap : TJSONClassMap;
  I : Integer;

begin
  lOld:=FTable;
  lNew:=TJSONClassMapTable.Create(lOld.Count+1);
  For I:=0 to Length(lOld.FSlots)-1 do
    begin
    lMap:=lOld.FSlots[I];
    if lMap=Nil then
      Continue;
    if (aMode=rmDropAll) or (lMap.InstanceClass=aRemove)
       or ((aMode=rmDropAuto) and lMap.AutoCreated) then
      FRetired.Add(lMap)
    else
      lNew.Add(lMap);
    end;
  if Assigned(aAdd) then
    lNew.Add(aAdd);
  FRetired.Add(lOld);
  WriteBarrier;
  FTable:=lNew;
end;


procedure TJSONMapping.SetDateTimeFormat(const aValue: TJSONStringType);

begin
  EnterCriticalSection(FLock);
  try
    FDateTimeFormat:=aValue;
    Rebuild(Nil,rmDropAuto,Nil);
  finally
    LeaveCriticalSection(FLock);
  end;
end;


procedure TJSONMapping.SetDestreamOptions(aValue: TJSONDestreamOptions);

begin
  EnterCriticalSection(FLock);
  try
    FDestreamOptions:=aValue;
    Rebuild(Nil,rmDropAuto,Nil);
  finally
    LeaveCriticalSection(FLock);
  end;
end;


procedure TJSONMapping.SetStreamOptions(aValue: TJSONStreamOptions);

begin
  EnterCriticalSection(FLock);
  try
    FStreamOptions:=aValue;
    Rebuild(Nil,rmDropAuto,Nil);
  finally
    LeaveCriticalSection(FLock);
  end;
end;


function TJSONMapping.CreateClassMap(aClass: TClass): TJSONClassMap;

begin
  Result:=TJSONClassMap.Create(aClass,FStreamOptions,FDestreamOptions,FDateTimeFormat);
end;


procedure TJSONMapping.RegisterClassMap(aMap: TJSONClassMap);

begin
  EnterCriticalSection(FLock);
  try
    if FTable.Find(aMap.InstanceClass)=aMap then
      Raise EJSONRTTI.CreateFmt(SErrClassMapRegistered,[aMap.InstanceClass.ClassName]);
    aMap.FAutoCreated:=False;
    aMap.Freeze;
    Rebuild(aMap.InstanceClass,rmKeep,aMap);
  finally
    LeaveCriticalSection(FLock);
  end;
end;


procedure TJSONMapping.UnregisterClass(aClass: TClass);

begin
  EnterCriticalSection(FLock);
  try
    if FTable.Find(aClass)<>Nil then
      Rebuild(aClass,rmKeep,Nil);
  finally
    LeaveCriticalSection(FLock);
  end;
end;


function TJSONMapping.FindClassMap(aClass: TClass): TJSONClassMap;

Var
  lTable : TJSONClassMapTable;

begin
  lTable:=FTable;
  ReadDependencyBarrier;
  Result:=lTable.Find(aClass);
end;


function TJSONMapping.GetClassMap(aClass: TClass): TJSONClassMap;

begin
  Result:=FindClassMap(aClass);
  if Result<>Nil then
    Exit;
  EnterCriticalSection(FLock);
  try
    Result:=FTable.Find(aClass);
    if Result=Nil then
      begin
      Result:=CreateClassMap(aClass);
      Result.FAutoCreated:=True;
      Result.Freeze;
      Rebuild(Nil,rmKeep,Result);
      end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;


function TJSONMapping.GetSettingsMap(aClass: TClass; aStreamOptions: TJSONStreamOptions;
  aDestreamOptions: TJSONDestreamOptions; const aDateTimeFormat: TJSONStringType): TJSONClassMap;

Var
  lTable : TJSONClassMapTable;

begin
  lTable:=FTable;
  ReadDependencyBarrier;
  Result:=lTable.FindSettings(aClass,aStreamOptions,aDestreamOptions,aDateTimeFormat);
  if Result<>Nil then
    Exit;
  EnterCriticalSection(FLock);
  try
    Result:=FTable.FindSettings(aClass,aStreamOptions,aDestreamOptions,aDateTimeFormat);
    if Result=Nil then
      begin
      Result:=TJSONClassMap.Create(aClass,aStreamOptions,aDestreamOptions,aDateTimeFormat);
      Result.Freeze;
      Rebuild(Nil,rmKeep,Result);
      end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;


procedure TJSONMapping.Clear;

begin
  EnterCriticalSection(FLock);
  try
    Rebuild(Nil,rmDropAll,Nil);
  finally
    LeaveCriticalSection(FLock);
  end;
end;


procedure TJSONMapping.PublishListTable(aTable: TObject);

begin
  FRetired.Add(FListTable);
  WriteBarrier;
  FListTable:=aTable;
end;


function TJSONMapping.IndexOfListDef(aListClass: TClass): Integer;

begin
  Result:=FListDefs.Count-1;
  While (Result>=0) and (TJSONListDef(FListDefs[Result]).ListClass<>aListClass) do
    Dec(Result);
end;


function TJSONMapping.RegisterListClass(aListClass: TClass; aManipulator: TJSONListManipulator; aItemClass: TClass): TJSONListDef;

Var
  lIndex : Integer;

begin
  if aListClass=Nil then
    begin
    aManipulator.Free;
    Raise EJSONRTTI.Create(SErrNeedListClass);
    end;
  if aManipulator=Nil then
    Raise EJSONRTTI.CreateFmt(SErrNeedManipulator,[aListClass.ClassName]);
  Result:=TJSONListDef.Create(aListClass,aManipulator,aItemClass);
  EnterCriticalSection(FLock);
  try
    lIndex:=IndexOfListDef(aListClass);
    if lIndex>=0 then
      begin
      FRetired.Add(FListDefs[lIndex]);
      FListDefs.Delete(lIndex);
      end;
    FListDefs.Add(Result);
    PublishListTable(TJSONListTable.Create(0));
  finally
    LeaveCriticalSection(FLock);
  end;
end;


procedure TJSONMapping.UnregisterListClass(aListClass: TClass);

Var
  lIndex : Integer;

begin
  EnterCriticalSection(FLock);
  try
    lIndex:=IndexOfListDef(aListClass);
    if lIndex<0 then
      Exit;
    FRetired.Add(FListDefs[lIndex]);
    FListDefs.Delete(lIndex);
    PublishListTable(TJSONListTable.Create(0));
  finally
    LeaveCriticalSection(FLock);
  end;
end;


function TJSONMapping.FindListDef(aClass: TClass): TJSONListDef;

Var
  lTable,lNew : TJSONListTable;
  lClass : TClass;
  lIndex : Integer;

begin
  lTable:=TJSONListTable(FListTable);
  ReadDependencyBarrier;
  if lTable.Find(aClass,Result) then
    Exit;
  EnterCriticalSection(FLock);
  try
    lTable:=TJSONListTable(FListTable);
    if lTable.Find(aClass,Result) then
      Exit;
    lClass:=aClass;
    lIndex:=-1;
    While (lClass<>Nil) and (lIndex<0) do
      begin
      lIndex:=IndexOfListDef(lClass);
      lClass:=lClass.ClassParent;
      end;
    if lIndex>=0 then
      Result:=TJSONListDef(FListDefs[lIndex]);
    lNew:=lTable.Copy;
    lNew.Add(aClass,Result);
    PublishListTable(lNew);
  finally
    LeaveCriticalSection(FLock);
  end;
end;


{ TJSONDeStreamer }

function TJSONDeStreamer.ObjectFromString(const JSON: TJSONStringType): TJSONData;

begin
  With TJSONParser.Create(JSON,[]) do
    try
      Result:=Parse;
    finally
      Free;
    end;
end;

constructor TJSONDeStreamer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
end;

destructor TJSONDeStreamer.Destroy;
begin
  inherited Destroy;
end;

procedure TJSONDeStreamer.JSONToObject(const JSON: TJSONStringType;
  AObject: TObject);

Var
  D : TJSONData;
  lListDef : TJSONListDef;

begin
  D:=ObjectFromString(JSON);

  if not Assigned(D) then
    Exit;

  try
    If D.JSONType=jtObject then
      JSONToObject(D as TJSONObject,AObject)
    else if D.JSONType=jtArray then
      begin
      lListDef:=JSONMapping.FindListDef(AObject.ClassType);
      If AObject is TStrings then
        JSONToStrings(D,AObject as TSTrings)
      else if AObject is TCollection then
        JSONTOCollection(D,AObject as TCollection)
      else if Assigned(lListDef) then
        JSONToList(D,AObject,lListDef)
      else
        Error(SErrUnsupportedArrayType,[AObject.ClassName])
      end
    else if (D.JSONType=jtString) and (AObject is TStrings) then
      JSONToStrings(D,AObject as TStrings)
    else
      Error(SErrUnsupportedJSONType,[JSONTypeName(D.JSONType)]);
  finally
    FreeAndNil(D);
  end;
end;

function TJSONDeStreamer.JSONToVariant(Data: TJSONData): Variant;

Var
  I : integer;

begin
  Case Data.JSONType of
    jtNumber :
      Case TJSONNumber(Data).NumberType of
        ntFloat   : Result:=Data.AsFloat;
        ntInteger : Result:=Data.AsInteger;
        ntInt64   : Result:=Data.Asint64;
        ntQWord   : Result:=Data.AsQWord;
      end;
    jtString :
      Result:=Data.AsString;
    jtBoolean:
      Result:=Data.AsBoolean;
    jtNull:
      Result:=Null;
    jtArray :
      begin
      Result:=VarArrayCreate([0,Data.Count-1],varVariant);
      For I:=0 to Data.Count-1 do
        Result[i]:=JSONToVariant(Data.Items[i]);
      end;
  else
    Error(SErrUnsupportedVariantJSONType,[GetEnumName(TypeInfo(TJSONType),Ord(Data.JSONType))]);
  end;
end;

function TJSONDeStreamer.JSONToVariant(Data: TJSONStringType): Variant;

Var
  D : TJSONData;

begin
  D:=ObjectFromString(Data);
  try
    Result:=JSONToVariant(D);
  finally
    D.Free;
  end;
end;

procedure TJSONDeStreamer.DeStreamClassProperty(AObject : TObject;PropInfo : PPropInfo; PropData : TJSONData);

Var
  O : TObject;
  lListDef : TJSONListDef;

begin
  O:=GetObjectProp(AObject,PropInfo);
  lListDef:=Nil;
  if Assigned(O) and not ((O is TStrings) or (O is TCollection)) then
    lListDef:=JSONMapping.FindListDef(O.ClassType);
  If O is TStrings then
    JSONToStrings(PropData,O as TStrings)
  else if (O is TCollection) then
    JSONToCollection(PropData,O as TCollection)
  else if Assigned(lListDef) then
    JSONToList(PropData,O,lListDef,PropInfo,AObject)
  else
    begin
    If (O=Nil) then
      begin
      If (PropData.JSONType=jtString) then
        O:=GetObject(AObject,PropData.AsString,Nil,PropInfo)
      else if (PropData.JSONType=jtObject) then
        O:=GetObject(AObject,'',PropData as TJSONObject,PropInfo)
      else
        Error(SErrUnsupportedObjectData,[JsonTypeName(PropData.JSONType){GetEnumName(TypeInfo(TJSONType),Ord(PropData.JSONType))}]);
      SetObjectProp(AObject,PropInfo,O);
      end;
    If (O<>Nil) and (PropData.JSONType=jtObject) then
      JSONToObject(PropData as TJSONObject,O);
    end;
end;

function TJSONDeStreamer.GetCaseInsensitive: Boolean;
begin
  Result:=jdoCaseInsensitive in Options;
end;

procedure TJSONDeStreamer.SetCaseInsensitive(AValue: Boolean);
begin
  if AValue then
    SetOptions(FOptions+[jdoCaseInsensitive])
  else
    SetOptions(FOptions-[jdoCaseInsensitive]);
end;


function TJSONDeStreamer.GetActiveOptions: TJSONDestreamOptions;

begin
  if Assigned(ActiveSettings) then
    Result:=ActiveSettings.DestreamOptions
  else if UseGlobalMapping then
    Result:=JSONMapping.DestreamOptions
  else
    Result:=FOptions;
end;


function TJSONDeStreamer.GetActiveDateTimeFormat: String;

begin
  if Assigned(ActiveSettings) then
    Result:=ActiveSettings.DateTimeFormat
  else if UseGlobalMapping then
    Result:=JSONMapping.DateTimeFormat
  else
    Result:=FDateTimeFormat;
end;


procedure TJSONDeStreamer.SetDateTimeFormat(const aValue: String);

begin
  if FDateTimeFormat=aValue then
    Exit;
  FDateTimeFormat:=aValue;
  InvalidateLocalMaps;
end;


procedure TJSONDeStreamer.SetOptions(aValue: TJSONDestreamOptions);

begin
  if FOptions=aValue then
    Exit;
  FOptions:=aValue;
  InvalidateLocalMaps;
end;


function TJSONDeStreamer.CreateLocalClassMap(aClass: TClass): TJSONClassMap;

begin
  Result:=TJSONClassMap.Create(aClass,[],FOptions,FDateTimeFormat);
end;


function TJSONDeStreamer.GetSharedClassMap(aClass: TClass): TJSONClassMap;

begin
  Result:=GSharedMaps.GetSettingsMap(aClass,[],FOptions,FDateTimeFormat);
end;


function TJSONDeStreamer.MapPropertyOverridden: Boolean;

Var
  lMethod : TJSONDoMapPropertyMethod;

begin
  lMethod:=@DoMapProperty;
  Result:=TMethod(lMethod).Code<>Pointer(@TJSONDeStreamer.DoMapProperty);
end;


function TJSONDeStreamer.ContinueAfterError(aObject: TObject; aPropInfo: PPropInfo; aData: TJSONData; aError: Exception): Boolean;

begin
  if Assigned(FOnPropError) then
    begin
    Result:=False;
    FOnPropError(Self,aObject,aPropInfo,aData,aError,Result);
    end
  else
    Result:=jdoIgnorePropertyErrors in ActiveOptions;
end;


procedure TJSONDeStreamer.RestoreMappedProperty(AObject: TObject; aEntry: TJSONPropertyMap; aData: TJSONData);

Var
  lHandled : Boolean;

begin
  if not (Assigned(aEntry.OnDestream) or Assigned(aEntry.Converter)) then
    begin
    RestoreProperty(AObject,aEntry.PropInfo,aData);
    Exit;
    end;
  try
    lHandled:=False;
    if Assigned(FOnRestoreProp) then
      FOnRestoreProp(Self,AObject,aEntry.PropInfo,aData,lHandled);
    if not lHandled then
      if Assigned(aEntry.OnDestream) then
        aEntry.OnDestream(Self,AObject,aEntry,aData)
      else
        aEntry.Converter.DestreamValue(Self,AObject,aEntry,aData);
  except
    On E : Exception do
      if not ContinueAfterError(AObject,aEntry.PropInfo,aData,E) then
        Raise;
  end;
end;


procedure TJSONDeStreamer.RestoreByProperty(const JSON: TJSONObject; AObject: TObject; aMap: TJSONClassMap);

Var
  I,J : Integer;
  JD : TJSONData;
  lEntry : TJSONPropertyMap;
  lCheckUnknown : Boolean;
  lMatched : Array of Boolean;

begin
  lCheckUnknown:=Assigned(FOnUnknownProperty) or (jdoErrorOnUnknownProperty in ActiveOptions);
  lMatched:=[];
  if lCheckUnknown then
    SetLength(lMatched,JSON.Count);
  For I:=0 to aMap.Count-1 do
    begin
    lEntry:=aMap.FEntries[I];
    ActiveSettings:=lEntry;
    JD:=DoMapProperty(AObject,lEntry.PropInfo,JSON);
    If Assigned(JD) then
      begin
      if lCheckUnknown then
        begin
        J:=JSON.IndexOf(JD);
        if J>=0 then
          lMatched[J]:=True;
        end;
      if lEntry.Direction in [jmdBoth,jmdDestreamOnly] then
        RestoreMappedProperty(AObject,lEntry,JD);
      end;
    ActiveSettings:=aMap;
    end;
  if lCheckUnknown then
    For J:=0 to JSON.Count-1 do
      if not lMatched[J] then
        DoUnknownProperty(AObject,JSON.Names[J],JSON.Items[J]);
end;


procedure TJSONDeStreamer.RestoreByMember(const JSON: TJSONObject; AObject: TObject; aMap: TJSONClassMap);

Var
  I,J,lCount : Integer;
  lName : TJSONStringType;
  lEntry : TJSONPropertyMap;
  lBuffer : Array[0..63] of TJSONMemberMatch;
  lDynBuffer : Array of TJSONMemberMatch;
  lMatches : PJSONMemberMatch;
  lCheckUnknown : Boolean;
  lKnown : Array of Boolean;

begin
  lCount:=aMap.Count;
  lDynBuffer:=[];
  if lCount<=Length(lBuffer) then
    lMatches:=@lBuffer[0]
  else
    begin
    SetLength(lDynBuffer,lCount);
    lMatches:=@lDynBuffer[0];
    end;
  if lCount>0 then
    FillChar(lMatches^,lCount*SizeOf(TJSONMemberMatch),0);
  For J:=0 to JSON.Count-1 do
    begin
    lName:=JSON.Names[J];
    if (J<lCount) and aMap.FEntries[J].FReadNameUnique and (aMap.FEntries[J].FReadName=lName) then
      OfferMatch(lMatches,J,J,mqName)
    else
      begin
      MatchNameSlots(aMap.FNames,lName,J,lMatches);
      if Length(aMap.FLowerNames)>0 then
        MatchNameSlots(aMap.FLowerNames,LowerCase(lName),J,lMatches);
      end;
    end;
  For I:=0 to lCount-1 do
    if lMatches[I].Quality>0 then
      begin
      lEntry:=aMap.FEntries[I];
      if lEntry.Direction in [jmdBoth,jmdDestreamOnly] then
        begin
        ActiveSettings:=lEntry;
        RestoreMappedProperty(AObject,lEntry,JSON.Items[lMatches[I].Member]);
        ActiveSettings:=aMap;
        end;
      end;
  lCheckUnknown:=Assigned(FOnUnknownProperty) or (jdoErrorOnUnknownProperty in ActiveOptions);
  if not lCheckUnknown then
    Exit;
  lKnown:=[];
  SetLength(lKnown,JSON.Count);
  For I:=0 to lCount-1 do
    if lMatches[I].Quality>0 then
      lKnown[lMatches[I].Member]:=True;
  For J:=0 to JSON.Count-1 do
    if not lKnown[J] then
      DoUnknownProperty(AObject,JSON.Names[J],JSON.Items[J]);
end;

function TJSONDeStreamer.ExtractDateTime(const S: String): TDateTime;

begin
  Result:=ExtractDateTime(S,dtkDateTime);
end;


function TJSONDeStreamer.ExtractDateTime(const S: String; aKind: TJSONDateTimeKind): TDateTime;

Var
  Fmt : String;
  E,fmtSpecified : Boolean;

begin
  E:=False;
  FMT:=ActiveDateTimeFormat;
  fmtSpecified:=Fmt<>'';
  if Not fmtSpecified then
    begin
    if TryISO8601ToDate(S,Result,True) then
      Exit;
    case aKind of
      dtkDate : FMT:=RFC3339DateFormat;
      dtkTime : FMT:=RFC3339TimeFormat;
    else
      FMT:=RFC3339DateTimeFormat;
    end;
    end;
  Try
    // No TryScanDateTime
    Result:=ScanDatetime(FMT,S);
  except
    if fmtSpecified then
      Raise
    else
      E:=True;
  end;
  if E then
    if not TryStrToDateTime(S,Result) then
      if not TryStrToDate(S,Result) then
        if not TryStrToTime(S,Result) then
          Raise EConvertError.CreateFmt(SInvalidDateTime,[S]);
//  ExtractDateTime(PropData.AsString)
end;

procedure TJSONDeStreamer.RestoreProperty(AObject : TObject;PropInfo : PPropInfo; PropData : TJSONData);

Var
  B : Boolean;

begin
  try
    B:=Not Assigned(FOnRestoreProp);
    If Not B then
      begin
      FOnRestoreProp(Self,AObject,PropInfo,PropData,B);
      If B then
        exit;
      end;
    if (PropData.JSONType<>jtNull) then
      DoRestoreProperty(AObject,PropInfo,PropData)
    else if (jdoNullClearsProperty in ActiveOptions) then
      DoClearProperty(aObject,PropInfo)
    else if not (jdoIgnoreNulls in ActiveOptions) then
      DoRestoreProperty(AObject,PropInfo,PropData)

  except
    On E : Exception do
      If not ContinueAfterError(AObject,PropInfo,PropData,E) then
        Raise;
  end;
end;

procedure TJSONDeStreamer.DoClearProperty(AObject : TObject;PropInfo : PPropInfo);

Var
  PI : PPropInfo;
  TI : PTypeInfo;
  lObj : TObject;
  lListDef : TJSONListDef;

begin
  PI:=PropInfo;
  TI:=PropInfo^.PropType;
  case TI^.Kind of
    tkUnknown :
      Error(SErrUnknownPropertyKind,[PI^.Name]);
    tkDynArray:
      begin
      if jdoFreeReplacedObjects in ActiveOptions then
        FreeArrayObjects(GetDynArrayProp(AObject,PI),TI);
      SetDynArrayProp(AObject,PI,Nil);
      end;
    tkInteger,
    tkEnumeration,
    tkSet,
    tkChar,
    tkWChar,
    tkBool,
    tkQWord,
    tkUChar,
    tkInt64 :
      SetOrdProp(AObject,PI,0);
    tkFloat :
      SetFloatProp(AObject,PI,0.0);
    tkSString,
    tkLString,
    tkAString:
      SetStrProp(AObject,PI,'');
    tkWString :
      SetWideStrProp(AObject,PI,'');
    tkVariant:
      SetVariantProp(AObject,PI,Null);
    tkClass:
      begin
      lObj:=GetObjectProp(AObject,PI);
      lListDef:=Nil;
      if Assigned(lObj) and not ((lObj is TStrings) or (lObj is TCollection)) then
        lListDef:=JSONMapping.FindListDef(lObj.ClassType);
      if lObj is TStrings then
        TStrings(lObj).Clear
      else if lObj is TCollection then
        TCollection(lObj).Clear
      else if Assigned(lListDef) then
        ClearList(lObj,lListDef)
      else if Assigned(PI^.SetProc) then
        begin
        SetObjectProp(AObject,PI,Nil);
        // Components not owned by AObject are left alive.
        if not ((lObj is TComponent) and (TComponent(lObj).Owner<>AObject)) then
          lObj.Free;
        end;
      end;
    tkUString :
      SetUnicodeStrProp(AObject,PI,'');
  else
{
    tkObject,
    tkArray,
    tkRecord,
    tkInterface,
    tkInterfaceRaw,
    tkProcVar,
    tkMethod }
      Error(SErrUnsupportedPropertyKind,[PI^.Name]);
  end;
end;

procedure TJSONDeStreamer.DoRestoreProperty(AObject : TObject;PropInfo : PPropInfo; PropData : TJSONData);

Var
  PI : PPropInfo;
  TI : PTypeInfo;
  JS : TJSONStringType;
  lKind : TJSONDateTimeKind;
  lArray : Pointer;

begin
  PI:=PropInfo;
  TI:=PropInfo^.PropType;
  case TI^.Kind of
    tkUnknown :
      Error(SErrUnknownPropertyKind,[PI^.Name]);
    tkInteger :
      SetOrdProp(AObject,PI,PropData.AsInteger);
    tkInt64 :
      SetOrdProp(AObject,PI,PropData.AsInt64);
    tkEnumeration :
      SetOrdProp(AObject,PI,JSONToEnumValue(TI,PropData,PI^.Name));
    tkFloat :
      begin
      lKind:=DateTimeKind(TI);
      if (lKind<>dtkNone) and (PropData.JSONType=jtString) then
        SetFloatProp(AObject,PI,ExtractDateTime(PropData.AsString,lKind))
      else
        SetFloatProp(AObject,PI,PropData.AsFloat)
      end;
    tkSet :
      If PropData.JSONType=jtString then
        SetSetProp(AObject,PI,PropData.AsString)
      else if (PropData.JSONType=jtArray) then
        SetOrdProp(AObject,PI,ArrayToSet(TI,JSONToSetElements(TI,TJSONArray(PropData),PI^.Name)));
    tkDynArray:
      begin
      lArray:=Nil;
      try
        try
          DestreamDynArray(AObject,PI,lArray,TI,PropData);
        except
          FreeArrayObjects(lArray,TI);
          Raise;
        end;
        if jdoFreeReplacedObjects in ActiveOptions then
          FreeArrayObjects(GetDynArrayProp(AObject,PI),TI);
        SetDynArrayProp(AObject,PI,lArray);
      finally
        DynArrayClear(lArray,TI);
      end;
      end;
    tkChar:
      begin
      JS:=PropData.AsString;
      If (JS<>'') then
        SetOrdProp(AObject,PI,Ord(JS[1]));
      end;
    tkSString,
    tkLString,
    tkAString:
      SetStrProp(AObject,PI,PropData.AsString);
    tkWString :
      SetWideStrProp(AObject,PI,PropData.AsUnicodeString);
    tkVariant:
      SetVariantProp(AObject,PI,JSONToVariant(PropData));
    tkClass:
      DeStreamClassProperty(AObject,PI,PropData);
    tkWChar :
      begin
      JS:=PropData.asString;
      If (JS<>'') then
        SetOrdProp(AObject,PI,Ord(JS[1]));
      end;
    tkBool :
      SetOrdProp(AObject,PI,Ord(PropData.AsBoolean));
    tkQWord :
      SetOrdProp(AObject,PI,Int64(PropData.AsQWord));
    tkObject,
    tkArray,
    tkRecord,
    tkInterface,
    tkInterfaceRaw,
    tkProcVar,
    tkMethod :
      Error(SErrUnsupportedPropertyKind,[PI^.Name]);
    tkUString :
      SetUnicodeStrProp(AObject,PI,PropData.AsUnicodeString);
    tkUChar:
      begin
      JS:=PropData.asString;
      If (JS<>'') then
        SetOrdProp(AObject,PI,Ord(JS[1]));
      end;
  end;
end;

function TJSONDeStreamer.DoMapProperty(AObject: TObject; PropInfo: PPropInfo; JSON: TJSONObject): TJSONData;
var
  J: Integer;
  lName: TJSONStringType;
begin
  lName:=PropInfo^.Name;
  J := JSON.IndexOfName(lName,(jdoCaseInsensitive in ActiveOptions));
  if (J<0) and (jdoStripUnderscorePrefix in ActiveOptions) and (Length(lName)>1) and (lName[1]='_') then
    J := JSON.IndexOfName(Copy(lName,2,Length(lName)-1),(jdoCaseInsensitive in ActiveOptions));
  if J > -1 then
    Result := JSON.Items[J]
  else
    Result := nil;
end;

procedure TJSONDeStreamer.DoBeforeReadObject(Const JSON: TJSONObject; AObject: TObject);
begin
  If Assigned(FBeforeReadObject) then
    FBeforeReadObject(Self,AObject,JSON);
end;

procedure TJSONDeStreamer.DoAfterReadObject(Const JSON: TJSONObject; AObject: TObject);
begin
  If Assigned(FAfterReadObject) then
    FAfterReadObject(Self,AObject,JSON)
end;

procedure TJSONDeStreamer.JSONToObject(const JSON: TJSONObject; AObject: TObject
  );
Var
  lMap : TJSONClassMap;
  lSaved : TJSONMapSettings;
  lListDef : TJSONListDef;

begin
  EnterObject;
  try
    DoBeforeReadObject(JSON, AObject);
    if (AObject is TStrings) or (AObject is TCollection) then
      lListDef:=Nil
    else
      lListDef:=JSONMapping.FindListDef(AObject.ClassType);
    If (AObject is TStrings) then
      JSONToStrings(JSON,AObject as TStrings)
    else If (AObject is TCollection) then
      JSONToCollection(JSON, AObject as TCollection)
    else If Assigned(lListDef) then
      JSONToList(JSON,AObject,lListDef)
    else
      begin
      lMap:=GetClassMap(AObject.ClassType);
      lSaved:=ActiveSettings;
      ActiveSettings:=lMap;
      try
        if MapPropertyOverridden then
          RestoreByProperty(JSON,AObject,lMap)
        else
          RestoreByMember(JSON,AObject,lMap);
      finally
        ActiveSettings:=lSaved;
      end;
      end;
    DoAfterReadObject(JSON, AObject);
  finally
    LeaveObject;
  end;
end;

procedure TJSONDeStreamer.JSONToCollection(const JSON: TJSONStringType;
  ACollection: TCollection);
Var
  D : TJSONData;

begin
  D:=ObjectFromString(JSON);
  try
    if Assigned(D) then
      JSONToCollection(D,ACollection);
  finally
    D.Free;
  end;
end;

procedure TJSONDeStreamer.JSONToCollection(const JSON: TJSONData;
  ACollection: TCollection);

Var
  I : integer;
  A : TJSONArray;

begin
  If (JSON.JSONType=jtArray) then
    A:=JSON As TJSONArray
  else if JSON.JSONType=jtObject then
    A:=(JSON as TJSONObject).Arrays['Items']
  else
    Error(SErrUnsupportedCollectionType,[JSONTypeName(JSON.JSONType)]);
  ACollection.Clear;
  For I:=0 to A.Count-1 do
    If (A.Types[i]<>jtObject) then
      Error(SErrUnsupportedCollectionItemType,[I,JSONTypeName(A.Types[I])])
    else
      JSONToObject(A.Objects[i],ACollection.Add);
end;

procedure TJSONDeStreamer.JSONToStrings(const JSON: TJSONStringType;
  AStrings: TSTrings);
Var
  D : TJSONData;

begin
  D:=ObjectFromString(JSON);
  try
    JSONToStrings(D,AStrings);
  finally
    D.Free;
  end;
end;

function TJSONDeStreamer.GetObject(AInstance: TObject;
  const APropName: TJSONStringType; D: TJSONObject; PropInfo: PPropInfo
  ): TObject;

Var
  C : TClass;

begin
  C:=Nil;
  If Assigned(PropInfo) then
    C:=GetTypeData(Propinfo^.PropType)^.ClassType;
  Result:=CreateObject(AInstance,PropInfo,C,APropName,D);
end;


function TJSONDeStreamer.CreateObject(aInstance: TObject; aPropInfo: PPropInfo; aClass: TClass;
  const aName: TJSONStringType; aData: TJSONObject): TObject;

begin
  Result:=Nil;
  If Assigned(FOnGetObject) then
    FOnGetObject(Self,aInstance,aPropInfo,aData,aName,Result);
  If (Result=Nil) and (aInstance is TComponent) and Assigned(aClass) and aClass.InheritsFrom(TComponent) then
    Result:=TComponentClass(aClass).Create(TComponent(aInstance));
end;


function TJSONDeStreamer.JSONToEnumValue(aTypeInfo: PTypeInfo; aData: TJSONData; const aName: String): Integer;

Var
  lTD : PTypeData;

begin
  Result:=0;
  Case aData.JSONType of
    jtNumber:
      Result:=aData.AsInteger;
    jtString:
      begin
      Result:=GetEnumValue(aTypeInfo,aData.AsString);
      if Result<0 then
        Error(SErrInvalidEnumName,[aData.AsString,aName]);
      end;
  else
    Error(SErrUnSupportedEnumDataType,[aName,GetEnumName(TypeInfo(TJSONType),Ord(aData.JSONType))]);
  end;
  lTD:=GetTypeData(aTypeInfo);
  if (Result<lTD^.MinValue) or (Result>lTD^.MaxValue) then
    Error(SErrEnumValueOutOfRange,[Result,aName]);
end;


function TJSONDeStreamer.JSONToSetElements(aTypeInfo: PTypeInfo; aData: TJSONArray; const aName: String): TBytes;

Var
  I,lValue : Integer;
  lCompType : PTypeInfo;
  lTD : PTypeData;
  lStr : TJSONStringType;

begin
  lCompType:=GetTypeData(aTypeInfo)^.CompType;
  lTD:=GetTypeData(lCompType);
  Result:=[];
  SetLength(Result,aData.Count);
  For I:=0 to aData.Count-1 do
    begin
    Case aData.Types[I] of
      jtNumber:
        lValue:=aData.Integers[I];
      jtString:
        begin
        lStr:=aData.Strings[I];
        if not TryStrToInt(lStr,lValue) then
          if lCompType^.Kind=tkEnumeration then
            lValue:=GetEnumValue(lCompType,lStr)
          else
            lValue:=-1;
        end;
    else
      lValue:=-1;
    end;
    if (lValue<0) or (lValue>High(Byte)) or (lValue<lTD^.MinValue) or (lValue>lTD^.MaxValue) then
      Error(SErrInvalidSetValue,[aData.Items[I].AsJSON,aName]);
    Result[I]:=lValue;
    end;
end;


procedure TJSONDeStreamer.FreeArrayObjects(aArray: Pointer; aTypeInfo: PTypeInfo);

Var
  I : Integer;
  lTD : PTypeData;
  lElType : PTypeInfo;
  lElement : PPointer;

begin
  lTD:=GetTypeData(aTypeInfo);
  lElType:=lTD^.ElType2;
  if not (lElType^.Kind in [tkClass,tkDynArray]) then
    Exit;
  For I:=0 to DynArraySize(aArray)-1 do
    begin
    lElement:=PPointer(PByte(aArray)+I*lTD^.elSize);
    if lElType^.Kind=tkClass then
      FreeAndNil(TObject(lElement^))
    else
      FreeArrayObjects(lElement^,lElType);
    end;
end;


procedure TJSONDeStreamer.DestreamDynArray(aInstance: TObject; aPropInfo: PPropInfo; var aArray: Pointer;
  aTypeInfo: PTypeInfo; aData: TJSONData);

Var
  I : Integer;
  lLen : SizeInt;
  lTD : PTypeData;
  lElType : PTypeInfo;

begin
  DynArrayClear(aArray,aTypeInfo);
  if aData.JSONType=jtNull then
    Exit;
  if aData.JSONType<>jtArray then
    Error(SErrUnsupportedArrayData,[aTypeInfo^.Name,JSONTypeName(aData.JSONType)]);
  lTD:=GetTypeData(aTypeInfo);
  lElType:=lTD^.ElType2;
  lLen:=aData.Count;
  if lLen=0 then
    Exit;
  DynArraySetLength(aArray,aTypeInfo,1,@lLen);
  For I:=0 to aData.Count-1 do
    DestreamElement(aInstance,aPropInfo,PByte(aArray)+I*lTD^.elSize,lElType,aData.Items[I]);
end;


procedure TJSONDeStreamer.DestreamElement(aInstance: TObject; aPropInfo: PPropInfo; aElement: Pointer;
  aTypeInfo: PTypeInfo; aData: TJSONData);

Var
  lTD : PTypeData;
  lKind : TJSONDateTimeKind;
  lStr : TJSONStringType;
  lRaw : RawByteString;
  lUStr : UnicodeString;
  lObj : TObject;
  lFloat : Extended;

begin
  lObj:=Nil;
  if (aData.JSONType=jtNull) and (aTypeInfo^.Kind<>tkVariant) then
    Exit;
  lTD:=GetTypeData(aTypeInfo);
  Case aTypeInfo^.Kind of
    tkInteger:
      WriteOrdinal(aElement,lTD^.OrdType,aData.AsInt64);
    tkEnumeration:
      WriteOrdinal(aElement,lTD^.OrdType,JSONToEnumValue(aTypeInfo,aData,aTypeInfo^.Name));
    tkBool:
      WriteOrdinal(aElement,lTD^.OrdType,Ord(aData.AsBoolean));
    tkChar:
      begin
      lStr:=aData.AsString;
      if lStr<>'' then
        PAnsiChar(aElement)^:=lStr[1];
      end;
    tkWChar,
    tkUChar:
      begin
      lUStr:=aData.AsUnicodeString;
      if lUStr<>'' then
        PWideChar(aElement)^:=lUStr[1];
      end;
    tkInt64:
      PInt64(aElement)^:=aData.AsInt64;
    tkQWord:
      PQWord(aElement)^:=aData.AsQWord;
    tkFloat:
      begin
      lKind:=DateTimeKind(aTypeInfo);
      if (lKind<>dtkNone) and (aData.JSONType=jtString) then
        lFloat:=ExtractDateTime(aData.AsString,lKind)
      else
        lFloat:=aData.AsFloat;
      WriteFloat(aElement,lTD^.FloatType,lFloat);
      end;
    tkSet:
      if aData.JSONType=jtString then
        StringToSet(aTypeInfo,aData.AsString,aElement)
      else if aData.JSONType=jtArray then
        ArrayToSet(aTypeInfo,JSONToSetElements(aTypeInfo,TJSONArray(aData),aTypeInfo^.Name),aElement)
      else
        Error(SErrInvalidSetValue,[aData.AsJSON,aTypeInfo^.Name]);
    tkSString:
      PShortString(aElement)^:=Copy(aData.AsString,1,lTD^.MaxLength);
    tkLString,
    tkAString:
      begin
      lRaw:=aData.AsString;
      SetCodePage(lRaw,lTD^.CodePage,True);
      PRawByteString(aElement)^:=lRaw;
      end;
    tkUString:
      PUnicodeString(aElement)^:=aData.AsUnicodeString;
    tkWString:
      PWideString(aElement)^:=aData.AsUnicodeString;
    tkVariant:
      PVariant(aElement)^:=JSONToVariant(aData);
    tkClass:
      begin
      Case aData.JSONType of
        jtObject:
          lObj:=CreateObject(aInstance,aPropInfo,lTD^.ClassType,'',TJSONObject(aData));
        jtString:
          lObj:=CreateObject(aInstance,aPropInfo,lTD^.ClassType,aData.AsString,Nil);
      else
        Error(SErrUnsupportedObjectData,[JSONTypeName(aData.JSONType)]);
      end;
      if lObj=Nil then
        Error(SErrCannotCreateObject,[aTypeInfo^.Name]);
      PPointer(aElement)^:=lObj;
      if aData.JSONType=jtObject then
        JSONToObject(TJSONObject(aData),lObj);
      end;
    tkDynArray:
      DestreamDynArray(aInstance,aPropInfo,PPointer(aElement)^,aTypeInfo,aData);
  else
    Error(SErrUnsupportedArrayElementType,[aTypeInfo^.Name,GetEnumName(TypeInfo(TTypeKind),Ord(aTypeInfo^.Kind))]);
  end;
end;


procedure TJSONDeStreamer.DoUnknownProperty(aObject: TObject; const aName: TJSONStringType; aValue: TJSONData);

Var
  lHandled : Boolean;

begin
  lHandled:=False;
  if Assigned(FOnUnknownProperty) then
    FOnUnknownProperty(Self,aObject,aName,aValue,lHandled);
  if not lHandled and (jdoErrorOnUnknownProperty in ActiveOptions) then
    Error(SErrUnknownProperty,[aObject.ClassName,aName]);
end;


procedure TJSONDeStreamer.JSONToObjectList(const JSON: TJSONData; aList: TObjectList; aPropInfo: PPropInfo);

Var
  lListDef : TJSONListDef;
  lOwnDef : TJSONListDef;

begin
  lListDef:=JSONMapping.FindListDef(aList.ClassType);
  if Assigned(lListDef) then
    JSONToList(JSON,aList,lListDef,aPropInfo)
  else
    begin
    lOwnDef:=TJSONListDef.Create(TObjectList,TJSONObjectListManipulator.Create,Nil);
    try
      JSONToList(JSON,aList,lOwnDef,aPropInfo);
    finally
      lOwnDef.Free;
    end;
    end;
end;


procedure TJSONDeStreamer.ClearList(aList: TObject; aDef: TJSONListDef);

Var
  I : Integer;
  lManipulator : TJSONListManipulator;

begin
  lManipulator:=aDef.Manipulator;
  if (jdoFreeReplacedObjects in ActiveOptions) and not lManipulator.OwnsItems(aList) then
    For I:=0 to lManipulator.Count(aList)-1 do
      lManipulator.GetItem(aList,I).Free;
  lManipulator.Clear(aList);
end;


procedure TJSONDeStreamer.JSONToList(const JSON: TJSONData; aList: TObject; aDef: TJSONListDef; aPropInfo: PPropInfo;
  aOwner: TObject);

Var
  I : Integer;
  lArray : TJSONArray;
  lObj : TObject;
  lClass : TClass;
  lManipulator : TJSONListManipulator;

begin
  lArray:=Nil;
  Case JSON.JSONType of
    jtArray:
      lArray:=TJSONArray(JSON);
    jtObject:
      begin
      lArray:=TJSONArray(TJSONObject(JSON).Find('Objects',jtArray));
      if lArray=Nil then
        Exit;
      end;
  else
    Error(SErrUnsupportedObjectListType,[JSONTypeName(JSON.JSONType)]);
  end;
  lManipulator:=aDef.Manipulator;
  lClass:=Nil;
  if (ActiveSettings is TJSONPropertyMap) and (TJSONPropertyMap(ActiveSettings).PropInfo=aPropInfo) then
    lClass:=TJSONPropertyMap(ActiveSettings).ItemClass;
  if lClass=Nil then
    lClass:=aDef.ItemClass;
  if lClass=Nil then
    lClass:=lManipulator.ItemClass(aList);
  ClearList(aList,aDef);
  For I:=0 to lArray.Count-1 do
    begin
    Case lArray.Types[I] of
      jtNull:
        begin
        lManipulator.AddItem(aList,Nil);
        Continue;
        end;
      jtObject: ;
    else
      Error(SErrUnsupportedObjectListItemType,[I,JSONTypeName(lArray.Types[I])]);
    end;
    lObj:=CreateObject(aList,aPropInfo,lClass,'',lArray.Objects[I]);
    if (lObj=Nil) and Assigned(lClass) and lClass.InheritsFrom(TComponent) then
      if aOwner is TComponent then
        lObj:=TComponentClass(lClass).Create(TComponent(aOwner))
      else
        lObj:=TComponentClass(lClass).Create(Nil);
    if lObj=Nil then
      lObj:=lManipulator.CreateItem(aList,lClass);
    if lObj=Nil then
      if lClass=Nil then
        Error(SErrNoItemClass,[aList.ClassName])
      else
        Error(SErrCannotCreateObject,[aList.ClassName]);
    lManipulator.AddItem(aList,lObj);
    JSONToObject(lArray.Objects[I],lObj);
    end;
end;

procedure TJSONDeStreamer.JSONToStrings(const JSON: TJSONData;
  AStrings: TSTrings);

Var
  O  : TJSONObject;
  D  : TJSONData;
  I  : Integer;
  IO : TObject;
  N  : TJSONStringType;

begin
  Case JSON.JSONType of
    jtString:
      AStrings.Text:=JSON.AsString;
    jtArray:
      begin
      AStrings.Clear;
      For I:=0 to JSON.Count-1 do
        begin
        if not (JSON.Items[i].JSONType=jtString) then
          Error(SErrUnsupportedStringsItemType,[i,JSONTypeName(JSON.Items[i].JSONType)]);
        AStrings.Add(JSON.Items[i].AsString);
        end;
      end;
    jtObject:
      begin
      O:=JSON As TJSONObject;
      If (O.Count=1) and (O.Names[0]='Strings') and (O.Items[0].JSONType=jtArray) then
        JSONToStrings(O.Items[0],AStrings)
      else
        begin
        AStrings.Clear;
        For I:=0 to O.Count-1 do
          begin
          D:=O.Items[i];
          N:=O.Names[i];
          If D.JSONType=jtNull then
            IO:=Nil
          else if D.JSONType=jtObject then
            IO:=GetObject(AStrings,N,TJSONOBject(D),Nil)
          else
            Error(SErrUnsupportedStringsObjectType,[D,JSONTypeName(D.JSONType)]);
          AStrings.AddObject(O.Names[i],IO);
          end;
        end;
      end;
  else
    Error(SErrUnsupportedStringsType,[JSONTypeName(JSON.JSONType)]);
  end;
end;

Procedure TStreamChildrenHelper.StreamChild(AChild : TComponent);

begin
  FChildren.Add(FStreamer.ObjectToJSON(AChild));
end;

Function TStreamChildrenHelper.StreamChildren(AComponent : TComponent; AStreamer : TJSONStreamer): TJSONArray;

begin
  FStreamer:=AStreamer;
  Result:=TJSONArray.Create;
  try
    FChildren:=Result;
    AComponent.GetStreamChildren(@StreamChild,AComponent);
  except
    FreeAndNil(Result);
    Raise;
  end;
end;

{ TJSONFiler }

procedure TJSONFiler.Error(Const Msg: String);
begin
  Raise EJSONRTTI.Create(Name+' : '+Msg);
end;

procedure TJSONFiler.Error(Const FMT: String; Args: array of const);
begin
  Raise EJSONRTTI.CreateFmt(Name+' : '+FMT,Args);
end;


destructor TJSONFiler.Destroy;

begin
  ClearLocalMaps;
  inherited Destroy;
end;


procedure TJSONFiler.ClearLocalMaps;

begin
  if Assigned(FLocalMaps) then
    begin
    FLocalMaps.FreeMaps;
    FreeAndNil(FLocalMaps);
    end;
  FLocalMapsStale:=False;
end;


procedure TJSONFiler.InvalidateLocalMaps;

begin
  if FDepth=0 then
    ClearLocalMaps
  else
    FLocalMapsStale:=True;
end;


function TJSONFiler.GetClassMap(aClass: TClass): TJSONClassMap;

begin
  if FUseGlobalMapping then
    Exit(JSONMapping.GetClassMap(aClass));
  Result:=GetSharedClassMap(aClass);
  if Result<>Nil then
    Exit;
  if FLocalMaps=Nil then
    FLocalMaps:=TJSONClassMapTable.Create(8);
  Result:=FLocalMaps.Find(aClass);
  if Result=Nil then
    begin
    Result:=CreateLocalClassMap(aClass);
    Result.Freeze;
    FLocalMaps.Add(Result);
    end;
end;


procedure TJSONFiler.EnterObject;

begin
  Inc(FDepth);
end;


procedure TJSONFiler.LeaveObject;

begin
  Dec(FDepth);
  if (FDepth=0) and FLocalMapsStale then
    ClearLocalMaps;
end;

{ TJSONStreamer }

constructor TJSONStreamer.Create(AOwner: TComponent);
begin
  Inherited;
end;

destructor TJSONStreamer.Destroy;
begin
  Inherited;
end;


Function TJSONStreamer.StreamChildren(AComp : TComponent) : TJSONArray;

begin
  With TStreamChildrenHelper.Create do
    try
      Result:=StreamChildren(AComp,Self);
    finally
      Free;
    end;
end;

function TJSONStreamer.GetChildProperty: String;
begin
  Result:=FChildProperty;
  If (Result='') then
    Result:='Children';
end;

function TJSONStreamer.IsChildStored: boolean;
begin
  Result:=(GetChildProperty<>'Children');
end;


function TJSONStreamer.GetActiveOptions: TJSONStreamOptions;

begin
  if Assigned(ActiveSettings) then
    Result:=ActiveSettings.StreamOptions
  else if UseGlobalMapping then
    Result:=JSONMapping.StreamOptions
  else
    Result:=FOptions;
end;


function TJSONStreamer.GetActiveDateTimeFormat: String;

begin
  if Assigned(ActiveSettings) then
    Result:=ActiveSettings.DateTimeFormat
  else if UseGlobalMapping then
    Result:=JSONMapping.DateTimeFormat
  else
    Result:=FDateTimeFormat;
end;


procedure TJSONStreamer.SetDateTimeFormat(const aValue: String);

begin
  if FDateTimeFormat=aValue then
    Exit;
  FDateTimeFormat:=aValue;
  InvalidateLocalMaps;
end;


procedure TJSONStreamer.SetOptions(aValue: TJSONStreamOptions);

begin
  if FOptions=aValue then
    Exit;
  FOptions:=aValue;
  InvalidateLocalMaps;
end;


function TJSONStreamer.CreateLocalClassMap(aClass: TClass): TJSONClassMap;

Var
  I : Integer;
  lEntry : TJSONPropertyMap;

begin
  Result:=TJSONClassMap.Create(aClass,FOptions,[],FDateTimeFormat);
  For I:=0 to Result.Count-1 do
    begin
    lEntry:=Result.Entries[I];
    lEntry.JSONName:=ExportPropertyName(lEntry.PropertyName);
    end;
end;


function TJSONStreamer.ExportPropertyNameOverridden: Boolean;

Var
  lMethod : TJSONExportPropertyNameMethod;

begin
  lMethod:=@ExportPropertyName;
  Result:=TMethod(lMethod).Code<>Pointer(@TJSONStreamer.ExportPropertyName);
end;


function TJSONStreamer.GetSharedClassMap(aClass: TClass): TJSONClassMap;

begin
  if ExportPropertyNameOverridden then
    Result:=Nil
  else
    Result:=GSharedMaps.GetSettingsMap(aClass,FOptions,[],FDateTimeFormat);
end;


function TJSONStreamer.StreamMappedProperty(const AObject: TObject; aEntry: TJSONPropertyMap): TJSONData;

begin
  if Assigned(aEntry.OnStream) then
    Result:=aEntry.OnStream(Self,AObject,aEntry)
  else if Assigned(aEntry.Converter) then
    Result:=aEntry.Converter.StreamValue(Self,AObject,aEntry)
  else
    Exit(StreamProperty(AObject,aEntry.PropInfo));
  If Assigned(FOnStreamProperty) then
    FOnStreamProperty(Self,AObject,aEntry.PropInfo,Result);
end;

function TJSONStreamer.ObjectToJSON(Const AObject: TObject): TJSONObject;

Var
  lMap : TJSONClassMap;
  lEntry : TJSONPropertyMap;
  lSaved : TJSONMapSettings;
  lListDef : TJSONListDef;
  PD : TJSONData;
  I : Integer;

begin
  Result:=Nil;
  If (AObject=Nil) then
    Exit;
  Result:=TJSONObject.Create;
  EnterObject;
  try
    try
      If Assigned(FBeforeStreamObject) then
        FBeforeStreamObject(Self,AObject,Result);
      if (AObject is TStrings) or (AObject is TCollection) then
        lListDef:=Nil
      else
        lListDef:=JSONMapping.FindListDef(AObject.ClassType);
      If AObject is TStrings then
        Result.Add('Strings',StreamTStrings(Tstrings(AObject)))
      else If AObject is TCollection then
        Result.Add('Items',StreamCollection(TCollection(AObject)))
      else if Assigned(lListDef) then
        Result.Add('Objects',StreamList(AObject,lListDef.Manipulator))
      else if (jsoStreamTlist in ActiveOptions) and (AObject is TList) then
        Result.Add('Objects', StreamTList(TList(AObject)))
      else
        begin
        lMap:=GetClassMap(AObject.ClassType);
        lSaved:=ActiveSettings;
        ActiveSettings:=lMap;
        try
          For I:=0 to lMap.Count-1 do
            begin
            lEntry:=lMap.FEntries[I];
            if lEntry.Direction in [jmdSkip,jmdDestreamOnly] then
              Continue;
            ActiveSettings:=lEntry;
            PD:=StreamMappedProperty(AObject,lEntry);
            ActiveSettings:=lMap;
            If (PD<>Nil) then
              Result.Add(lEntry.StreamName,PD);
            end;
          If (jsoStreamChildren in ActiveOptions) and (AObject is TComponent) then
            Result.Add(ChildProperty,StreamChildren(TComponent(AObject)));
        finally
          ActiveSettings:=lSaved;
        end;
        If Assigned(FAfterStreamObject) then
          FAfterStreamObject(Self,AObject,Result);
        end;
    except
      FreeAndNil(Result);
      Raise;
    end;
  finally
    LeaveObject;
  end;
end;

function TJSONStreamer.StreamProperty(Const AObject: TObject; Const PropertyName : String): TJSONData;

begin
  Result:=StreamProperty(AObject,GetPropInfo(AObject,PropertyName));
end;

Function TJSONStreamer.StreamVariant(Const Data : Variant): TJSONData;

Var
  A : TJSONArray;
  I : Integer;

begin
  Result:=Nil;
  If VarIsArray(Data) then
    begin
    A:=TJSONArray.Create;
    try
      For I:=VarArrayLowBound(Data,1) to VarArrayHighBound(Data,1) do
        A.Add(StreamVariant(Data[i]));
    except
      FreeAndNil(A);
      Raise;
    end;
    Exit(A);
    end;
  If VarIsEmpty(Data) or VarisNull(Data) or (Data=UnAssigned) then
    Exit(TJSONNull.Create);
  Case VarType(Data) of
    varshortint,
    varbyte,
    varword,
    varsmallint,
    varinteger :
      Result:=TJSONIntegerNumber.Create(Data);
    varlongword,
    varint64 :
      Result:=TJSONInt64Number.Create(Data);
    varqword :
      Result:=TJSONQWordNumber.Create(Data);
    vardecimal,
    varsingle,
    vardouble,
    varCurrency :
      Result:=TJSONFloatNumber.Create(Data);
    varString,
    varolestr :
      Result:=TJSONString.Create(Data);
    varboolean :
      Result:=TJSONBoolean.Create(Data);
    varDate :
      if jsoDateTimeAsString in ActiveOptions then
        Result:=FormatDateProp(Data)
      else
        Result:=TJSONFloatNumber.Create(Data);
  else
    Error(SErrUnsupportedVariantType,[VarType(Data)])
  end;
end;

function TJSONStreamer.ObjectToJSONString(AObject: TObject): TJSONStringType;

Var
  O : TJSONData;

begin
  O:=ObjectToJSON(AObject);
  try
    if (jsoUseFormatString in ActiveOptions) then
      Result:=O.FormatJSON()
    else
      Result:=O.AsJSON;
  finally
    FreeAndNil(O);
  end;
end;

function TJSONStreamer.StringsToJSON(Const Strings: TStrings; AsObject: Boolean = False): TJSONStringType;

Var
  D : TJSONData;

begin
  If ASObject then
    D:=StreamTSTringsObject(Strings)
  else
    D:=StreamTStringsArray(Strings);
  try
    if (jsoUseFormatString in ActiveOptions) then
      Result:=D.FormatJSON
    else
      Result:=D.AsJSON;
  finally
    FreeAndNil(D);
  end;
end;

function TJSONStreamer.CollectionToJSON(const ACollection: TCollection
  ): TJSONStringType;

Var
  D : TJSONArray;

begin
  D:=StreamCollection(ACollection);
  try
    if (jsoUseFormatString in ActiveOptions) then
      Result:=D.FormatJSON()
    else
    Result:=D.AsJSON;
  finally
    FreeAndNil(D);
  end;
end;

function TJSONStreamer.VariantToJSON(const Data: Variant): TJSONStringType;

Var
  D : TJSONData;

begin
  D:=StreamVariant(Data);
  try
    if (jsoUseFormatString in ActiveOptions) then
      Result:=D.FormatJSON()
    else
      Result:=D.AsJSON;
  finally
    FreeAndNil(D);
  end;
end;

function TJSONStreamer.StreamTList(const AList: TList): TJSONArray;
var
  I : Integer;
  o : TJSONObject;
begin
  Result:=TJSONArray.Create;
  try
    for I:=0 to AList.Count-1 do begin
      o := ObjectToJSON(TObject(AList.Items[i]));
      if Assigned(o) then
        Result.Add(o);
    end;
  except
    FreeAndNil(Result);
    Raise;
  end;
end;

Function TJSONStreamer.StreamTStringsArray(Const AStrings : TStrings) : TJSONArray;

Var
  I : Integer;

begin
  Result:=TJSONArray.Create;
  try
    For I:=0 to AStrings.Count-1 do
      Result.Add(AStrings[i]);
  except
    FreeAndNil(Result);
    Raise;
  end;
end;

function TJSONStreamer.StreamTStringsObject(Const AStrings: TStrings): TJSONObject;

Var
  I : Integer;
  O : TJSONData;

begin
  Result:=TJSONObject.Create;
  try
    For I:=0 to AStrings.Count-1 do
      begin
      O:=ObjectToJSON(AStrings.Objects[i]);
      If O=Nil then
        O:=TJSONNull.Create;
      Result.Add(AStrings[i],O);
      end;
  except
    FreeAndNil(Result);
    Raise;
  end;
end;

function TJSONStreamer.StreamTStrings(Const AStrings: TStrings): TJSONData;
begin
  If jsoTStringsAsArray in ActiveOptions then
    Result:=StreamTStringsArray(AStrings)
  else If jsoTStringsAsObject in ActiveOptions then
    Result:=StreamTStringsObject(AStrings)
  else
    Result:=TJSONString.Create(AStrings.Text);
end;


Function TJSONStreamer.StreamCollection(Const ACollection : TCollection) : TJSONArray;

Var
  I : Integer;

begin
  Result:=TJSONArray.Create;
  try
    For I:=0 to ACollection.Count-1 do
      Result.Add(ObjectToJSON(ACollection.Items[i]));
  except
    FreeAndNil(Result);
    Raise;
  end;
end;

function TJSONStreamer.StreamObjectList(const AnObjectList: TObjectList): TJSONArray;
Var
  I : Integer;

begin
  if not Assigned(AnObjectList) then
    Result:=Nil;
  Result:=TJSONArray.Create;
  try
    For I:=0 to AnObjectList.Count-1 do
      Result.Add(ObjectToJSON(AnObjectList.Items[i]));
  except
    FreeAndNil(Result);
    Raise;
  end;
end;

function TJSONStreamer.StreamList(const aList: TObject; aManipulator: TJSONListManipulator): TJSONArray;

Var
  I : Integer;
  lItem : TObject;

begin
  Result:=TJSONArray.Create;
  try
    For I:=0 to aManipulator.Count(aList)-1 do
      begin
      lItem:=aManipulator.GetItem(aList,I);
      if lItem=Nil then
        Result.Add(TJSONNull.Create)
      else
        Result.Add(ObjectToJSON(lItem));
      end;
  except
    FreeAndNil(Result);
    Raise;
  end;
end;


function TJSONStreamer.StreamClassProperty(const AObject: TObject): TJSONData;

Var
  lListDef : TJSONListDef;

begin
  Result:=Nil;
  If (AObject=Nil) then
    Result:=TJSONNull.Create()
  else if (AObject is TComponent) then
    begin
    if (csSubComponent in TComponent(AObject).ComponentStyle) or (jsoComponentsInline in ActiveOptions) then
      Result:=ObjectToJSON(AObject)
    else
      Result:=TJSONString.Create(TComponent(AObject).Name);
    end
  else if (AObject is TStrings) then
    Result:=StreamTStrings(TStrings(AObject))
  else if (AObject is TCollection) then
    Result:=StreamCollection(TCollection(Aobject))
  else
    begin
    lListDef:=JSONMapping.FindListDef(AObject.ClassType);
    if Assigned(lListDef) then
      Result:=StreamList(AObject,lListDef.Manipulator)
    else // Normally, this is only TPersistent.
      Result:=ObjectToJSON(AObject);
    end;
end;

function TJSONStreamer.StreamProperty(Const AObject: TObject; PropertyInfo: PPropInfo): TJSONData;

Var
  PI : PPropInfo;
  PT : PTypeInfo;

begin
  Result:=Nil;
  PI:=PropertyInfo;
  PT:=PI^.PropType;
  Case PT^.Kind of
    tkUnknown :
      Error(SErrUnknownPropertyKind,[PI^.Name]);
    tkInteger :
      Result:=TJSONIntegerNumber.Create(GetOrdProp(AObject,PI));
    tkEnumeration :
      Result:=StreamEnumValue(PT,GetOrdProp(AObject,PI));
    tkFloat :
      Result:=StreamFloatValue(PT,GetFloatProp(AObject,PI));
    tkSet :
      Result:=StreamSetElements(PT,SetToArray(PT,LongInt(GetOrdProp(AObject,PI))));
    tkDynArray :
      Result:=StreamDynArray(GetDynArrayProp(AObject,PI),PT);
    tkChar:
      Result:=TJSONString.Create(AnsiChar(GetOrdProp(AObject,PI)));
    tkSString,
    tkLString,
    tkAString:
      Result:=TJSONString.Create(GetStrProp(AObject,PI));
    tkWString :
      Result:=TJSONString.Create(GetWideStrProp(AObject,PI));
    tkVariant:
      Result:=StreamVariant(GetVariantProp(AObject,PI));
    tkClass:
      Result:=StreamClassProperty(GetObjectProp(AObject,PI));
    tkWChar :
      Result:=TJSONString.Create(WideChar(GetOrdProp(AObject,PI)));
    tkBool :
      Result:=TJSONBoolean.Create(GetOrdProp(AObject,PropertyInfo)<>0);
    tkInt64 :
      Result:=TJSONInt64Number.Create(GetOrdProp(AObject,PropertyInfo));
    tkQWord :
      Result:=TJSONQWordNumber.Create(QWord(GetOrdProp(AObject,PropertyInfo)));
    tkObject :
      Result:=ObjectToJSON(GetObjectProp(AObject,PropertyInfo));
    tkArray,
    tkRecord,
    tkInterface,
    tkInterfaceRaw,
    tkProcVar,
    tkMethod :
      Error(SErrUnsupportedPropertyKind,[PI^.Name]);
    tkUString :
      Result:=TJSONString.Create(GetWideStrProp(AObject,PI));
    tkUChar:
      Result:=TJSONString.Create(UnicodeChar(GetOrdProp(AObject,PI)));
  end;
  If Assigned(FOnStreamProperty) then
    FOnStreamProperty(Self,AObject,PI,Result);
end;

function TJSONStreamer.FormatDateProp(Const DateTime: TDateTime): TJSONString;

begin
  Result:=FormatDateProp(DateTime,dtkDateTime);
end;


function TJSONStreamer.FormatDateProp(const DateTime: TDateTime; aKind: TJSONDateTimeKind): TJSONString;

Var
  S: String;

begin
  if (jsoCheckEmptyDateTime in ActiveOptions) and (DateTime=0) then
    S:=''
  else if (ActiveDateTimeFormat<>'') then
    S:=FormatDateTime(ActiveDateTimeFormat,DateTime)
  else if (jsoLegacyDateTime in ActiveOptions) then
    begin
    if (aKind=dtkDate) or ((aKind<>dtkTime) and (Frac(DateTime)=0)) then
      S:=DateToStr(DateTime)
    else if (aKind=dtkTime) or (Trunc(DateTime)=0) then
      S:=TimeToStr(DateTime)
    else
      S:=DateTimeToStr(DateTime);
    end
  else
    case aKind of
      dtkDate : S:=FormatDateTime(RFC3339DateFormat,DateTime);
      dtkTime : S:=FormatDateTime(RFC3339TimeFormat,DateTime);
    else
      S:=FormatDateTime(RFC3339DateTimeFormat,DateTime);
    end;
  Result:=TJSONString.Create(S);
end;


function TJSONStreamer.StreamEnumValue(aTypeInfo: PTypeInfo; aValue: Integer): TJSONData;

begin
  if jsoEnumeratedAsInteger in ActiveOptions then
    Result:=TJSONIntegerNumber.Create(aValue)
  else
    Result:=TJSONString.Create(GetEnumName(aTypeInfo,aValue));
end;


function TJSONStreamer.StreamSetElements(aTypeInfo: PTypeInfo; const aElements: TBytes): TJSONData;

Var
  I : Integer;
  lCompType : PTypeInfo;
  lStr : TJSONStringType;
  lArray : TJSONArray;

begin
  lCompType:=GetTypeData(aTypeInfo)^.CompType;
  if jsoSetAsString in ActiveOptions then
    begin
    lStr:='';
    For I:=0 to Length(aElements)-1 do
      begin
      if I>0 then
        lStr:=lStr+',';
      lStr:=lStr+SetElementName(lCompType,aElements[I]);
      end;
    if jsoSetBrackets in ActiveOptions then
      lStr:='['+lStr+']';
    Result:=TJSONString.Create(lStr);
    end
  else
    begin
    lArray:=TJSONArray.Create;
    Result:=lArray;
    For I:=0 to Length(aElements)-1 do
      if jsoSetEnumeratedAsInteger in ActiveOptions then
        lArray.Add(Integer(aElements[I]))
      else
        lArray.Add(SetElementName(lCompType,aElements[I]));
    end;
end;


function TJSONStreamer.StreamFloatValue(aTypeInfo: PTypeInfo; aValue: Extended): TJSONData;

Var
  lKind : TJSONDateTimeKind;

begin
  lKind:=DateTimeKind(aTypeInfo);
  if (lKind<>dtkNone) and (jsoDateTimeAsString in ActiveOptions) then
    Result:=FormatDateProp(aValue,lKind)
  else
    Result:=TJSONFloatNumber.Create(aValue);
end;


function TJSONStreamer.StreamDynArray(aArray: Pointer; aTypeInfo: PTypeInfo): TJSONArray;

Var
  I : Integer;
  lTD : PTypeData;
  lElType : PTypeInfo;

begin
  lTD:=GetTypeData(aTypeInfo);
  lElType:=lTD^.ElType2;
  Result:=TJSONArray.Create;
  try
    For I:=0 to DynArraySize(aArray)-1 do
      Result.Add(StreamElement(PByte(aArray)+I*lTD^.elSize,lElType));
  except
    FreeAndNil(Result);
    Raise;
  end;
end;


function TJSONStreamer.StreamElement(aElement: Pointer; aTypeInfo: PTypeInfo): TJSONData;

Var
  lTD : PTypeData;
  lValue : Int64;
  lStr : TJSONStringType;

begin
  Result:=Nil;
  lTD:=GetTypeData(aTypeInfo);
  Case aTypeInfo^.Kind of
    tkInteger:
      begin
      lValue:=ReadOrdinal(aElement,lTD^.OrdType);
      if (lValue>=Low(Integer)) and (lValue<=High(Integer)) then
        Result:=TJSONIntegerNumber.Create(lValue)
      else
        Result:=TJSONInt64Number.Create(lValue);
      end;
    tkEnumeration:
      Result:=StreamEnumValue(aTypeInfo,ReadOrdinal(aElement,lTD^.OrdType));
    tkBool:
      Result:=TJSONBoolean.Create(ReadOrdinal(aElement,lTD^.OrdType)<>0);
    tkChar:
      Result:=TJSONString.Create(PAnsiChar(aElement)^);
    tkWChar,
    tkUChar:
      Result:=TJSONString.Create(UnicodeString(PWideChar(aElement)^));
    tkInt64:
      Result:=TJSONInt64Number.Create(PInt64(aElement)^);
    tkQWord:
      Result:=TJSONQWordNumber.Create(PQWord(aElement)^);
    tkFloat:
      Result:=StreamFloatValue(aTypeInfo,ReadFloat(aElement,lTD^.FloatType));
    tkSet:
      Result:=StreamSetElements(aTypeInfo,SetToArray(aTypeInfo,aElement));
    tkSString:
      Result:=TJSONString.Create(PShortString(aElement)^);
    tkLString,
    tkAString:
      begin
      lStr:=PRawByteString(aElement)^;
      Result:=TJSONString.Create(lStr);
      end;
    tkUString:
      Result:=TJSONString.Create(PUnicodeString(aElement)^);
    tkWString:
      Result:=TJSONString.Create(UnicodeString(PWideString(aElement)^));
    tkVariant:
      Result:=StreamVariant(PVariant(aElement)^);
    tkClass:
      Result:=StreamClassProperty(TObject(PPointer(aElement)^));
    tkDynArray:
      Result:=StreamDynArray(PPointer(aElement)^,aTypeInfo);
  else
    Error(SErrUnsupportedArrayElementType,[aTypeInfo^.Name,GetEnumName(TypeInfo(TTypeKind),Ord(aTypeInfo^.Kind))]);
  end;
end;


function TJSONStreamer.ExportPropertyName(const aName: TJSONStringType): TJSONStringType;

begin
  Result:=aName;
  if (jsoStripUnderscorePrefix in Options) and (Length(Result)>1) and (Result[1]='_') then
    Delete(Result,1,1);
  if jsoLowerPropertyNames in Options then
    Result:=LowerCase(Result);
end;

initialization
  GJSONMapping:=TJSONMapping.Create;
  GJSONMapping.RegisterListClass(TObjectList,TJSONObjectListManipulator.Create);
  GJSONMapping.RegisterListClass(TFPObjectList,TJSONFPObjectListManipulator.Create);
  GSharedMaps:=TJSONMapping.Create;
finalization
  FreeAndNil(GSharedMaps);
  FreeAndNil(GJSONMapping);
end.

