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

  TJSONFiler = Class(TComponent)
  Protected
    Procedure Error(Const Msg : String);
    Procedure Error(Const FMT : String;  Args : Array of const);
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
  protected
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
    Property DateTimeFormat : String Read FDateTimeFormat Write FDateTimeFormat;
    // Options to use when streaming
    Property Options : TJSONStreamOptions Read FOptions Write FOptions;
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
  TJSONDestreamOption = (jdoCaseInsensitive,
                         jdoIgnorePropertyErrors,
                         jdoIgnoreNulls,
                         jdoNullClearsProperty,      // Null clears the property: frees owned objects, empties dynamic arrays.
                         jdoErrorOnUnknownProperty,  // Raise an error for JSON members without a matching property.
                         jdoStripUnderscorePrefix,   // Property _Name also matches JSON member Name.
                         jdoFreeReplacedObjects      // Free the objects in a dynamic array that is replaced or cleared.
                         );
  TJSONDestreamOptions = set of TJSONDestreamOption;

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
  protected
    // Try to parse a date.
    Function ExtractDateTime(const S : String): TDateTime;
    Function ExtractDateTime(const S : String; aKind : TJSONDateTimeKind): TDateTime;
    function GetObject(AInstance : TObject; const APropName: TJSONStringType; D: TJSONObject; PropInfo: PPropInfo): TObject;
    // Instance of aClass for aData via OnGetObject, else a TComponent owned by aInstance; Nil if neither applies.
    function CreateObject(aInstance : TObject; aPropInfo : PPropInfo; aClass : TClass; const aName : TJSONStringType; aData : TJSONObject) : TObject; virtual;
    function JSONToEnumValue(aTypeInfo : PTypeInfo; aData : TJSONData; const aName : String) : Integer;
    function JSONToSetElements(aTypeInfo : PTypeInfo; aData : TJSONArray; const aName : String) : TBytes;
    procedure FreeArrayObjects(aArray : Pointer; aTypeInfo : PTypeInfo);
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
    // Convert JSON array or { "Objects": [] } to a TObjectList. Elements are created with OnGetObject.
    Procedure JSONToObjectList(Const JSON : TJSONData; aList : TObjectList; aPropInfo : PPropInfo = Nil);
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
    Property DateTimeFormat : String Read FDateTimeFormat Write FDateTimeFormat;
    // Options covering the behaviour
    Property Options : TJSONDestreamOptions Read FOptions Write FOptions;
  end;

  EJSONRTTI = Class(Exception);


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

begin
  D:=ObjectFromString(JSON);

  if not Assigned(D) then
    Exit;

  try
    If D.JSONType=jtObject then
      JSONToObject(D as TJSONObject,AObject)
    else if D.JSONType=jtArray then
      begin
      If AObject is TStrings then
        JSONToStrings(D,AObject as TSTrings)
      else if AObject is TCollection then
        JSONTOCollection(D,AObject as TCollection)
      else if AObject is TObjectList then
        JSONToObjectList(D,TObjectList(AObject))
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

begin
  O:=GetObjectProp(AObject,PropInfo);
  If O is TStrings then
    JSONToStrings(PropData,O as TStrings)
  else if (O is TCollection) then
    JSONToCollection(PropData,O as TCollection)
  else if (O is TObjectList) then
    JSONToObjectList(PropData,TObjectList(O),PropInfo)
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
    Include(Foptions,jdoCaseInsensitive)
  else
    Exclude(Foptions,jdoCaseInsensitive);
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
  FMT:=DateTimeFormat;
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
    else if (jdoNullClearsProperty in Options) then
      DoClearProperty(aObject,PropInfo)
    else if not (jdoIgnoreNulls in Options) then
      DoRestoreProperty(AObject,PropInfo,PropData)

  except
    On E : Exception do
      If Assigned(FOnPropError) then
        begin
        B:=False;
        FOnPropError(Self,AObject,PropInfo,PropData,E,B);
        If Not B then
          Raise;
        end
      else if Not (jdoIgnorePropertyErrors in Options) then
        Raise;
  end;
end;

procedure TJSONDeStreamer.DoClearProperty(AObject : TObject;PropInfo : PPropInfo);

Var
  PI : PPropInfo;
  TI : PTypeInfo;
  lObj : TObject;

begin
  PI:=PropInfo;
  TI:=PropInfo^.PropType;
  case TI^.Kind of
    tkUnknown :
      Error(SErrUnknownPropertyKind,[PI^.Name]);
    tkDynArray:
      begin
      if jdoFreeReplacedObjects in Options then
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
      if lObj is TStrings then
        TStrings(lObj).Clear
      else if lObj is TCollection then
        TCollection(lObj).Clear
      else if lObj is TObjectList then
        TObjectList(lObj).Clear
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
        if jdoFreeReplacedObjects in Options then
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
  J := JSON.IndexOfName(lName,(jdoCaseInsensitive in Options));
  if (J<0) and (jdoStripUnderscorePrefix in Options) and (Length(lName)>1) and (lName[1]='_') then
    J := JSON.IndexOfName(Copy(lName,2,Length(lName)-1),(jdoCaseInsensitive in Options));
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
  I,J : Integer;
  PIL : TPropInfoList;
  JD: TJSONData;
  lCheckUnknown : Boolean;
  lMatched : Array of Boolean;

begin
  DoBeforeReadObject(JSON, AObject);
  If (AObject is TStrings) then
    JSONToStrings(JSON,AObject as TStrings)
  else If (AObject is TCollection) then
    JSONToCollection(JSON, AObject as TCollection)
  else If (AObject is TObjectList) then
    JSONToObjectList(JSON, TObjectList(AObject))
  else
    begin
    lCheckUnknown:=Assigned(FOnUnknownProperty) or (jdoErrorOnUnknownProperty in Options);
    lMatched:=[];
    if lCheckUnknown then
      SetLength(lMatched,JSON.Count);
    Pil:=TPropInfoList.Create(AObject,tkProperties);
    try
      For I:=0 to PIL.Count-1 do
        begin
        JD:=DoMapProperty(AObject, Pil.Items[i], JSON);
        If Assigned(JD) then
          begin
          if lCheckUnknown then
            begin
            J:=JSON.IndexOf(JD);
            if J>=0 then
              lMatched[J]:=True;
            end;
          RestoreProperty(AObject,PIL.Items[i],JD);
          end;
        end;
    finally
      FreeAndNil(PIL);
    end;
    if lCheckUnknown then
      For J:=0 to JSON.Count-1 do
        if not lMatched[J] then
          DoUnknownProperty(AObject,JSON.Names[J],JSON.Items[J]);
    end;
  DoAfterReadObject(JSON, AObject);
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
  if not lHandled and (jdoErrorOnUnknownProperty in Options) then
    Error(SErrUnknownProperty,[aObject.ClassName,aName]);
end;


procedure TJSONDeStreamer.JSONToObjectList(const JSON: TJSONData; aList: TObjectList; aPropInfo: PPropInfo);

Var
  I : Integer;
  lArray : TJSONArray;
  lObj : TObject;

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
  aList.Clear;
  For I:=0 to lArray.Count-1 do
    begin
    if lArray.Types[I]<>jtObject then
      Error(SErrUnsupportedObjectListItemType,[I,JSONTypeName(lArray.Types[I])]);
    lObj:=CreateObject(aList,aPropInfo,Nil,'',lArray.Objects[I]);
    if lObj=Nil then
      Error(SErrCannotCreateObject,[aList.ClassName]);
    aList.Add(lObj);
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

function TJSONStreamer.ObjectToJSON(Const AObject: TObject): TJSONObject;

Var
  PIL : TPropInfoList;
  PD : TJSONData;
  I : Integer;

begin
  Result:=Nil;
  If (AObject=Nil) then
    Exit;
  Result:=TJSONObject.Create;
  try
    If Assigned(FBeforeStreamObject) then
      FBeforeStreamObject(Self,AObject,Result);
    If AObject is TStrings then
      Result.Add('Strings',StreamTStrings(Tstrings(AObject)))
    else If AObject is TCollection then
      Result.Add('Items',StreamCollection(TCollection(AObject)))
    else If AObject is TObjectList then
      Result.Add('Objects',StreamObjectList(TObjectList(AObject)))
    else if (jsoStreamTlist in Options) and (AObject is TList) then
      Result.Add('Objects', StreamTList(TList(AObject)))
    else
      begin
      PIL:=TPropInfoList.Create(AObject,tkProperties);
      try
        For I:=0 to PIL.Count-1 do
          begin
          PD:=StreamProperty(AObject,PIL.Items[i]);
          If (PD<>Nil) then
            Result.Add(ExportPropertyName(PIL.Items[I]^.Name),PD);
          end;
      finally
        FReeAndNil(Pil);
      end;
      If (jsoStreamChildren in Options) and (AObject is TComponent) then
        Result.Add(ChildProperty,StreamChildren(TComponent(AObject)));
      If Assigned(FAfterStreamObject) then
        FAfterStreamObject(Self,AObject,Result);
      end;
  except
    FreeAndNil(Result);
    Raise;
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
      if jsoDateTimeAsString in Options then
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
    if (jsoUseFormatString in Options) then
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
    if (jsoUseFormatString in Options) then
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
    if (jsoUseFormatString in Options) then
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
    if (jsoUseFormatString in Options) then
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
  If jsoTStringsAsArray in Options then
    Result:=StreamTStringsArray(AStrings)
  else If jsoTStringsAsObject in Options then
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

function TJSONStreamer.StreamClassProperty(const AObject: TObject): TJSONData;


begin
  Result:=Nil;
  If (AObject=Nil) then
    Result:=TJSONNull.Create()
  else if (AObject is TComponent) then
    begin
    if (csSubComponent in TComponent(AObject).ComponentStyle) or (jsoComponentsInline in Options) then
      Result:=ObjectToJSON(AObject)
    else
      Result:=TJSONString.Create(TComponent(AObject).Name);
    end
  else if (AObject is TStrings) then
    Result:=StreamTStrings(TStrings(AObject))
  else if (AObject is TCollection) then
    Result:=StreamCollection(TCollection(Aobject))
  else If AObject is TObjectList then
    Result:=StreamObjectList(TObjectList(AObject))
  else // Normally, this is only TPersistent.
    Result:=ObjectToJSON(AObject);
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
  if (jsoCheckEmptyDateTime in Options) and (DateTime=0) then
    S:=''
  else if (DateTimeFormat<>'') then
    S:=FormatDateTime(DateTimeFormat,DateTime)
  else if (jsoLegacyDateTime in options) then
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
  if jsoEnumeratedAsInteger in Options then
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
  if jsoSetAsString in Options then
    begin
    lStr:='';
    For I:=0 to Length(aElements)-1 do
      begin
      if I>0 then
        lStr:=lStr+',';
      lStr:=lStr+SetElementName(lCompType,aElements[I]);
      end;
    if jsoSetBrackets in Options then
      lStr:='['+lStr+']';
    Result:=TJSONString.Create(lStr);
    end
  else
    begin
    lArray:=TJSONArray.Create;
    Result:=lArray;
    For I:=0 to Length(aElements)-1 do
      if jsoSetEnumeratedAsInteger in Options then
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
  if (lKind<>dtkNone) and (jsoDateTimeAsString in Options) then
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

end.

