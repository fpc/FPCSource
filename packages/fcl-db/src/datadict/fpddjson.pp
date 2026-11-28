{
    Data dictionary JSON persistence.
    Copyright (c) 2026 by Michael Van Canneyt, member of the Free Pascal development team.
    See the file COPYING.FPC, included in this distribution, for details about the copyright.
 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddjson;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

// Loading from a string, stream or file calls GetJSON: the program must use a JSON parser unit such as jsonparser.

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, FpJson.Data, Data.Dict.Base;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, fpjson, fpdatadict;
{$ENDIF FPC_DOTTEDUNITS}

Type
  EDDJSON = Class(EDataDict);

  { TFPDDJSONStreamer }

  TFPDDJSONStreamer = Class(TObject)
  private
    FFormatOptions: TFormatOptions;
    procedure GetChildCollections(AObject : TObject; ANames : TStrings);
    procedure SetProperty(AObject : TObject; const AName : String; AValue : TJSONData);
  Public
    Constructor Create;
    // Write the published properties and child collections of AObject to AJSON
    Procedure ObjectToJSON(AObject : TObject; AJSON : TJSONObject); virtual;
    // Read the published properties and child collections of AObject from AJSON
    Procedure JSONToObject(AJSON : TJSONObject; AObject : TObject); virtual;
    // Array with one object per collection item
    Function CollectionToJSON(ACollection : TCollection) : TJSONArray;
    // Replace the items of ACollection with the objects in AArray
    Procedure JSONToCollection(AArray : TJSONArray; ACollection : TCollection);
    // JSON object with the complete dictionary; the caller frees it
    Function DictionaryToJSON(ADictionary : TFPDataDictionary) : TJSONObject;
    // Clear ADictionary and fill it from AJSON
    Procedure JSONToDictionary(AJSON : TJSONObject; ADictionary : TFPDataDictionary);
    // Dictionary as JSON text
    Function DictionaryToString(ADictionary : TFPDataDictionary) : String;
    // Clear ADictionary and fill it from JSON text
    Procedure StringToDictionary(const AJSON : String; ADictionary : TFPDataDictionary);
    // Write the dictionary as JSON to AStream
    Procedure SaveToStream(ADictionary : TFPDataDictionary; AStream : TStream);
    // Clear ADictionary and read it from JSON in AStream
    Procedure LoadFromStream(ADictionary : TFPDataDictionary; AStream : TStream);
    // Write the dictionary as JSON to a file
    Procedure SaveToFile(ADictionary : TFPDataDictionary; const AFileName : String);
    // Clear ADictionary and read it from a JSON file
    Procedure LoadFromFile(ADictionary : TFPDataDictionary; const AFileName : String);
    // Layout of the JSON text
    Property FormatOptions : TFormatOptions Read FFormatOptions Write FFormatOptions;
  end;

Const
  // Version of the JSON layout written by TFPDDJSONStreamer
  DDJSONFormatVersion = 1;

// Write ADictionary as JSON to a file
Procedure SaveDataDictionaryToJSONFile(ADictionary : TFPDataDictionary; const AFileName : String);
// Clear ADictionary and read it from a JSON file
Procedure LoadDataDictionaryFromJSONFile(ADictionary : TFPDataDictionary; const AFileName : String);

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.TypInfo;
{$ELSE FPC_DOTTEDUNITS}
uses typinfo;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrNotAJSONObject = 'JSON data dictionary: the data is not a JSON object';
  SErrUnsupportedVersion = 'JSON data dictionary: unsupported format version %d';

Const
  KeyFormatVersion = 'FormatVersion';
  KeySchemaName = 'SchemaName';

{ TFPDDJSONStreamer }

constructor TFPDDJSONStreamer.Create;

begin
  FFormatOptions:=DefaultFormat;
end;


procedure TFPDDJSONStreamer.GetChildCollections(AObject: TObject; ANames: TStrings);

begin
  ANames.Clear;
  if AObject is TDDTableDef then
    With TDDTableDef(AObject) do
      begin
      ANames.AddObject('Fields',Fields);
      ANames.AddObject('Indexes',Indexes);
      ANames.AddObject('ForeignKeys',ForeignKeys);
      ANames.AddObject('CheckConstraints',CheckConstraints);
      ANames.AddObject('UniqueConstraints',UniqueConstraints);
      end
  else if AObject is TDDViewDef then
    ANames.AddObject('Fields',TDDViewDef(AObject).Fields)
  else if AObject is TDDProcedureDef then
    ANames.AddObject('Params',TDDProcedureDef(AObject).Params)
  else if AObject is TDDUserTypeDef then
    ANames.AddObject('Fields',TDDUserTypeDef(AObject).Fields)
  else if AObject is TFPDataDictionary then
    With TFPDataDictionary(AObject) do
      begin
      ANames.AddObject('Schemas',Schemas);
      ANames.AddObject('Domains',Domains);
      ANames.AddObject('UserTypes',UserTypes);
      ANames.AddObject('Sequences',Sequences);
      ANames.AddObject('Exceptions',Exceptions);
      ANames.AddObject('Tables',Tables);
      ANames.AddObject('Views',Views);
      ANames.AddObject('Procedures',Procedures);
      ANames.AddObject('Triggers',Triggers);
      ANames.AddObject('Roles',Roles);
      ANames.AddObject('Grants',Grants);
      end;
end;


procedure TFPDDJSONStreamer.ObjectToJSON(AObject: TObject; AJSON: TJSONObject);

Var
  lList : PPropList;
  lCount,I,J : Integer;
  lInfo : PPropInfo;
  lObj : TObject;
  lArr : TJSONArray;
  lNames,lElems : TStringList;
  S : String;

begin
  lCount:=GetPropList(AObject,lList);
  try
    For I:=0 to lCount-1 do
      begin
      lInfo:=lList^[I];
      case lInfo^.PropType^.Kind of
        tkAString,tkSString,tkLString,tkUString,tkWString :
          begin
          S:=GetStrProp(AObject,lInfo);
          if S<>'' then
            AJSON.Add(lInfo^.Name,S);
          end;
        tkInteger :
          AJSON.Add(lInfo^.Name,GetOrdProp(AObject,lInfo));
        tkInt64 :
          AJSON.Add(lInfo^.Name,GetInt64Prop(AObject,lInfo));
        tkQWord :
          AJSON.Add(lInfo^.Name,QWord(GetInt64Prop(AObject,lInfo)));
        tkBool :
          AJSON.Add(lInfo^.Name,GetOrdProp(AObject,lInfo)<>0);
        tkEnumeration :
          AJSON.Add(lInfo^.Name,GetEnumProp(AObject,lInfo));
        tkFloat :
          AJSON.Add(lInfo^.Name,TJSONFloat(GetFloatProp(AObject,lInfo)));
        tkSet :
          begin
          lArr:=TJSONArray.Create;
          AJSON.Add(lInfo^.Name,lArr);
          lElems:=TStringList.Create;
          try
            lElems.CommaText:=GetSetProp(AObject,lInfo,False);
            For J:=0 to lElems.Count-1 do
              lArr.Add(lElems[J]);
          finally
            lElems.Free;
          end;
          end;
        tkClass :
          begin
          lObj:=GetObjectProp(AObject,lInfo);
          if lObj is TStrings then
            begin
            lArr:=TJSONArray.Create;
            AJSON.Add(lInfo^.Name,lArr);
            For J:=0 to TStrings(lObj).Count-1 do
              lArr.Add(TStrings(lObj)[J]);
            end
          else if lObj is TCollection then
            AJSON.Add(lInfo^.Name,CollectionToJSON(TCollection(lObj)));
          end;
      else
        ;
      end;
      end;
  finally
    if lCount>0 then
      FreeMem(lList);
  end;
  lNames:=TStringList.Create;
  try
    GetChildCollections(AObject,lNames);
    For I:=0 to lNames.Count-1 do
      if TCollection(lNames.Objects[I]).Count>0 then
        AJSON.Add(lNames[I],CollectionToJSON(TCollection(lNames.Objects[I])));
  finally
    lNames.Free;
  end;
end;


procedure TFPDDJSONStreamer.SetProperty(AObject: TObject; const AName: String; AValue: TJSONData);

Var
  lInfo : PPropInfo;
  lObj : TObject;
  S : String;
  J : Integer;

begin
  lInfo:=GetPropInfo(AObject,AName);
  if (lInfo=Nil) or (lInfo^.SetProc=Nil) and (lInfo^.PropType^.Kind<>tkClass) then
    Exit;
  case lInfo^.PropType^.Kind of
    tkAString,tkSString,tkLString,tkUString,tkWString :
      SetStrProp(AObject,lInfo,AValue.AsString);
    tkInteger :
      SetOrdProp(AObject,lInfo,AValue.AsInteger);
    tkInt64 :
      SetInt64Prop(AObject,lInfo,AValue.AsInt64);
    tkQWord :
      SetInt64Prop(AObject,lInfo,Int64(AValue.AsQWord));
    tkBool :
      SetOrdProp(AObject,lInfo,Ord(AValue.AsBoolean));
    tkEnumeration :
      SetEnumProp(AObject,lInfo,AValue.AsString);
    tkFloat :
      SetFloatProp(AObject,lInfo,AValue.AsFloat);
    tkSet :
      if AValue is TJSONArray then
        begin
        S:='';
        For J:=0 to AValue.Count-1 do
          begin
          if S<>'' then
            S:=S+',';
          S:=S+AValue.Items[J].AsString;
          end;
        SetSetProp(AObject,lInfo,S);
        end
      else
        SetSetProp(AObject,lInfo,AValue.AsString);
    tkClass :
      begin
      lObj:=GetObjectProp(AObject,lInfo);
      if (lObj is TStrings) and (AValue is TJSONArray) then
        begin
        TStrings(lObj).Clear;
        For J:=0 to AValue.Count-1 do
          TStrings(lObj).Add(AValue.Items[J].AsString);
        end
      else if (lObj is TCollection) and (AValue is TJSONArray) then
        JSONToCollection(TJSONArray(AValue),TCollection(lObj));
      end;
  else
    ;
  end;
end;


procedure TFPDDJSONStreamer.JSONToObject(AJSON: TJSONObject; AObject: TObject);

Var
  I,J : Integer;
  lNames : TStringList;
  lName : String;
  lData : TJSONData;

begin
  lNames:=TStringList.Create;
  try
    GetChildCollections(AObject,lNames);
    if AJSON.Find(KeySchemaName,lData) then
      SetProperty(AObject,KeySchemaName,lData);
    For I:=0 to AJSON.Count-1 do
      begin
      lName:=AJSON.Names[I];
      if (lName=KeySchemaName) or (lNames.IndexOf(lName)<>-1) then
        Continue;
      SetProperty(AObject,lName,AJSON.Items[I]);
      end;
    For J:=0 to lNames.Count-1 do
      if AJSON.Find(lNames[J],lData) and (lData is TJSONArray) then
        JSONToCollection(TJSONArray(lData),TCollection(lNames.Objects[J]))
      else
        TCollection(lNames.Objects[J]).Clear;
  finally
    lNames.Free;
  end;
end;


function TFPDDJSONStreamer.CollectionToJSON(ACollection: TCollection): TJSONArray;

Var
  I : Integer;
  lObj : TJSONObject;

begin
  Result:=TJSONArray.Create;
  try
    For I:=0 to ACollection.Count-1 do
      begin
      lObj:=TJSONObject.Create;
      Result.Add(lObj);
      ObjectToJSON(ACollection.Items[I],lObj);
      end;
  except
    Result.Free;
    Raise;
  end;
end;


procedure TFPDDJSONStreamer.JSONToCollection(AArray: TJSONArray; ACollection: TCollection);

Var
  I : Integer;

begin
  ACollection.BeginUpdate;
  try
    ACollection.Clear;
    For I:=0 to AArray.Count-1 do
      if AArray.Items[I] is TJSONObject then
        JSONToObject(TJSONObject(AArray.Items[I]),ACollection.Add);
  finally
    ACollection.EndUpdate;
  end;
end;


function TFPDDJSONStreamer.DictionaryToJSON(ADictionary: TFPDataDictionary): TJSONObject;

begin
  Result:=TJSONObject.Create;
  try
    Result.Add(KeyFormatVersion,DDJSONFormatVersion);
    ObjectToJSON(ADictionary,Result);
  except
    Result.Free;
    Raise;
  end;
end;


procedure TFPDDJSONStreamer.JSONToDictionary(AJSON: TJSONObject; ADictionary: TFPDataDictionary);

Var
  lVersion : Integer;

begin
  lVersion:=AJSON.Get(KeyFormatVersion,DDJSONFormatVersion);
  if lVersion>DDJSONFormatVersion then
    Raise EDDJSON.CreateFmt(SErrUnsupportedVersion,[lVersion]);
  ADictionary.Clear;
  JSONToObject(AJSON,ADictionary);
end;


function TFPDDJSONStreamer.DictionaryToString(ADictionary: TFPDataDictionary): String;

Var
  lJSON : TJSONObject;

begin
  lJSON:=DictionaryToJSON(ADictionary);
  try
    Result:=lJSON.FormatJSON(FFormatOptions);
  finally
    lJSON.Free;
  end;
end;


procedure TFPDDJSONStreamer.StringToDictionary(const AJSON: String; ADictionary: TFPDataDictionary);

Var
  lData : TJSONData;

begin
  lData:=GetJSON(AJSON,True);
  try
    if not (lData is TJSONObject) then
      Raise EDDJSON.Create(SErrNotAJSONObject);
    JSONToDictionary(TJSONObject(lData),ADictionary);
  finally
    lData.Free;
  end;
end;


procedure TFPDDJSONStreamer.SaveToStream(ADictionary: TFPDataDictionary; AStream: TStream);

Var
  S : String;

begin
  S:=DictionaryToString(ADictionary);
  if S<>'' then
    AStream.WriteBuffer(S[1],Length(S));
end;


procedure TFPDDJSONStreamer.LoadFromStream(ADictionary: TFPDataDictionary; AStream: TStream);

Var
  lData : TJSONData;

begin
  lData:=GetJSON(AStream,True);
  try
    if not (lData is TJSONObject) then
      Raise EDDJSON.Create(SErrNotAJSONObject);
    JSONToDictionary(TJSONObject(lData),ADictionary);
  finally
    lData.Free;
  end;
end;


procedure TFPDDJSONStreamer.SaveToFile(ADictionary: TFPDataDictionary; const AFileName: String);

Var
  F : TFileStream;

begin
  F:=TFileStream.Create(AFileName,fmCreate);
  try
    SaveToStream(ADictionary,F);
  finally
    F.Free;
  end;
end;


procedure TFPDDJSONStreamer.LoadFromFile(ADictionary: TFPDataDictionary; const AFileName: String);

Var
  F : TFileStream;

begin
  F:=TFileStream.Create(AFileName,fmOpenRead or fmShareDenyWrite);
  try
    LoadFromStream(ADictionary,F);
  finally
    F.Free;
  end;
end;


Procedure SaveDataDictionaryToJSONFile(ADictionary : TFPDataDictionary; const AFileName : String);

Var
  lStreamer : TFPDDJSONStreamer;

begin
  lStreamer:=TFPDDJSONStreamer.Create;
  try
    lStreamer.SaveToFile(ADictionary,AFileName);
  finally
    lStreamer.Free;
  end;
end;


Procedure LoadDataDictionaryFromJSONFile(ADictionary : TFPDataDictionary; const AFileName : String);

Var
  lStreamer : TFPDDJSONStreamer;

begin
  lStreamer:=TFPDDJSONStreamer.Create;
  try
    lStreamer.LoadFromFile(ADictionary,AFileName);
  finally
    lStreamer.Free;
  end;
end;

end.
