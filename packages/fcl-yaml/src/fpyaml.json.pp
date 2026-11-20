{
    This file is part of the Free Component Library
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    YAML to JSON converter

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit fpyaml.json;

{$mode ObjFPC}{$H+}

interface

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.SysUtils, System.Math, FpJson.Data,
{$ELSE}
  SysUtils, Math, fpjson,
{$ENDIF}
  fpyaml.data, fpyaml.types;

// Convert YAML data to JSON. Scalars are converted according to their tag (YAML core schema).
// A mapping key that is not a scalar, or a null key, is an error, unless yjoNullKeys is passed: the key is then "null".
type
  TYAMLJSONOption = (yjoNullKeys);
  TYAMLJSONOptions = set of TYAMLJSONOption;

function YamlToJSON(aYaml : TYAMLData) : TJSONData;
function YamlToJSON(aYaml : TYAMLData; aOptions : TYAMLJSONOptions) : TJSONData;
// Convert JSON data to YAML data.
function JSONToYAML(aJSON : TJSONData) : TYAMLData;

implementation

uses fpyaml.strings;

function YAMLValueToJSONValue(aYaml : TYAMLData; aOptions : TYAMLJSONOptions) : TJSONData; forward;

Function YAMLScalarToJSON(aYAML : TYAMLScalar) : TJSONData;

var
  TT : TYAMLTagType;
  I : Int64;
  D : Double;

begin
  TT:=TYAMLTagType.FromString(aYAML.Tag);
  case TT of
    yttNull :
      Result:=TJSONNull.Create;
    yttInteger :
      if TryYAMLStrToInt64(aYAML.CoreValue,I) then
        begin
        if (I>High(Integer)) or (I<Low(Integer)) then
          Result:=TJSONInt64Number.Create(I)
        else
          Result:=TJSONIntegerNumber.Create(I);
        end
      else if TryYAMLStrToFloat(aYAML.CoreValue,D) then
        // Too big for an integer
        Result:=TJSONFloatNumber.Create(D)
      else
        Result:=TJSONInt64Number.Create(aYAML.AsInt64);
    yttFloat :
      begin
      D:=aYAML.AsDouble;
      if IsNan(D) or IsInfinite(D) then
        Raise EConvertError.CreateFmt(SErrJSONNoSpecialFloat,[aYAML.Value]);
      Result:=TJSONFloatNumber.Create(D);
      end;
    yttBoolean :
      Result:=TJSONBoolean.Create(aYAML.AsBoolean);
  else
    Result:=TJSONString.Create(aYAML.AsString);
  end;
end;

Function YAMLMappingToJSONObject(aYAML : TYAMLMapping; aOptions : TYAMLJSONOptions) : TJSONObject;

var
  I : Integer;
  lKey : String;

begin
  Result:=TJSONObject.Create;
  try
    For I:=0 to aYAML.Count-1 do
      if not aYAML.IsMergeKey[I] then // The << pair itself is not data, the merged pairs are.
      begin
      if Not (aYAML.Key[i] is TYAMLScalar) then
        Raise EConvertError.Create(SErrOnlyScalarKeys);
      if (TYAMLSCalar(aYAML.Key[i]).Tag=yttNull.ToString) then
        begin
        if not (yjoNullKeys in aOptions) then
          Raise EConvertError.Create(SErrOnlyScalarKeys);
        lKey:='null'
        end
      else
        lKey:=TYAMLScalar(aYAML.Key[i]).Value;
      if Result.IndexOfName(lKey)>=0 then
        Raise EConvertError.CreateFmt(SErrJSONDuplicateKey,[lKey]);
      Result.Add(lKey,YAMLValueToJSONValue(aYAML[I],aOptions));
      end;
  except
    Result.Free;
    Raise;
  end;
end;

Function YAMLSequenceToJSONArray(aYAML : TYAMLSequence; aOptions : TYAMLJSONOptions) : TJSONArray;

var
  I : Integer;

begin
  Result:=TJSONArray.Create;
  try
    For I:=0 to aYAML.Count-1 do
      Result.Add(YAMLValueToJSONValue(aYAML[I],aOptions));
  except
    Result.Free;
    Raise;
  end;
end;


function YAMLValueToJSONValue(aYaml : TYAMLData; aOptions : TYAMLJSONOptions) : TJSONData;

begin
  if aYAML is TYAMLMapping then
    Result:=YAMLMappingToJSONObject(TYAMLMapping(aYAML),aOptions)
  else if aYAML is TYAMLSequence then
    Result:=YAMLSequenceToJSONArray(TYAMLSequence(aYAML),aOptions)
  else if (aYAML is TYAMLScalar) then
    Result:=YAMLScalarToJSON(TYAMLScalar(aYAML))
  else
    begin
    if assigned(aYAML) then
      Raise EConvertError.CreateFmt(SErrUnknownYAMLtype,[aYAML.ClassName])
    else
      Raise EConvertError.CreateFmt(SErrUnknownYAMLtype,['<NIL>']);
    end;
end;

function JSONToYAML(aJSON : TJSONData) : TYAMLData;

var
  I : Integer;
  S : TYAMLString;

begin
  Result:=Nil;
  Case aJSON.JSONType of
    jtNull :
      begin
      Result:=TYAMLScalar.Create(yskPlain);
      TYAMLScalar(Result).Value:='null';
      end;
    jtBoolean :
      Result:=TYAMLScalar.Create(aJSON.AsBoolean);
    jtString :
      Result:=TYAMLScalar.Create(aJSON.AsString);
    jtNumber :
      Case TJSONNumber(aJSON).NumberType of
        ntInteger : Result:=TYAMLScalar.Create(aJSON.AsInteger);
        ntInt64 : Result:=TYAMLScalar.Create(aJSON.AsInt64);
        ntQWord : Result:=TYAMLScalar.Create(IntToStr(aJSON.AsQWord),yttInteger);
      else
        S:=FloatToStr(aJSON.AsFloat,YAMLFormatSettings);
        if YAMLCoreScalarType(S)<>yttFloat then
          S:=S+'.0';
        Result:=TYAMLScalar.Create(S,yttFloat);
      end;
    jtArray :
      begin
      Result:=TYAMLSequence.Create;
      try
        For I:=0 to aJSON.Count-1 do
          TYAMLSequence(Result).Add(JSONToYAML(aJSON.Items[i]));
      except
        Result.Free;
        Raise;
      end;
      end;
    jtObject :
      begin
      Result:=TYAMLMapping.Create;
      try
        For I:=0 to aJSON.Count-1 do
          TYAMLMapping(Result).Add(TJSONObject(aJSON).Names[i],JSONToYAML(aJSON.Items[i]));
      except
        Result.Free;
        Raise;
      end;
      end;
  else
    Raise EConvertError.CreateFmt(SErrUnknownYAMLtype,[aJSON.ClassName]);
  end;
end;


function YamlToJSON(aYaml : TYAMLData) : TJSONData;

begin
  Result:=YamlToJSON(aYaml,[]);
end;

function YamlToJSON(aYaml : TYAMLData; aOptions : TYAMLJSONOptions) : TJSONData;

begin
  if aYAML is TYAMLStream then
    begin
    if TYAMLStream(aYAML).DocumentCount<>1 then
      Raise EConvertError.Create(SErrOnlySingleDocument);
    aYAML:=TYAMLStream(aYAML).Documents[0];
    end;
  if aYAML is TYAMLDocument then
    begin
    if TYAMLDocument(aYAML).Count<>1 then
      Raise EConvertError.Create(SErrOnlySingleValue);
    aYAML:=TYAMLDocument(aYAML).Items[0];
    end;
  Result:=YAMLValueToJSONValue(aYAML,aOptions);
end;

end.

