program ourjson;
{$mode objfpc}{$H+}
uses SysUtils, Classes, fpjson, fpyaml.types, fpyaml.data, fpyaml.parser, fpyaml.json, fpyaml.path;
// ourjson [-s] [-m] file.yaml  : YAML to JSON, with ypoYAML11Scalars (-s) and ypoMergeKeys (-m)
// ourjson -q QUERY file.yaml   : the JSON of every node a JSONPath query finds, as a JSON array
var
  O : TYAMLParserOptions;
  Y : TYAMLStream;
  J : TJSONData;
  A : TJSONArray;
  R : TYAMLPathResult;
  I : Integer;
  F,Q : String;
begin
  DefaultSystemCodePage:=CP_UTF8;
  O:=[ypoEmptyDocumentIsNull];
  F:='';
  Q:='';
  I:=1;
  while I<=ParamCount do
    begin
    if ParamStr(I)='-s' then Include(O,ypoYAML11Scalars)
    else if ParamStr(I)='-m' then Include(O,ypoMergeKeys)
    else if ParamStr(I)='-q' then begin Inc(I); Q:=ParamStr(I); end
    else if ParamStr(I)='-Q' then begin Inc(I); with TStringList.Create do try LoadFromFile(ParamStr(I)); Q:=Trim(Text); finally Free; end; end
    else F:=ParamStr(I);
    Inc(I);
    end;
  Y:=YAMLFromFile(F,O);
  try
    try
      if Q='' then
        begin
        J:=YamlToJSON(Y,[yjoNullKeys]);
        try
          Write(J.FormatJSON([foSingleLineArray,foSingleLineObject,foSkipWhiteSpace]));
        finally
          J.Free;
        end;
        end
      else
        begin
        R:=YAMLPathSelect(Y,Q);
        try
          A:=TJSONArray.Create;
          try
            for I:=0 to R.Count-1 do
              A.Add(YamlToJSON(R[I],[yjoNullKeys]));
            Write(A.FormatJSON([foSingleLineArray,foSingleLineObject,foSkipWhiteSpace]));
          finally
            A.Free;
          end;
        finally
          R.Free;
        end;
        end;
    except
      on E : Exception do
        Write('ERROR ',E.ClassName,': ',E.Message);
    end;
  finally
    Y.Free;
  end;
end.
