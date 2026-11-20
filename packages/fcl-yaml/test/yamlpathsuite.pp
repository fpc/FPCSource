{
    This file is part of the Free Component Library
    Copyright (c) 2026 by the Free Pascal development team

    Runs the JSONPath compliance test suite (RFC 9535) against fpyaml.path.

    The suite: https://github.com/jsonpath-standard/jsonpath-compliance-test-suite (cts.json).
    For each case, the document is converted to YAML data, queried, and the nodes found are converted back
    to JSON (and compared to the expected values, and normalized paths), or the query must be rejected.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
program yamlpathsuite;

{$mode objfpc}{$H+}

uses
  Classes, SysUtils, fpjson, jsonparser, fpyaml.types, fpyaml.data, fpyaml.json, fpyaml.path;

function SameJSON(A,B : TJSONData) : Boolean;

var
  I : Integer;
  lItem : TJSONData;

begin
  Result:=False;
  if (A.JSONType<>B.JSONType) then
    Exit;
  case A.JSONType of
    jtNull : Result:=True;
    jtBoolean : Result:=A.AsBoolean=B.AsBoolean;
    jtString : Result:=A.AsString=B.AsString;
    jtNumber : Result:=A.AsFloat=B.AsFloat;
    jtArray :
      begin
      Result:=A.Count=B.Count;
      I:=0;
      while Result and (I<A.Count) do
        begin
        Result:=SameJSON(A.Items[I],B.Items[I]);
        Inc(I);
        end;
      end;
    jtObject :
      begin
      Result:=A.Count=B.Count;
      I:=0;
      while Result and (I<A.Count) do
        begin
        lItem:=TJSONObject(B).Find(TJSONObject(A).Names[I]);
        Result:=(lItem<>Nil) and SameJSON(A.Items[I],lItem);
        Inc(I);
        end;
      end;
  else
    ;
  end;
end;

var
  gVerbose : Boolean = False;
  gFile : String = '';
  gPass,gFail,gTotal : Integer;

function ResultMatches(aRes : TYAMLPathResult; aExpected : TJSONArray) : Boolean;

var
  I : Integer;
  lJSON : TJSONData;

begin
  Result:=aRes.Count=aExpected.Count;
  I:=0;
  while Result and (I<aRes.Count) do
    begin
    lJSON:=YamlToJSON(aRes[I],[yjoNullKeys]);
    try
      Result:=SameJSON(lJSON,aExpected[I]);
    finally
      lJSON.Free;
    end;
    Inc(I);
    end;
end;

function PathsMatch(aRes : TYAMLPathResult; aExpected : TJSONArray) : Boolean;

var
  I : Integer;

begin
  Result:=aRes.Count=aExpected.Count;
  I:=0;
  while Result and (I<aRes.Count) do
    begin
    Result:=aRes.Paths[I]=aExpected.Strings[I];
    Inc(I);
    end;
end;

procedure RunTest(aTest : TJSONObject);

var
  lName,lSel,lWhy : String;
  lDoc : TYAMLData;
  lRes : TYAMLPathResult;
  lOK : Boolean;
  I : Integer;
  lAlts,lPaths : TJSONData;

begin
  Inc(gTotal);
  lName:=aTest.Strings['name'];
  lSel:=aTest.Strings['selector'];
  lWhy:='';
  lOK:=False;
  try
    if aTest.Find('invalid_selector')<>Nil then
      begin
      try
        YAMLPathSelect(Nil,lSel).Free;
        lWhy:='accepted an invalid selector';
      except
        on E : EYAMLPath do
          lOK:=True;
      end;
      end
    else
      begin
      lDoc:=JSONToYAML(aTest.Elements['document']);
      try
        lRes:=YAMLPathSelect(lDoc,lSel,True);
        try
          if aTest.Find('result')<>Nil then
            begin
            lOK:=ResultMatches(lRes,aTest.Arrays['result']);
            lPaths:=aTest.Find('result_paths');
            if lOK and (lPaths<>Nil) then
              begin
              lOK:=PathsMatch(lRes,lPaths as TJSONArray);
              if not lOK then
                lWhy:='wrong paths';
              end;
            end
          else
            begin
            lAlts:=aTest.Find('results');
            lPaths:=aTest.Find('results_paths');
            for I:=0 to lAlts.Count-1 do
              if ResultMatches(lRes,lAlts.Items[I] as TJSONArray) then
                begin
                lOK:=True;
                if (lPaths<>Nil) then
                  lOK:=PathsMatch(lRes,lPaths.Items[I] as TJSONArray);
                Break;
                end;
          end;
          if (not lOK) and (lWhy='') then
            lWhy:='wrong result ('+IntToStr(lRes.Count)+' nodes)';
        finally
          lRes.Free;
        end;
      finally
        lDoc.Free;
      end;
      end;
  except
    on E : Exception do
      begin
      lOK:=False;
      lWhy:=E.ClassName+': '+E.Message;
      end;
  end;
  if lOK then
    Inc(gPass)
  else
    begin
    Inc(gFail);
    if gVerbose then
      Writeln('FAIL ',lName,' [',lSel,'] ',lWhy);
    end;
end;

var
  I : Integer;
  lStream : TFileStream;
  lData : TJSONData;
  lTests : TJSONArray;

begin
  DefaultSystemCodePage:=CP_UTF8;
  for I:=1 to ParamCount do
    if ParamStr(I)='-v' then
      gVerbose:=True
    else
      gFile:=ParamStr(I);
  if gFile='' then
    begin
    Writeln('Usage: yamlpathsuite [-v] <path to cts.json of the JSONPath compliance test suite>');
    Halt(2);
    end;
  lStream:=TFileStream.Create(gFile,fmOpenRead or fmShareDenyWrite);
  try
    lData:=GetJSON(lStream);
  finally
    lStream.Free;
  end;
  try
    lTests:=(lData as TJSONObject).Arrays['tests'];
    for I:=0 to lTests.Count-1 do
      RunTest(lTests.Objects[I]);
  finally
    lData.Free;
  end;
  Writeln('jsonpath : ',gPass,' of ',gTotal,' passed');
  if gFail>0 then
    Halt(1);
end.
