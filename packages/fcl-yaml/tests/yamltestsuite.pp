{
    This file is part of the Free Component Library

    Runner for the YAML test suite: https://github.com/yaml/yaml-test-suite

    Get the test data:
      git clone -b data https://github.com/yaml/yaml-test-suite

    Usage: yamltestsuite [options] <directory with yaml-test-suite data>
      -v        list every failing test with details
      -t ID     run only test ID

    For every test case, the following checks are done:
      events    : the parser events must match test.event.
                  If the test has an 'error' file, parsing must fail.
      json      : the data, converted to JSON, must match in.json
      roundtrip : parse -> write -> parse must result in the same events
      stable    : writing the re-parsed data must give the same text.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
program yamltestsuite;

{$mode objfpc}{$H+}

uses
  sysutils, classes, fpjson, jsonscanner, jsonparser,
  fpyaml.types, fpyaml.scanner, fpyaml.events, fpyaml.data, fpyaml.parser, fpyaml.writer, fpyaml.json;

Type
  TCheck = (cEvents,cJSON,cRoundTrip,cStable);

Const
  CheckNames : Array[TCheck] of string = ('events','json','roundtrip','stable');

var
  Verbose : Boolean;
  OnlyTest : String;
  Total,Passed : Array[TCheck] of Integer;
  Failures : Array[TCheck] of TStringList;

function ReadFile(const aFileName : string) : RawByteString;

var
  F : TFileStream;

begin
  Result:='';
  F:=TFileStream.Create(aFileName,fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result,F.Size);
    if F.Size>0 then
      F.ReadBuffer(Result[1],F.Size);
  finally
    F.Free;
  end;
end;

function EventsOf(const aYAML : RawByteString; out aError : String) : String;

var
  S : TStringStream;
  P : TYAMLEventParser;
  E : TYAMLEvent;

begin
  Result:='';
  aError:='';
  S:=TStringStream.Create(aYAML);
  try
    P:=TYAMLEventParser.Create(S);
    try
      try
        Repeat
          E:=P.Next;
          Result:=Result+E.ToString+#10;
        until E.EventType=yeStreamEnd;
      except
        on Ex : Exception do
          aError:=Ex.ClassName+': '+Ex.Message;
      end;
    finally
      P.Free;
    end;
  finally
    S.Free;
  end;
end;

function NormalizeEvents(const S : String; aLoose : Boolean) : String;
// Normalize line endings. Loose: the non-specific tag ! is replaced by the tag it resolves to,
// as the data does not keep the difference.

var
  L : TStringList;
  I : Integer;
  Line : String;

begin
  L:=TStringList.Create;
  try
    L.Text:=S;
    Result:='';
    For I:=0 to L.Count-1 do
      begin
      Line:=L[i];
      if aLoose and (Pos(' <!>',Line)>0) then
        begin
        if Copy(Line,1,4)='=VAL' then
          Line:=StringReplace(Line,' <!>',' <tag:yaml.org,2002:str>',[])
        else if Copy(Line,1,4)='+SEQ' then
          Line:=StringReplace(Line,' <!>',' <tag:yaml.org,2002:seq>',[])
        else
          Line:=StringReplace(Line,' <!>',' <tag:yaml.org,2002:map>',[]);
        end;
      Result:=Result+Line+#10;
      end;
  finally
    L.Free;
  end;
end;

procedure Fail(aCheck : TCheck; const aID,aMsg : String);

begin
  Failures[aCheck].Add(aID);
  if Verbose then
    Writeln('FAIL [',CheckNames[aCheck],'] ',aID,': ',aMsg);
end;

procedure Pass(aCheck : TCheck);

begin
  Inc(Passed[aCheck]);
end;

function CanonicalJSON(J : TJSONData) : String;
// JSON text, independent of the order of object members and the notation of numbers.

var
  I : Integer;
  L : TStringList;

begin
  if J=Nil then
    Exit('null');
  Case J.JSONType of
    jtNumber : Result:=FloatToStr(J.AsFloat);
    jtString : Result:='"'+StringToJSONString(J.AsString)+'"';
    jtArray :
      begin
      Result:='[';
      For I:=0 to J.Count-1 do
        begin
        if I>0 then
          Result:=Result+',';
        Result:=Result+CanonicalJSON(J.Items[i]);
        end;
      Result:=Result+']';
      end;
    jtObject :
      begin
      L:=TStringList.Create;
      try
        For I:=0 to J.Count-1 do
          L.Add('"'+StringToJSONString(TJSONObject(J).Names[i])+'":'+CanonicalJSON(J.Items[i]));
        L.Sort;
        L.Delimiter:=',';
        L.StrictDelimiter:=True;
        L.QuoteChar:=#0;
        Result:='{'+L.DelimitedText+'}';
      finally
        L.Free;
      end;
      end;
  else
    Result:=J.AsJSON;
  end;
end;

function JSONOf(aStream : TYAMLStream) : String;
// All documents as compact JSON, one per line.

var
  I : Integer;
  J : TJSONData;
  D : TYAMLDocument;

begin
  Result:='';
  For I:=0 to aStream.Count-1 do
    if aStream[i] is TYAMLDocument then
      begin
      D:=TYAMLDocument(aStream[i]);
      J:=YamlToJSON(D,[yjoNullKeys]);
      try
        Result:=Result+CanonicalJSON(J)+#10;
      finally
        J.Free;
      end;
      end;
end;

function ExpectedJSON(const aJSON : RawByteString) : String;
// in.json can contain multiple concatenated JSON values.

var
  J : TJSONData;
  I,lStart,lDepth,L : Integer;
  lInString : Boolean;

  procedure AddValue(aEnd : Integer);
  begin
    if aEnd<lStart then
      exit;
    J:=GetJSON(Copy(aJSON,lStart,aEnd-lStart+1),True);
    try
      Result:=Result+CanonicalJSON(J)+#10;
    finally
      J.Free;
    end;
  end;

begin
  Result:='';
  L:=Length(aJSON);
  I:=1;
  While I<=L do
    begin
    While (I<=L) and (aJSON[I] in [' ',#9,#10,#13]) do
      Inc(I);
    if I>L then
      Break;
    lStart:=I;
    lDepth:=0;
    lInString:=False;
    While I<=L do
      begin
      if lInString then
        begin
        if aJSON[I]='\' then
          Inc(I)
        else if aJSON[I]='"' then
          lInString:=False;
        end
      else
        Case aJSON[I] of
          '"' : lInString:=True;
          '[','{' : Inc(lDepth);
          ']','}' : Dec(lDepth);
          ' ',#9,#10,#13 : if lDepth=0 then Break;
        end;
      Inc(I);
      end;
    AddValue(I-1);
    end;
end;

function ParseYAML(const aYAML : RawByteString) : TYAMLStream;

var
  S : TStringStream;
  P : TYAMLParser;

begin
  S:=TStringStream.Create(aYAML);
  try
    P:=TYAMLParser.Create(S);
    P.Options:=P.Options+[ypoEmptyDocumentIsNull];
    try
      Result:=P.Parse;
    finally
      P.Free;
    end;
  finally
    S.Free;
  end;
end;

procedure RunTest(const aDir,aID : String);

var
  lYAML : RawByteString;
  lEvents,lExpected,lError,lText,lText2,lEvents2,lError2,lJSON,lExpJSON : String;
  lExpectError : Boolean;
  lData,lData2 : TYAMLStream;

begin
  lYAML:=ReadFile(aDir+'in.yaml');
  lExpectError:=FileExists(aDir+'error');
  lEvents:=EventsOf(lYAML,lError);
  Inc(Total[cEvents]);
  if lExpectError then
    begin
    if lError<>'' then
      Pass(cEvents)
    else
      Fail(cEvents,aID,'expected an error, but parsing succeeded.');
    Exit;
    end;
  if lError<>'' then
    begin
    Fail(cEvents,aID,'unexpected error: '+lError);
    Exit;
    end;
  lExpected:=NormalizeEvents(ReadFile(aDir+'test.event'),False);
  if lEvents=lExpected then
    Pass(cEvents)
  else
    begin
    Fail(cEvents,aID,'events differ.'+sLineBreak+'--- expected:'+sLineBreak+lExpected+'--- actual:'+sLineBreak+lEvents);
    Exit;
    end;
  // DOM based tests
  lData:=Nil;
  lData2:=Nil;
  try
    // JSON
    if FileExists(aDir+'in.json') then
      begin
      Inc(Total[cJSON]);
      try
        lData:=ParseYAML(lYAML);
        lJSON:=JSONOf(lData);
        lExpJSON:=ExpectedJSON(ReadFile(aDir+'in.json'));
        if lJSON=lExpJSON then
          Pass(cJSON)
        else
          Fail(cJSON,aID,'JSON differs.'+sLineBreak+'--- expected:'+sLineBreak+lExpJSON+'--- actual:'+sLineBreak+lJSON);
      except
        on E : Exception do
          Fail(cJSON,aID,'error: '+E.ClassName+': '+E.Message);
      end;
      end;
    // Round trip
    Inc(Total[cRoundTrip]);
    try
      if lData=Nil then
        lData:=ParseYAML(lYAML);
      lText:=YAMLToString(lData);
      lEvents2:=EventsOf(lText,lError2);
      if (lError2='') and (NormalizeEvents(lEvents2,True)=NormalizeEvents(lExpected,True)) then
        Pass(cRoundTrip)
      else if (lError2<>'') then
        Fail(cRoundTrip,aID,'cannot parse written YAML: '+lError2+sLineBreak+'--- written:'+sLineBreak+lText)
      else
        Fail(cRoundTrip,aID,'events differ after write.'+sLineBreak+'--- written:'+sLineBreak+lText+'--- expected:'+sLineBreak+lExpected+'--- actual:'+sLineBreak+lEvents2);
      if lError2='' then
        begin
        Inc(Total[cStable]);
        lData2:=ParseYAML(lText);
        lText2:=YAMLToString(lData2);
        if lText=lText2 then
          Pass(cStable)
        else
          Fail(cStable,aID,'output not stable.'+sLineBreak+'--- first:'+sLineBreak+lText+'--- second:'+sLineBreak+lText2);
        end;
    except
      on E : Exception do
        Fail(cRoundTrip,aID,'error: '+E.ClassName+': '+E.Message);
    end;
  finally
    lData.Free;
    lData2.Free;
  end;
end;

procedure RunDir(const aDir,aID : String);

var
  Info : TSearchRec;
  lSubs : TStringList;
  I : Integer;

begin
  if FileExists(aDir+'in.yaml') then
    begin
    if (OnlyTest='') or (Pos(OnlyTest,aID)=1) then
      RunTest(aDir,aID);
    exit;
    end;
  lSubs:=TStringList.Create;
  try
    if FindFirst(aDir+'*',faDirectory,Info)=0 then
      try
        Repeat
          if ((Info.Attr and faDirectory)<>0) and (Info.Name[1]<>'.') and (Info.Name<>'name') and (Info.Name<>'tags') then
            lSubs.Add(Info.Name);
        until FindNext(Info)<>0;
      finally
        FindClose(Info);
      end;
    lSubs.Sort;
    For I:=0 to lSubs.Count-1 do
      if aID='' then
        RunDir(aDir+lSubs[i]+PathDelim,lSubs[i])
      else
        RunDir(aDir+lSubs[i]+PathDelim,aID+'/'+lSubs[i]);
  finally
    lSubs.Free;
  end;
end;

var
  lDir : String;
  I : Integer;
  C : TCheck;
  lOK : Boolean;

begin
  // YAML is UTF-8
  SetMultiByteConversionCodePage(CP_UTF8);
  lDir:='';
  I:=1;
  While I<=ParamCount do
    begin
    if ParamStr(I)='-v' then
      Verbose:=True
    else if ParamStr(I)='-t' then
      begin
      Inc(I);
      OnlyTest:=ParamStr(I);
      end
    else
      lDir:=ParamStr(I);
    Inc(I);
    end;
  if (lDir='') or not DirectoryExists(lDir) then
    begin
    Writeln('Usage: yamltestsuite [-v] [-t ID] <yaml-test-suite data directory>');
    Halt(2);
    end;
  For C in TCheck do
    Failures[C]:=TStringList.Create;
  RunDir(IncludeTrailingPathDelimiter(lDir),'');
  lOK:=True;
  For C in TCheck do
    begin
    Writeln(Format('%-10s: %d of %d passed',[CheckNames[C],Passed[C],Total[C]]));
    if Failures[C].Count>0 then
      begin
      lOK:=False;
      Failures[C].Delimiter:=' ';
      Writeln('  failed: ',Failures[C].DelimitedText);
      end;
    Failures[C].Free;
    end;
  if not lOK then
    Halt(1);
end.
