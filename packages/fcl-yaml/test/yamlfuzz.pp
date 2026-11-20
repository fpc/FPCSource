{
    This file is part of the Free Component Library

    Mutation fuzzer for the YAML units.

    Takes YAML files as seeds (for example the in.yaml files of the YAML test suite),
    mutates them, and checks that the library keeps its promises on every mutated input:

      crash     : the only exceptions raised are EYAML exceptions (no access violation, range error, ...)
      mismatch  : the event parser and the DOM parser agree on whether the input is valid
                  (an unknown alias is only detected by the DOM parser, this is not reported)
      write     : data that was parsed can be written
      reparse   : the written text can be parsed
      semantic  : the written text has the same events as the input, ignoring presentation
                  (scalar style, flow/block style, document markers)
      comments  : all comments of the input are in the written text
      unstable  : parsing and writing the written text gives the same text again
      json      : converting to JSON only raises EConvertError or EYAML exceptions
      merge     : with -m (merge keys on): merged pairs agree with their source, no key is both merged and explicit,
                  and the JSON of the data is the same after writing and reading again, also after a merged
                  value was changed in code
      path      : with -j: queries only raise EYAMLPath, the normalized path of every node selects that node, and
                  $..* finds every node

    Usage: yamlfuzz [options] <file or directory with seeds>...
      -n COUNT  number of mutated inputs (default 20000)
      -s SEED   seed of the random generator (default 1). The same seed gives the same inputs.
      -b        also insert bytes that are not valid in a YAML stream (invalid UTF-8, control characters)
      -m        read with the parser option ypoMergeKeys, add merge key constructs to the seeds and mutations
      -j        also run JSONPath queries on every document (random queries, and a check of the normalized paths)
      -o DIR    save every failing input in DIR
      -v        print every failure

    The exit code is 1 if there was a failure.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
program yamlfuzz;

{$mode objfpc}{$H+}

uses
  sysutils, classes, fpjson,
  fpyaml.types, fpyaml.scanner, fpyaml.events, fpyaml.data, fpyaml.parser, fpyaml.writer, fpyaml.json, fpyaml.path;

Type
  TResult = (rOK,rRejected,rCrash,rMismatch,rWrite,rReparse,rSemantic,rComments,rUnstable,rJSON,rMerge,rPath);

Const
  ResultNames : Array[TResult] of string
              = ('ok','rejected','crash','mismatch','write','reparse','semantic','comments','unstable','json','merge','path');
  MaxSeedSize = 4000;

  Tokens : Array[0..65] of RawByteString = (
    ':', ': ', '- ', '? ', '[', ']', '{', '}', ',', '#', ' #', '&a ', '*a', '!', '!!str ', '!<x> ',
    '|', '>', '|-', '>+', '|2', '''', '"', '%', '@', '`', '\', ' ', '  ', #9, #10, #13#10, #13,
    '---', '...', #10'---'#10, #10'...'#10, '%YAML 1.2'#10, '%TAG ! tag:x,1:'#10, #$C2#$A0,
    #$E2#$98#$BA, '\u', '\x4', '\ud83d', '<<', '~', 'null', '0x', '.inf',
    '-', '?', #10#10, ' '#10, #10' ', #10'  ', #10#9, 'x', '0', '[]', '{}', '""', '''''', '!!', '&', '*', 'a: b');
  BadTokens : Array[0..7] of RawByteString = (
    #0, #$FF, #$C3, #1, #$7F, #$C2#$85, #$EF#$BB#$BF, #$ED#$A0#$80);
  // Added with -m
  MergeTokens : Array[0..17] of RawByteString = (
    '<<: *a'#10, '<<: *b'#10, '<<: [*a, *b]'#10, '<<: [*b, *a]', '<<: {x: 1}', '<<: [', '<<: ', ' <<: *a', '{<<: *a, ',
    '!!merge ', '&b ', '&a {x: 1, y: 2}'#10, 'a: &a'#10'  x: 1'#10, 'x: 9'#10, 'y: ', '"<<": *a'#10, '? <<'#10': *a'#10, '*b');
  // Added with -m
  MergeSeeds : Array[0..5] of RawByteString = (
    '- &CENTER { x: 1, y: 2 }'#10'- &LEFT { x: 0, y: 2 }'#10'- &BIG { r: 10 }'#10'- &SMALL { r: 1 }'#10 +
    '- # Explicit keys'#10'  x: 1'#10'  y: 2'#10'  r: 10'#10'  label: center/big'#10 +
    '- # Merge one map'#10'  << : *CENTER'#10'  r: 10'#10'  label: center/big'#10 +
    '- # Merge multiple maps'#10'  << : [ *CENTER, *BIG ]'#10'  label: center/big'#10 +
    '- # Override'#10'  << : [ *BIG, *LEFT, *SMALL ]'#10'  x: 1'#10'  label: center/big'#10,
    'a: &a {x: 1}'#10'b: &b'#10'  <<: *a'#10'  y: 2'#10'c:'#10'  <<: [*b, *a]'#10'  z: 3'#10,
    'a: &a {x: 1, y: 2}'#10'm: {<<: *a, y: 3}'#10,
    'base: &b # c1'#10'  a: 1'#10'm:'#10'  # c2'#10'  <<: *b # c3'#10'  k: v'#10'---'#10'- &s {q: 1}'#10'- <<: *s'#10'  r: 2'#10,
    'a: &a {x: 1}'#10'm:'#10'  <<: [*a, {w: 1}, {x: 5, v: 2}]'#10'  u: 3'#10,
    '&a x: 1'#10'<<: {&a y: 2}'#10);

var
  MergeMode : Boolean;
  PathMode : Boolean;
  Seeds : Array of RawByteString;
  SeedCount : Integer;
  RandState : QWord;
  BadBytes,Verbose : Boolean;
  SaveDir : String;
  Counts : Array[TResult] of Integer;

{ Own generator: the same seed must give the same inputs with every compiler version. }

function NextRandom(aRange : Cardinal) : Cardinal;

begin
  RandState:=RandState xor (RandState shl 13);
  RandState:=RandState xor (RandState shr 7);
  RandState:=RandState xor (RandState shl 17);
  if aRange=0 then
    Result:=0
  else
    Result:=Cardinal((RandState shr 16) mod aRange);
end;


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


procedure AddSeed(const aFileName : String);

var
  S : RawByteString;

begin
  S:=ReadFile(aFileName);
  if Length(S)>MaxSeedSize then
    exit;
  if SeedCount=Length(Seeds) then
    SetLength(Seeds,SeedCount+256);
  Seeds[SeedCount]:=S;
  Inc(SeedCount);
end;


procedure AddSeeds(const aPath : String);

var
  Info : TSearchRec;
  lNames : TStringList;
  lDir,lExt : String;
  I : Integer;

begin
  if not DirectoryExists(aPath) then
    begin
    if FileExists(aPath) then
      AddSeed(aPath);
    exit;
    end;
  lDir:=IncludeTrailingPathDelimiter(aPath);
  // Sorted: the order of the seeds must not depend on the file system.
  lNames:=TStringList.Create;
  try
    if FindFirst(lDir+'*',faAnyFile,Info)=0 then
      try
        Repeat
          if (Info.Name<>'.') and (Info.Name<>'..') and (Info.Name<>'.git') then
            lNames.Add(Info.Name);
        until FindNext(Info)<>0;
      finally
        FindClose(Info);
      end;
    lNames.Sort;
    For I:=0 to lNames.Count-1 do
      if DirectoryExists(lDir+lNames[i]) then
        AddSeeds(lDir+lNames[i])
      else
        begin
        lExt:=LowerCase(ExtractFileExt(lNames[i]));
        if (lExt='.yaml') or (lExt='.yml') then
          AddSeed(lDir+lNames[i]);
        end;
  finally
    lNames.Free;
  end;
end;


function RandomToken : RawByteString;

var
  N : Cardinal;

begin
  if MergeMode and (NextRandom(3)=0) then
    Exit(MergeTokens[NextRandom(Length(MergeTokens))]);
  if BadBytes then
    begin
    N:=NextRandom(Length(Tokens)+Length(BadTokens));
    if N>=Cardinal(Length(Tokens)) then
      Exit(BadTokens[N-Cardinal(Length(Tokens))]);
    Exit(Tokens[N]);
    end;
  Result:=Tokens[NextRandom(Length(Tokens))];
end;


function Mutate(const aSeed : RawByteString) : RawByteString;

const
  Rounds : Array[0..6] of Integer = (1,1,1,2,2,3,5);

var
  lRound,lPos,I,J,K,lSpaces : Integer;
  lLines : TStringList;
  lOther : RawByteString;
  S : String;

  procedure SplitLines;
  begin
    lLines.Clear;
    lLines.LineBreak:=#10;
    lLines.TrailingLineBreak:=False;
    lLines.Text:=Result;
    if lLines.Count=0 then
      lLines.Add('');
  end;

begin
  Result:=aSeed;
  lLines:=TStringList.Create;
  try
    For lRound:=1 to Rounds[NextRandom(Length(Rounds))] do
      begin
      lPos:=NextRandom(Length(Result)+1)+1;
      Case NextRandom(9) of
        0 : if lPos<=Length(Result) then
              Delete(Result,lPos,1);
        1,2,3 : Insert(RandomToken,Result,lPos);
        4 : if lPos<=Length(Result) then
              begin
              Delete(Result,lPos,1);
              Insert(RandomToken,Result,lPos);
              end;
        5 : begin
            // Change the indentation of a line
            SplitLines;
            I:=NextRandom(lLines.Count);
            K:=NextRandom(4)+1;
            S:=lLines[I];
            if NextRandom(2)=0 then
              lLines[I]:=StringOfChar(' ',K)+S
            else
              begin
              lSpaces:=0;
              While (lSpaces<Length(S)) and (S[lSpaces+1]=' ') do
                Inc(lSpaces);
              if K>lSpaces then
                K:=lSpaces;
              lLines[I]:=Copy(S,K+1,Length(S));
              end;
            Result:=lLines.Text;
            end;
        6 : begin
            // Duplicate or swap lines
            SplitLines;
            I:=NextRandom(lLines.Count);
            J:=NextRandom(lLines.Count);
            if NextRandom(2)=0 then
              lLines.Insert(J,lLines[I])
            else
              lLines.Exchange(I,J);
            Result:=lLines.Text;
            end;
        7 : SetLength(Result,lPos-1);
        8 : begin
            // Splice with another seed
            lOther:=Seeds[NextRandom(SeedCount)];
            Result:=Copy(Result,1,lPos-1)+Copy(lOther,NextRandom(Length(lOther)+1)+1,Length(lOther));
            end;
      end;
      end;
  finally
    lLines.Free;
  end;
end;


function IsYAMLError(E : Exception) : Boolean;

begin
  Result:=(E is EYAML) or (E is EYAMLScanner) or (E is EYAMLParser) or (E is EYAMLWriter);
end;


function LooseEvent(const E : TYAMLEvent) : String;
// The event without presentation details.

begin
  Case E.EventType of
    yeDocumentStart : Result:='+DOC';
    yeDocumentEnd : Result:='-DOC';
    yeAlias : Result:='=ALI *'+E.Anchor;
    yeScalar : Result:='=VAL &'+E.Anchor+' <'+E.Tag+'> '+E.Value;
    yeSequenceStart : Result:='+SEQ &'+E.Anchor+' <'+E.Tag+'>';
    yeMappingStart : Result:='+MAP &'+E.Anchor+' <'+E.Tag+'>';
  else
    Result:=E.ToString;
  end;
  // The data does not keep the difference between the non-specific tag and the tag it resolves to.
  if (E.Tag='!') then
    Case E.EventType of
      yeScalar : Result:=StringReplace(Result,' <!> ',' <tag:yaml.org,2002:str> ',[]);
      yeSequenceStart : Result:=StringReplace(Result,' <!>',' <tag:yaml.org,2002:seq>',[]);
      yeMappingStart : Result:=StringReplace(Result,' <!>',' <tag:yaml.org,2002:map>',[]);
    else
      // No tag
    end;
end;


function EventsOf(const aYAML : RawByteString; aComments : TStrings; out aError : String; out aCrash : Boolean) : String;
// Events without presentation details. Comments of the input are added to aComments.

var
  S : TStringStream;
  P : TYAMLEventParser;
  E : TYAMLEvent;
  I : Integer;
  B : TStringBuilder;
  C : String;

begin
  Result:='';
  aError:='';
  aCrash:=False;
  B:=Nil;
  P:=Nil;
  S:=TStringStream.Create(aYAML);
  try
    try
      B:=TStringBuilder.Create;
      P:=TYAMLEventParser.Create(S);
      Repeat
        E:=P.Next;
        B.Append(LooseEvent(E)).Append(#10);
      until E.EventType=yeStreamEnd;
      Result:=B.ToString;
      if Assigned(aComments) then
        For I:=0 to P.Scanner.CommentCount-1 do
          begin
          C:=Trim(P.Scanner.Comments[I].Text);
          if C<>'' then
            aComments.Add(C);
          end;
    except
      on Ex : Exception do
        begin
        aError:=Ex.ClassName+': '+Ex.Message;
        aCrash:=not IsYAMLError(Ex);
        end;
    end;
  finally
    P.Free;
    B.Free;
    S.Free;
  end;
end;


function ParserOptions : TYAMLParserOptions;

begin
  if MergeMode then
    Result:=[ypoMergeKeys,ypoEmptyDocumentIsNull]
  else
    Result:=[ypoEmptyDocumentIsNull];
end;


function MergeInvariant(aData : TYAMLData; out aMsg : String) : Boolean;
// A pair that a merge key added is what its source says, and no key is both merged and explicit.

var
  I,J : Integer;
  lMap : TYAMLMapping;
  lSource : TYAMLData;

begin
  Result:=True;
  if aData is TYAMLMapping then
    begin
    lMap:=TYAMLMapping(aData);
    For I:=0 to lMap.Count-1 do
      if lMap.Merged[I] then
        begin
        lSource:=lMap.MergeSource(lMap.Key[I]);
        if (lSource=Nil) or not lSource.Equals(lMap.Items[I]) then
          begin
          aMsg:='merged pair #'+IntToStr(I)+' differs from its source';
          Exit(False);
          end;
        For J:=0 to lMap.Count-1 do
          if (J<>I) and lMap.Key[J].Equals(lMap.Key[I]) then
            begin
            aMsg:='merged pair #'+IntToStr(I)+' has the same key as pair #'+IntToStr(J);
            Exit(False);
            end;
        end;
    end;
  For I:=0 to aData.Count-1 do
    if not MergeInvariant(aData.Items[I],aMsg) then
      Exit(False);
end;


procedure CollectMerged(aData : TYAMLData; aList : TList);
// The scalar values of the pairs that a merge key added.

var
  I : Integer;

begin
  if aData is TYAMLMapping then
    For I:=0 to aData.Count-1 do
      if TYAMLMapping(aData).Merged[I] and (aData.Items[I] is TYAMLScalar) then
        aList.Add(aData.Items[I]);
  For I:=0 to aData.Count-1 do
    CollectMerged(aData.Items[I],aList);
end;


function Canon(aJSON : TJSONData; aSorted : Boolean) : String;
// JSON text, with the keys of every object sorted if aSorted.

var
  I : Integer;
  L : TStringList;

begin
  if aJSON is TJSONObject then
    begin
    L:=TStringList.Create;
    try
      L.CaseSensitive:=True;
      L.UseLocale:=False;
      For I:=0 to aJSON.Count-1 do
        L.Add(TJSONObject(aJSON).Names[I]+#1+Canon(aJSON.Items[I],aSorted));
      if aSorted then
        L.Sort;
      Result:='{';
      For I:=0 to L.Count-1 do
        Result:=Result+L[I]+#2;
      Result:=Result+'}';
    finally
      L.Free;
    end;
    end
  else if aJSON is TJSONArray then
    begin
    Result:='[';
    For I:=0 to aJSON.Count-1 do
      Result:=Result+Canon(aJSON.Items[I],aSorted)+#2;
    Result:=Result+']';
    end
  else
    Result:=aJSON.AsJSON;
end;


function JSONOf(aStream : TYAMLStream; aSorted : Boolean = False) : String;
// The data as JSON, or a fixed text if it cannot be converted.

var
  I : Integer;
  J : TJSONData;
  lDocs : TYAMLDocumentArray;

begin
  Result:='';
  lDocs:=aStream.Documents;
  try
    For I:=0 to Length(lDocs)-1 do
      begin
      J:=YamlToJSON(lDocs[I],[yjoNullKeys]);
      try
        Result:=Result+Canon(J,aSorted)+#10;
      finally
        J.Free;
      end;
      end;
  except
    on E : EConvertError do
      Result:='#error';
  end;
end;


function CheckMerge(aData,aData2 : TYAMLStream; out aMsg : String) : Boolean;
// aData2 is aData, written and read again.

var
  lDocs : TYAMLDocumentArray;
  I : Integer;
  lList : TList;
  lJSON,lText : String;
  lEdited : TYAMLStream;

begin
  Result:=True;
  lDocs:=aData.Documents;
  For I:=0 to Length(lDocs)-1 do
    if not MergeInvariant(lDocs[I],aMsg) then
      Exit(False);
  if JSONOf(aData)<>JSONOf(aData2) then
    begin
    aMsg:='the data changes when it is written and read again:'+sLineBreak+JSONOf(aData)+sLineBreak+JSONOf(aData2);
    Exit(False);
    end;
  // Unchanged data keeps its order. A changed merged value is written as a key of its own, after the <<,
  // and the merged keys come back right after it: the order may differ, so compare with sorted keys.
  // Change a merged value: it must then be written as a key of its own
  lList:=TList.Create;
  try
    For I:=0 to Length(lDocs)-1 do
      CollectMerged(lDocs[I],lList);
    if lList.Count=0 then
      Exit;
    TYAMLScalar(lList[NextRandom(lList.Count)]).Value:='EDITED';
  finally
    lList.Free;
  end;
  lJSON:=JSONOf(aData,True);
  lText:=YAMLToString(aData);
  lEdited:=YAMLFromString(lText,ParserOptions);
  try
    if lJSON<>JSONOf(lEdited,True) then
      begin
      aMsg:='the data changes when a merged value is changed, written and read again:'+sLineBreak+lJSON+sLineBreak
            +JSONOf(lEdited,True)+sLineBreak+'--- written:'+sLineBreak+lText;
      Exit(False);
      end;
  finally
    lEdited.Free;
  end;
end;


const
  PathQueries : Array[0..23] of String = (
    '$', '$.*', '$..*', '$..a', '$[0]', '$[-1]', '$[1:3]', '$[::-1]', '$..[0]', '$[''a'',''b'']',
    '$..[?@]', '$[?@.a]', '$[?@.a==1]', '$..[?@==true]', '$[?!@.a || @.b]', '$..[?count(@.*)>1]',
    '$[?length(@)>2]', '$..[?match(@,''a.*'')]', '$..[?search(@,''[a-c]+'')]', '$[?value(@.a)==''x'']',
    '$..*[?@<5]', '$[?$.a]', '$..[0:2]', '$[?@..a]');
  PathTokens : Array[0..19] of String = (
    '$', '@', '.', '..', '*', '[', ']', '?', '(', ')', ',', ':', '''a''', '"b"', '-1', '0', '==', '&&', '!', 'length(');


function HasDuplicateKeyText(aNode : TYAMLData) : Boolean;
// Keys with the same text (1 and "1"): a name does not select one of them.

var
  I,J : Integer;
  lMap : TYAMLMapping;

begin
  Result:=False;
  if aNode is TYAMLMapping then
    begin
    lMap:=TYAMLMapping(aNode);
    for I:=0 to lMap.Count-1 do
      for J:=I+1 to lMap.Count-1 do
        if (lMap.Key[I] is TYAMLScalar) and (lMap.Key[J] is TYAMLScalar) and
           (TYAMLScalar(lMap.Key[I]).Value=TYAMLScalar(lMap.Key[J]).Value) then
          Exit(True);
    end;
  if aNode is TYAMLMapping then
    begin
    for I:=0 to aNode.Count-1 do
      if HasDuplicateKeyText(aNode[I]) then
        Exit(True);
    end
  else if aNode is TYAMLSequence then
    for I:=0 to aNode.Count-1 do
      if HasDuplicateKeyText(aNode[I]) then
        Exit(True);
end;


function CountDescendants(aNode : TYAMLData) : Integer;

var
  I : Integer;

begin
  Result:=0;
  if (aNode is TYAMLMapping) or (aNode is TYAMLSequence) then
    for I:=0 to aNode.Count-1 do
      if not ((aNode is TYAMLMapping) and TYAMLMapping(aNode).IsMergeKey[I]) then
        Result:=Result+1+CountDescendants(aNode[I]);
end;


function RandomQuery : String;

var
  I,N : Integer;

begin
  if NextRandom(2)=0 then
    Exit(PathQueries[NextRandom(Length(PathQueries))]);
  Result:='$';
  N:=NextRandom(8);
  for I:=0 to N do
    Result:=Result+PathTokens[NextRandom(Length(PathTokens))];
end;


function CheckPath(aData : TYAMLStream; out aMsg : String) : Boolean;
// Queries raise only EYAMLPath. The normalized path of each node selects that node, and $..* finds all nodes.

var
  I,J,K : Integer;
  lRoot : TYAMLData;
  R,R2 : TYAMLPathResult;
  lQuery : String;

begin
  Result:=True;
  for I:=0 to aData.DocumentCount-1 do
    begin
    if aData.Documents[I].Count<>1 then
      Continue;
    lRoot:=aData.Documents[I][0];
    for K:=1 to 4 do
      begin
      lQuery:=RandomQuery;
      try
        YAMLPathSelect(lRoot,lQuery,NextRandom(2)=0).Free;
      except
        on E : EYAMLPath do ;
        on E : Exception do
          begin
          aMsg:='query '+lQuery+': '+E.ClassName+': '+E.Message;
          Exit(False);
          end;
      end;
      end;
    R:=YAMLPathSelect(lRoot,'$..*',True);
    try
      if R.Count<>CountDescendants(lRoot) then
        begin
        aMsg:=Format('$..* found %d nodes, the tree has %d',[R.Count,CountDescendants(lRoot)]);
        Exit(False);
        end;
      if HasDuplicateKeyText(lRoot) then
        Continue;
      for J:=0 to R.Count-1 do
        if Pos('?',R.Paths[J])=0 then   // ? stands for a key that is not a scalar
          begin
          R2:=YAMLPathSelect(lRoot,R.Paths[J]);
          try
            if (R2.Count<>1) or (R2[0]<>R[J]) then
              begin
              aMsg:=Format('the path %s selects %d nodes, not the node it came from',[R.Paths[J],R2.Count]);
              Exit(False);
              end;
          finally
            R2.Free;
          end;
          end;
    finally
      R.Free;
    end;
    end;
end;


function Check(const aYAML : RawByteString; out aMsg : String) : TResult;

var
  lEvents,lError,lText,lText2,lEvents2,lError2 : String;
  lCrash : Boolean;
  lData,lData2 : TYAMLStream;
  lComments,lComments2 : TStringList;
  lDocs : TYAMLDocumentArray;
  I : Integer;
  J : TJSONData;

begin
  aMsg:='';
  lData:=Nil;
  lData2:=Nil;
  lComments:=TStringList.Create;
  lComments2:=TStringList.Create;
  // Sorting must not depend on the locale: strings that only differ in case are different.
  lComments.CaseSensitive:=True;
  lComments.UseLocale:=False;
  lComments2.CaseSensitive:=True;
  lComments2.UseLocale:=False;
  try
    lEvents:=EventsOf(aYAML,lComments,lError,lCrash);
    if lCrash then
      begin
      aMsg:=lError;
      Exit(rCrash);
      end;
    try
      lData:=YAMLFromString(aYAML,ParserOptions);
    except
      on E : Exception do
        begin
        aMsg:=E.ClassName+': '+E.Message;
        if not IsYAMLError(E) then
          Exit(rCrash);
        // Aliases are only resolved by the DOM parser.
        if (lError='') and (Pos('alias',LowerCase(E.Message))=0) and (Pos('merge key',LowerCase(E.Message))=0) then
          Exit(rMismatch);
        Exit(rRejected);
        end;
    end;
    if lError<>'' then
      begin
      aMsg:='the event parser fails ('+lError+'), the DOM parser does not';
      Exit(rMismatch);
      end;
    try
      lText:=YAMLToString(lData);
    except
      on E : Exception do
        begin
        aMsg:=E.ClassName+': '+E.Message;
        if IsYAMLError(E) then
          Exit(rWrite);
        Exit(rCrash);
        end;
    end;
    lEvents2:=EventsOf(lText,lComments2,lError2,lCrash);
    if lError2<>'' then
      begin
      aMsg:=lError2+sLineBreak+'--- written:'+sLineBreak+lText;
      Exit(rReparse);
      end;
    if lEvents2<>lEvents then
      begin
      aMsg:='--- written:'+sLineBreak+lText+'--- events of the input:'+sLineBreak+lEvents
            +'--- events of the written text:'+sLineBreak+lEvents2;
      Exit(rSemantic);
      end;
    lComments.Sort;
    lComments2.Sort;
    if lComments.Text<>lComments2.Text then
      begin
      aMsg:='--- written:'+sLineBreak+lText+'--- comments of the input:'+sLineBreak+lComments.Text
            +'--- comments of the written text:'+sLineBreak+lComments2.Text;
      Exit(rComments);
      end;
    try
      lData2:=YAMLFromString(lText,ParserOptions);
      lText2:=YAMLToString(lData2);
    except
      on E : Exception do
        begin
        aMsg:='second pass: '+E.ClassName+': '+E.Message;
        Exit(rCrash);
        end;
    end;
    if lText<>lText2 then
      begin
      aMsg:='--- first:'+sLineBreak+lText+'--- second:'+sLineBreak+lText2;
      Exit(rUnstable);
      end;
    try
      lDocs:=lData.Documents;
      For I:=0 to Length(lDocs)-1 do
        begin
        J:=YamlToJSON(lDocs[I],[yjoNullKeys]);
        J.Free;
        end;
    except
      on E : Exception do
        if not ((E is EConvertError) or IsYAMLError(E)) then
          begin
          aMsg:=E.ClassName+': '+E.Message;
          Exit(rJSON);
          end;
    end;
    if MergeMode then
      try
        if not CheckMerge(lData,lData2,aMsg) then
          Exit(rMerge);
      except
        on E : Exception do
          begin
          aMsg:='merge check: '+E.ClassName+': '+E.Message;
          Exit(rMerge);
          end;
      end;
    if PathMode then
      try
        if not CheckPath(lData,aMsg) then
          Exit(rPath);
      except
        on E : Exception do
          begin
          aMsg:='path check: '+E.ClassName+': '+E.Message;
          Exit(rPath);
          end;
      end;
    Result:=rOK;
  finally
    lComments.Free;
    lComments2.Free;
    lData.Free;
    lData2.Free;
  end;
end;


procedure SaveInput(aIndex : Integer; aResult : TResult; const aYAML : RawByteString);

var
  F : TFileStream;

begin
  if SaveDir='' then
    exit;
  ForceDirectories(SaveDir);
  F:=TFileStream.Create(IncludeTrailingPathDelimiter(SaveDir)+Format('%s-%.6d.yaml',[ResultNames[aResult],aIndex]),fmCreate);
  try
    if aYAML<>'' then
      F.WriteBuffer(aYAML[1],Length(aYAML));
  finally
    F.Free;
  end;
end;


procedure Usage;

begin
  Writeln('Usage: yamlfuzz [-n COUNT] [-s SEED] [-b] [-m] [-j] [-o DIR] [-v] <file or directory with seeds>...');
  Halt(2);
end;

var
  I,lCount : Integer;
  lSeed : Int64;
  lInput : RawByteString;
  lMsg : String;
  R : TResult;
  lFailed : Boolean;

begin
  // YAML is UTF-8
  SetMultiByteConversionCodePage(CP_UTF8);
  For R in TResult do
    Counts[R]:=0;
  lCount:=20000;
  lSeed:=1;
  I:=1;
  While I<=ParamCount do
    begin
    if ParamStr(I)='-n' then
      begin
      Inc(I);
      lCount:=StrToIntDef(ParamStr(I),lCount);
      end
    else if ParamStr(I)='-s' then
      begin
      Inc(I);
      lSeed:=StrToInt64Def(ParamStr(I),1);
      end
    else if ParamStr(I)='-o' then
      begin
      Inc(I);
      SaveDir:=ParamStr(I);
      end
    else if ParamStr(I)='-b' then
      BadBytes:=True
    else if ParamStr(I)='-m' then
      MergeMode:=True
    else if ParamStr(I)='-j' then
      PathMode:=True
    else if ParamStr(I)='-v' then
      Verbose:=True
    else if (ParamStr(I)='-h') then
      Usage
    else
      AddSeeds(ParamStr(I));
    Inc(I);
    end;
  if MergeMode then
    For I:=0 to High(MergeSeeds) do
      begin
      if SeedCount=Length(Seeds) then
        SetLength(Seeds,SeedCount+256);
      Seeds[SeedCount]:=MergeSeeds[I];
      Inc(SeedCount);
      end;
  if SeedCount=0 then
    Usage;
  RandState:=QWord(lSeed)*2654435761+88172645463325252;
  if RandState=0 then
    RandState:=88172645463325252;
  Writeln('seeds: ',SeedCount,', inputs: ',lCount,', random seed: ',lSeed);
  For I:=1 to lCount do
    begin
    lInput:=Mutate(Seeds[NextRandom(SeedCount)]);
    try
      R:=Check(lInput,lMsg);
    except
      on E : Exception do
        begin
        R:=rCrash;
        lMsg:=E.ClassName+': '+E.Message;
        end;
    end;
    Inc(Counts[R]);
    if R>rRejected then
      begin
      SaveInput(I,R,lInput);
      if Verbose then
        begin
        Writeln('FAIL [',ResultNames[R],'] input ',I,': ',lMsg);
        Writeln('--- input:');
        Writeln(lInput);
        Writeln('---');
        end;
      end;
    end;
  lFailed:=False;
  For R in TResult do
    begin
    Writeln(Format('%-9s: %d',[ResultNames[R],Counts[R]]));
    if (R>rRejected) and (Counts[R]>0) then
      lFailed:=True;
    end;
  if lFailed then
    Halt(1);
end.
