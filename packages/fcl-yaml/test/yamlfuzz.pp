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

    Usage: yamlfuzz [options] <file or directory with seeds>...
      -n COUNT  number of mutated inputs (default 20000)
      -s SEED   seed of the random generator (default 1). The same seed gives the same inputs.
      -b        also insert bytes that are not valid in a YAML stream (invalid UTF-8, control characters)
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
  fpyaml.types, fpyaml.scanner, fpyaml.events, fpyaml.data, fpyaml.parser, fpyaml.writer, fpyaml.json;

Type
  TResult = (rOK,rRejected,rCrash,rMismatch,rWrite,rReparse,rSemantic,rComments,rUnstable,rJSON);

Const
  ResultNames : Array[TResult] of string
              = ('ok','rejected','crash','mismatch','write','reparse','semantic','comments','unstable','json');
  MaxSeedSize = 4000;

  Tokens : Array[0..65] of RawByteString = (
    ':', ': ', '- ', '? ', '[', ']', '{', '}', ',', '#', ' #', '&a ', '*a', '!', '!!str ', '!<x> ',
    '|', '>', '|-', '>+', '|2', '''', '"', '%', '@', '`', '\', ' ', '  ', #9, #10, #13#10, #13,
    '---', '...', #10'---'#10, #10'...'#10, '%YAML 1.2'#10, '%TAG ! tag:x,1:'#10, #$C2#$A0,
    #$E2#$98#$BA, '\u', '\x4', '\ud83d', '<<', '~', 'null', '0x', '.inf',
    '-', '?', #10#10, ' '#10, #10' ', #10'  ', #10#9, 'x', '0', '[]', '{}', '""', '''''', '!!', '&', '*', 'a: b');
  BadTokens : Array[0..7] of RawByteString = (
    #0, #$FF, #$C3, #1, #$7F, #$C2#$85, #$EF#$BB#$BF, #$ED#$A0#$80);

var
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
      lData:=YAMLFromString(aYAML,[ypoEmptyDocumentIsNull]);
    except
      on E : Exception do
        begin
        aMsg:=E.ClassName+': '+E.Message;
        if not IsYAMLError(E) then
          Exit(rCrash);
        // Aliases are only resolved by the DOM parser.
        if (lError='') and (Pos('alias',LowerCase(E.Message))=0) then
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
      lData2:=YAMLFromString(lText,[ypoEmptyDocumentIsNull]);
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
  Writeln('Usage: yamlfuzz [-n COUNT] [-s SEED] [-b] [-o DIR] [-v] <file or directory with seeds>...');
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
    else if ParamStr(I)='-v' then
      Verbose:=True
    else if (ParamStr(I)='-h') then
      Usage
    else
      AddSeeds(ParamStr(I));
    Inc(I);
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
