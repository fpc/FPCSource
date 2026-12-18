{ This file is part of the Free Component Library (FCL).
  Copyright (c) 2026 by the Free Pascal development team.
  GraphQL access to GitLab: queries, cursor pagination and global ids.
  See the file COPYING.FPC, included in this distribution, for details about the copyright. }
{$IFNDEF FPC_DOTTEDUNITS}
unit gitlabgraphql;
{$ENDIF FPC_DOTTEDUNITS}

{$mode ObjFPC}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, FpJson.Data, Api.Gitlab.Client;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, fpjson, gitlabclient;
{$ENDIF FPC_DOTTEDUNITS}

Type
  EGitLabGraphQLError = Class(EGitLab);

  TGraphQLNodeCallback = procedure (Sender : TObject; aNode : TJSONObject; var aContinue : Boolean) of object;

  { TGitLabGraphQL
    Sends GraphQL documents through a TGitLabClient, with its token, rate limit and retries.
    Not thread-safe: use it from the thread that owns the client. }

  TGitLabGraphQL = Class(TObject)
  private
    FClient: TGitLabClient;
  Public
    // Creates the GraphQL access over aClient, which the caller keeps and frees.
    Constructor Create(aClient : TGitLabClient);
    // Posts aQuery with aVariables (freed by the call, may be nil) and returns the data object; the caller frees it.
    // Raises EGitLabGraphQLError when the answer has errors.
    Function Query(const aQuery : String; aVariables : TJSONObject) : TJSONObject;
    // Runs a paginated query and calls aCallback for each node of the connection at aConnectionPath, such as
    // 'group.workItems', until aCallback clears aContinue or the last page; returns the number of nodes passed.
    // The query takes its cursor in the variable $cursor and selects pageInfo { endCursor hasNextPage } and nodes.
    // aVariables is freed by the call. A missing connection ends the enumeration with a warning.
    Function ForEachNode(const aQuery : String; aVariables : TJSONObject; const aConnectionPath : String;
      aCallback : TGraphQLNodeCallback) : Integer;
    // Client sending the requests.
    Property Client : TGitLabClient Read FClient;
  end;

// Parses a global id such as gid://gitlab/Issue/42; returns False when it has no numeric tail.
function ParseGid(const aGid: String; out aId: Int64): Boolean;
// Returns the global id gid://gitlab/<aModel>/<aId>.
function GlobalId(const aModel: String; aId: Int64): String;
// Returns the global ids of aIds as a JSON array of strings.
function GlobalIds(const aModel: String; const aIds: array of Int64): TJSONArray;
// Joins the messages of a GraphQL errors array with '; '.
function GraphQLErrorMessages(aErrors: TJSONArray): String;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  FpJson.Parser;
{$ELSE FPC_DOTTEDUNITS}
uses
  jsonparser;
{$ENDIF FPC_DOTTEDUNITS}

function ParseGid(const aGid: String; out aId: Int64): Boolean;

var
  lPos: Integer;
begin
  aId:=0;
  lPos:=LastDelimiter('/',aGid);
  Result:=(aGid<>'') and TryStrToInt64(Copy(aGid,lPos+1,MaxInt),aId);
end;


function GlobalId(const aModel: String; aId: Int64): String;

begin
  Result:='gid://gitlab/'+aModel+'/'+IntToStr(aId);
end;


function GlobalIds(const aModel: String; const aIds: array of Int64): TJSONArray;

var
  lIndex: Integer;
begin
  Result:=TJSONArray.Create;
  for lIndex:=0 to High(aIds) do
    Result.Add(GlobalId(aModel,aIds[lIndex]));
end;


function GraphQLErrorMessages(aErrors: TJSONArray): String;

var
  lIndex: Integer;
  lItem: TJSONData;
  lText: String;
begin
  Result:='';
  for lIndex:=0 to aErrors.Count-1 do
    begin
    lItem:=aErrors.Items[lIndex];
    if lItem.JSONType=jtObject then
      lText:=TJSONObject(lItem).Get('message',lItem.AsJSON)
    else if lItem.JSONType=jtString then
      lText:=lItem.AsString
    else
      lText:=lItem.AsJSON;
    if Result<>'' then
      Result:=Result+'; ';
    Result:=Result+lText;
    end;
end;


// Returns the member aKey of aObject when it is an object, else nil.
function ObjectMember(aObject: TJSONObject; const aKey: String): TJSONObject;

var
  lData: TJSONData;
begin
  Result:=Nil;
  if aObject=Nil then
    Exit;
  lData:=aObject.Find(aKey);
  if (lData<>Nil) and (lData.JSONType=jtObject) then
    Result:=TJSONObject(lData);
end;


{ TGitLabGraphQL }

constructor TGitLabGraphQL.Create(aClient: TGitLabClient);

begin
  inherited Create;
  FClient:=aClient;
end;


function TGitLabGraphQL.Query(const aQuery: String; aVariables: TJSONObject): TJSONObject;

var
  lBody: TJSONObject;
  lSrc: TStringStream;
  lDest: TMemoryStream;
  lRoot: TJSONData;
  lErrors: TJSONData;
  lText: String;
begin
  lBody:=TJSONObject.Create;
  try
    lBody.Add('query',aQuery);
    if Assigned(aVariables) then
      lBody.Add('variables',aVariables)
    else
      lBody.Add('variables',TJSONObject.Create);
    aVariables:=Nil;
    lText:=lBody.AsJSON;
  finally
    lBody.Free;
    aVariables.Free;
  end;
  lRoot:=Nil;
  lSrc:=TStringStream.Create(lText);
  lDest:=TMemoryStream.Create;
  try
    FClient.Execute('POST',FClient.Config.GraphQLEndpoint,lSrc,lDest,'application/json');
    try
      lRoot:=GetJSON(lDest);
    except
      on E: Exception do
        Raise EGitLabGraphQLError.Create('Invalid GraphQL answer: '+E.Message);
    end;
  finally
    lDest.Free;
    lSrc.Free;
  end;
  try
    if not (lRoot is TJSONObject) then
      Raise EGitLabGraphQLError.Create('GraphQL answer is not an object');
    lErrors:=TJSONObject(lRoot).Find('errors');
    if (lErrors<>Nil) and (lErrors.JSONType=jtArray) and (lErrors.Count>0) then
      begin
      FClient.Log(gllError,'GraphQL errors: '+TJSONArray(lErrors).AsJSON);
      Raise EGitLabGraphQLError.Create('GraphQL errors: '+GraphQLErrorMessages(TJSONArray(lErrors)));
      end;
    if ObjectMember(TJSONObject(lRoot),'data')=Nil then
      Result:=TJSONObject.Create
    else
      Result:=TJSONObject(TJSONObject(lRoot).Extract('data'));
  finally
    lRoot.Free;
  end;
end;


function TGitLabGraphQL.ForEachNode(const aQuery: String; aVariables: TJSONObject; const aConnectionPath: String;
  aCallback: TGraphQLNodeCallback): Integer;

var
  lPath: TStringArray;
  lData, lConnection, lPageInfo: TJSONObject;
  lNodes, lPageData: TJSONData;
  lVariables: TJSONObject;
  lIndex: Integer;
  lContinue: Boolean;
begin
  Result:=0;
  lPath:=aConnectionPath.Split(['.']);
  if not Assigned(aVariables) then
    aVariables:=TJSONObject.Create;
  try
    if aVariables.IndexOfName('cursor')<0 then
      aVariables.Add('cursor',TJSONNull.Create);
    lContinue:=True;
    while lContinue do
      begin
      lVariables:=TJSONObject(aVariables.Clone);
      lData:=Query(aQuery,lVariables);
      try
        lConnection:=lData;
        for lIndex:=0 to High(lPath) do
          lConnection:=ObjectMember(lConnection,lPath[lIndex]);
        if lConnection=Nil then
          begin
          FClient.Log(gllWarning,Format('GraphQL answer has no %s',[aConnectionPath]));
          Break;
          end;
        lNodes:=lConnection.Find('nodes');
        if (lNodes<>Nil) and (lNodes.JSONType=jtArray) then
          for lIndex:=0 to lNodes.Count-1 do
            begin
            if lNodes.Items[lIndex].JSONType<>jtObject then
              Continue;
            Inc(Result);
            aCallback(Self,TJSONObject(lNodes.Items[lIndex]),lContinue);
            if not lContinue then
              Break;
            end;
        lPageInfo:=ObjectMember(lConnection,'pageInfo');
        if lContinue then
          lContinue:=(lPageInfo<>Nil) and lPageInfo.Get('hasNextPage',False);
        if lContinue then
          begin
          lPageData:=lPageInfo.Find('endCursor');
          if (lPageData=Nil) or (lPageData.JSONType<>jtString) then
            Break;
          aVariables.Delete('cursor');
          aVariables.Add('cursor',lPageData.AsString);
          end;
      finally
        lData.Free;
      end;
      end;
  finally
    aVariables.Free;
  end;
end;

end.
