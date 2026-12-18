{ Tests of the GitLab REST client, the GraphQL access and the work items, against a scripted web client. }
unit tcgitlab;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Types, DateUtils, fpcunit, testregistry, fpjson, jsonparser, scriptedwebclient, gitlabclient,
  gitlabgraphql, gitlabworkitems;

Type

  { TGitLabTestCase }

  TGitLabTestCase = Class(TTestCase)
  private
    FWeb: TScriptedWebClient;
    FClient: TGitLabClient;
    FCount: Integer;
    FDone: String;
    procedure RecordDone(Sender: TObject; const aVerb, aURL: String; aStatusCode: Integer; aSeconds: Double);
    procedure CountTwo(Sender: TObject; aPage, aIndex, aCount: Integer; aObject: TJSONObject; var aContinue: Boolean);
  Protected
    procedure SetUp; override;
    procedure TearDown; override;
    // Asserts that request aIndex was "aExpected".
    procedure AssertRequest(aIndex: Integer; const aExpected: String);
    Property Web: TScriptedWebClient Read FWeb;
    Property Client: TGitLabClient Read FClient;
  end;

  { TTestRestClient }

  TTestRestClient = Class(TGitLabTestCase)
  Published
    procedure TestBearerToken;
    procedure TestQueryEncoding;
    procedure TestRetriesServerError;
    procedure TestRetryAfterOn429;
    procedure TestHttpErrorHasStatusAndBody;
    procedure TestTransportErrorAfterRetries;
    procedure TestAbortStopsRetryWait;
    procedure TestSingleResourceInvalidJSONRaises;
    procedure TestCreateResourceInvalidJSONRaises;
    procedure TestUpdateErrorMessage;
    procedure TestSudoFallback;
    procedure TestPaginationTotalPages;
    procedure TestPaginationNextPage;
    procedure TestPaginationShortPage;
    procedure TestForEachResourceStops;
    procedure TestIterations404Empty;
    procedure TestDownloadUpload;
    procedure TestRequestDoneEvent;
    procedure TestGraphQLEndpoint;
    procedure TestURLEncode;
    procedure TestParseDateTime;
  end;

  { TTestGraphQL }

  TTestGraphQL = Class(TGitLabTestCase)
  private
    FGraphQL: TGitLabWorkItems;
  Protected
    procedure SetUp; override;
    procedure TearDown; override;
  Published
    procedure TestQueryReturnsData;
    procedure TestQueryErrorsRaise;
    procedure TestParseGid;
    procedure TestFetchWorkItemsPaginates;
    procedure TestFetchWorkItemsStopsAtUpdatedAfter;
    procedure TestFetchWorkItemIds;
    procedure TestUpdateWorkItemBody;
    procedure TestUpdateWorkItemErrors;
    procedure TestFetchAssigneeIds;
    procedure TestFlattenWorkItem;
  end;

implementation

const
  CBase = 'https://gitlab.test/api/v4/';

// Returns no jitter.
function NoJitter: Double;

begin
  Result:=0.5;
end;


// Returns a GraphQL work items page with the nodes aNodes.
function WorkItemsPage(const aNodes: String; aHasNext: Boolean; const aCursor: String): String;

const
  CBools: array[Boolean] of String = ('false', 'true');
begin
  Result:='{"data":{"group":{"workItems":{"pageInfo":{"hasNextPage":'+CBools[aHasNext]+',"endCursor":"'+aCursor
    +'"},"nodes":['+aNodes+']}}}}';
end;


// Returns a minimal work item node.
function Node(aId: Integer; const aUpdatedAt: String): String;

begin
  Result:=Format('{"id":"gid://gitlab/WorkItem/%d","iid":"%d","title":"Item %d","state":"OPEN","updatedAt":"%s"}',
    [aId,aId,aId,aUpdatedAt]);
end;


{ TGitLabTestCase }

procedure TGitLabTestCase.SetUp;

var
  lConfig: TGitlabConfig;
  lPolicy: TGitLabRetryPolicy;
begin
  lConfig.Reset;
  lConfig.BaseURL:=CBase;
  lConfig.APIkey:='secret';
  FWeb:=TScriptedWebClient.Create(Nil);
  FClient:=TGitLabClient.Create(lConfig,FWeb,True);
  lPolicy.Reset;
  lPolicy.BackoffBase:=0.001;
  lPolicy.MaxBackoff:=0.01;
  FClient.RetryPolicy:=lPolicy;
  FClient.RandomFunc:=@NoJitter;
end;


procedure TGitLabTestCase.TearDown;

begin
  FreeAndNil(FClient);
  FWeb:=Nil;
end;


procedure TGitLabTestCase.AssertRequest(aIndex: Integer; const aExpected: String);

begin
  AssertTrue(Format('request %d exists',[aIndex]),aIndex<Web.Requests.Count);
  AssertEquals(Format('request %d',[aIndex]),aExpected,Web.Requests[aIndex]);
end;


procedure TGitLabTestCase.RecordDone(Sender: TObject; const aVerb, aURL: String; aStatusCode: Integer;
  aSeconds: Double);

begin
  FDone:=FDone+Format('%s %s %d;',[aVerb,aURL,aStatusCode]);
end;


procedure TGitLabTestCase.CountTwo(Sender: TObject; aPage, aIndex, aCount: Integer; aObject: TJSONObject;
  var aContinue: Boolean);

begin
  Inc(FCount);
  aContinue:=FCount<2;
end;


{ TTestRestClient }

procedure TTestRestClient.TestBearerToken;

var
  lObj: TJSONObject;
begin
  Web.Enqueue(200,'{"id":1}',[]);
  lObj:=Client.GetCurrentUser;
  lObj.Free;
  AssertTrue('Authorization header sent',Pos('Authorization: Bearer secret',Web.RequestHeaders[0])>0);
  AssertRequest(0,'GET '+CBase+'user');
end;


procedure TTestRestClient.TestQueryEncoding;

var
  lObj: TJSONObject;
begin
  Web.Enqueue(200,'{"id":1}',[]);
  lObj:=Client.GetSingleResource('projects',['search','a b&c']);
  lObj.Free;
  AssertRequest(0,'GET '+CBase+'projects?search=a%20b%26c');
end;


procedure TTestRestClient.TestRetriesServerError;

var
  lObj: TJSONObject;
begin
  Web.Enqueue(502,'bad gateway',[]);
  Web.Enqueue(200,'{"id":7}',[]);
  lObj:=Client.GetSingleResource('user',[]);
  try
    AssertEquals('second answer returned',7,lObj.Get('id',0));
  finally
    lObj.Free;
  end;
  AssertEquals('two requests sent',2,Web.Requests.Count);
end;


procedure TTestRestClient.TestRetryAfterOn429;

var
  lObj: TJSONObject;
begin
  Web.Enqueue(429,'',['Retry-After: 0']);
  Web.Enqueue(503,'',['Retry-After: 0.01']);
  Web.Enqueue(200,'{"id":7}',[]);
  lObj:=Client.GetSingleResource('user',[]);
  lObj.Free;
  AssertEquals('three requests sent',3,Web.Requests.Count);
end;


procedure TTestRestClient.TestHttpErrorHasStatusAndBody;

begin
  Web.Enqueue(404,'{"message":"404 Not found"}',[]);
  try
    Client.GetSingleResource('projects/9',[]).Free;
    Fail('EGitLabHttpError expected');
  except
    on E: EGitLabHttpError do
      begin
      AssertEquals('status',404,E.StatusCode);
      AssertEquals('body','{"message":"404 Not found"}',E.Body);
      AssertEquals('URL',CBase+'projects/9',E.URL);
      end;
  end;
  AssertEquals('404 is not retried',1,Web.Requests.Count);
end;


procedure TTestRestClient.TestTransportErrorAfterRetries;

var
  lIndex: Integer;
begin
  for lIndex:=0 to 3 do
    Web.Enqueue(0,'',[]);
  try
    Client.GetSingleResource('user',[]).Free;
    Fail('EGitLabTransportError expected');
  except
    on E: EGitLabTransportError do
      AssertTrue('message names the failure',Pos('Connection refused',E.Message)>0);
  end;
  AssertEquals('first attempt plus three retries',4,Web.Requests.Count);
end;


procedure TTestRestClient.TestAbortStopsRetryWait;

var
  lPolicy: TGitLabRetryPolicy;
begin
  lPolicy:=Client.RetryPolicy;
  lPolicy.BackoffBase:=30;
  lPolicy.MaxBackoff:=30;
  Client.RetryPolicy:=lPolicy;
  Web.Enqueue(500,'',[]);
  Client.Abort;
  try
    Client.GetSingleResource('user',[]).Free;
    Fail('EGitLabAborted expected');
  except
    on E: EGitLabAborted do
      ;
  end;
  AssertEquals('no retry after abort',1,Web.Requests.Count);
end;


procedure TTestRestClient.TestSingleResourceInvalidJSONRaises;

begin
  Web.Enqueue(200,'[1,2]',[]);
  try
    Client.GetSingleResource('user',[]).Free;
    Fail('EGitLab expected for an array answer');
  except
    on E: EGitLab do
      AssertTrue('message names the resource',Pos('user',E.Message)>0);
  end;
end;


procedure TTestRestClient.TestCreateResourceInvalidJSONRaises;

var
  lBody: TJSONObject;
begin
  Web.Enqueue(201,'not json',[]);
  lBody:=TJSONObject.Create(['title','x']);
  try
    try
      Client.CreateResourceObject('projects/1/issues',lBody).Free;
      Fail('Exception expected for an invalid answer');
    except
      on E: Exception do
        AssertTrue('message names the create',Pos('Create of projects/1/issues',E.Message)>0);
    end;
  finally
    lBody.Free;
  end;
  AssertEquals('body sent','{ "title" : "x" }',Web.RequestBodies[0]);
end;


procedure TTestRestClient.TestUpdateErrorMessage;

var
  lBody: TJSONObject;
begin
  Web.Enqueue(200,'[]',[]);
  lBody:=TJSONObject.Create(['title','x']);
  try
    try
      Client.UpdateResourceObject('projects/1/issues/2',lBody).Free;
      Fail('Exception expected for an array answer');
    except
      on E: Exception do
        AssertTrue('message names the update',Pos('Update of projects/1/issues/2',E.Message)>0);
    end;
  finally
    lBody.Free;
  end;
  AssertRequest(0,'PUT '+CBase+'projects/1/issues/2');
end;


procedure TTestRestClient.TestSudoFallback;

begin
  Client.Sudo:='alice';
  Web.Enqueue(403,'{"message":"403 Forbidden"}',[]);
  Web.Enqueue(204,'',[]);
  Client.DeleteResource('projects/1/issues/2');
  AssertRequest(0,'DELETE '+CBase+'projects/1/issues/2?sudo=alice');
  AssertRequest(1,'DELETE '+CBase+'projects/1/issues/2');
  AssertEquals('sudo cleared','',Client.Sudo);
end;


procedure TTestRestClient.TestPaginationTotalPages;

var
  lList: TJSONArray;
begin
  Web.Enqueue(200,'[{"id":1},{"id":2}]',['X-Total-Pages: 2']);
  Web.Enqueue(200,'[{"id":3}]',['X-Total-Pages: 2']);
  lList:=Client.GetAllResources('groups',['all_available','true']);
  try
    AssertEquals('items of both pages',3,lList.Count);
  finally
    lList.Free;
  end;
  AssertRequest(0,'GET '+CBase+'groups?per_page=100&page=1&all_available=true');
  AssertRequest(1,'GET '+CBase+'groups?per_page=100&page=2&all_available=true');
  AssertEquals('stops after the last page',2,Web.Requests.Count);
end;


procedure TTestRestClient.TestPaginationNextPage;

var
  lList: TJSONArray;
begin
  Web.Enqueue(200,'[{"id":1}]',['X-Next-Page: 2']);
  Web.Enqueue(200,'[{"id":2}]',['X-Next-Page: ']);
  lList:=Client.GetAllResources('groups',[]);
  try
    AssertEquals('items of both pages',2,lList.Count);
  finally
    lList.Free;
  end;
  AssertEquals('an empty x-next-page ends the list',2,Web.Requests.Count);
end;


procedure TTestRestClient.TestPaginationShortPage;

var
  lList: TJSONArray;
begin
  Client.PageSize:=2;
  Web.Enqueue(200,'[{"id":1},{"id":2}]',[]);
  Web.Enqueue(200,'[{"id":3}]',[]);
  lList:=Client.GetAllResources('groups',[]);
  try
    AssertEquals('items of both pages',3,lList.Count);
  finally
    lList.Free;
  end;
  AssertEquals('a page shorter than the page size ends the list',2,Web.Requests.Count);
end;


procedure TTestRestClient.TestForEachResourceStops;

begin
  Web.Enqueue(200,'[{"id":1},{"id":2},{"id":3}]',['X-Total-Pages: 3']);
  FCount:=0;
  AssertEquals('items passed',2,Client.ForEachResource('todos',[],@CountTwo));
  AssertEquals('no further page fetched',1,Web.Requests.Count);
end;


procedure TTestRestClient.TestIterations404Empty;

var
  lList: TJSONArray;
begin
  Web.Enqueue(404,'{"message":"404 Not Found"}',[]);
  lList:=Client.GetGroupIterations('my/group');
  try
    AssertEquals('no iterations',0,lList.Count);
  finally
    lList.Free;
  end;
  AssertRequest(0,'GET '+CBase+'groups/my%2Fgroup/iterations?per_page=100&page=1&state=all');
end;


procedure TTestRestClient.TestDownloadUpload;

var
  lDest: TStringStream;
  lType: String;
begin
  Web.Enqueue(200,'PNGDATA',['Content-Type: image/png']);
  lDest:=TStringStream.Create('');
  try
    Client.DownloadUpload(guoProject,'12','abc123','shot 1.png',lDest,lType);
    AssertEquals('bytes','PNGDATA',lDest.DataString);
  finally
    lDest.Free;
  end;
  AssertEquals('content type','image/png',lType);
  AssertRequest(0,'GET '+CBase+'projects/12/uploads/abc123/shot%201.png');
end;


procedure TTestRestClient.TestRequestDoneEvent;

begin
  FDone:='';
  Client.OnRequestDone:=@RecordDone;
  Web.Enqueue(0,'',[]);
  Web.Enqueue(204,'',[]);
  Client.DeleteResource('x');
  AssertEquals('one event per attempt, 0 without an answer','DELETE '+CBase+'x 0;DELETE '+CBase+'x 204;',FDone);
end;


procedure TTestRestClient.TestGraphQLEndpoint;

var
  lConfig: TGitlabConfig;
begin
  lConfig.Reset;
  AssertEquals('gitlab.com','https://gitlab.com/api/graphql',lConfig.GraphQLEndpoint);
  lConfig.BaseURL:='https://git.example.org/gitlab/api/v4';
  AssertEquals('without trailing slash','https://git.example.org/gitlab/api/graphql',lConfig.GraphQLEndpoint);
  lConfig.GraphQLURL:='https://other/graphql';
  AssertEquals('explicit','https://other/graphql',lConfig.GraphQLEndpoint);
end;


procedure TTestRestClient.TestURLEncode;

begin
  AssertEquals('reserved characters','a%2Fb%20c',GitLabURLEncode('a/b c'));
  AssertEquals('unreserved characters','A-z_0.9~',GitLabURLEncode('A-z_0.9~'));
end;


procedure TTestRestClient.TestParseDateTime;

var
  lValue: TDateTime;
begin
  AssertTrue('offset parsed',TryParseGitLabDateTime('2025-06-11T14:30:00.123+02:00',lValue));
  AssertEquals('converted to UTC','2025-06-11T12:30:00.123Z',FormatDateTime('yyyy-mm-dd"T"hh:nn:ss.zzz"Z"',lValue));
  AssertTrue('date only',TryParseGitLabDateTime('2025-06-11',lValue));
  AssertEquals('midnight',EncodeDate(2025,6,11),lValue);
  AssertFalse('garbage refused',TryParseGitLabDateTime('2025-13-01',lValue));
  AssertEquals('format','2025-06-11T12:00:00Z',FormatGitLabDateTime(EncodeDateTime(2025,6,11,12,0,0,0)));
end;


{ TTestGraphQL }

procedure TTestGraphQL.SetUp;

begin
  inherited SetUp;
  FGraphQL:=TGitLabWorkItems.Create(Client);
end;


procedure TTestGraphQL.TearDown;

begin
  FreeAndNil(FGraphQL);
  inherited TearDown;
end;


procedure TTestGraphQL.TestQueryReturnsData;

var
  lData: TJSONObject;
begin
  Web.Enqueue(200,'{"data":{"currentUser":{"username":"bob"}}}',[]);
  lData:=FGraphQL.Query('query { currentUser { username } }',TJSONObject.Create(['a',1]));
  try
    AssertEquals('data member','bob',lData.FindPath('currentUser.username').AsString);
  finally
    lData.Free;
  end;
  AssertRequest(0,'POST https://gitlab.test/api/graphql');
  AssertTrue('variables sent',Pos('"variables" : { "a" : 1 }',Web.RequestBodies[0])>0);
end;


procedure TTestGraphQL.TestQueryErrorsRaise;

begin
  Web.Enqueue(200,'{"errors":[{"message":"Field x does not exist"},{"message":"second"}]}',[]);
  try
    FGraphQL.Query('query { x }',Nil).Free;
    Fail('EGitLabGraphQLError expected');
  except
    on E: EGitLabGraphQLError do
      AssertTrue('messages joined',Pos('Field x does not exist; second',E.Message)>0);
  end;
end;


procedure TTestGraphQL.TestParseGid;

var
  lId: Int64;
begin
  AssertTrue('numeric tail',ParseGid('gid://gitlab/Issue/42',lId));
  AssertEquals('id',42,lId);
  AssertFalse('no numeric tail',ParseGid('gid://gitlab/Issue/x',lId));
  AssertEquals('global id','gid://gitlab/Label/5',GlobalId('Label',5));
end;


procedure TTestGraphQL.TestFetchWorkItemsPaginates;

var
  lList: TJSONArray;
begin
  Web.Enqueue(200,WorkItemsPage(Node(1,'2025-06-10T00:00:00Z'),True,'CUR1'),[]);
  Web.Enqueue(200,WorkItemsPage(Node(2,'2025-06-09T00:00:00Z'),False,''),[]);
  lList:=FGraphQL.FetchWorkItems(wisGroup,'my/group');
  try
    AssertEquals('items of both pages',2,lList.Count);
    AssertEquals('flattened id',2,lList.Objects[1].Get('id',0));
  finally
    lList.Free;
  end;
  AssertTrue('first page without cursor',Pos('"cursor" : null',Web.RequestBodies[0])>0);
  AssertTrue('second page with cursor',Pos('"cursor" : "CUR1"',Web.RequestBodies[1])>0);
  AssertTrue('full path sent',Pos('"fullPath" : "my/group"',Web.RequestBodies[0])>0);
end;


procedure TTestGraphQL.TestFetchWorkItemsStopsAtUpdatedAfter;

var
  lList: TJSONArray;
begin
  Web.Enqueue(200,WorkItemsPage(Node(1,'2025-06-10T00:00:00Z')+','+Node(2,'2025-06-01T00:00:00Z'),True,'CUR1'),[]);
  lList:=FGraphQL.FetchWorkItems(wisGroup,'g',EncodeDate(2025,6,5));
  try
    AssertEquals('only the recent item',1,lList.Count);
  finally
    lList.Free;
  end;
  AssertEquals('no second page',1,Web.Requests.Count);
end;


procedure TTestGraphQL.TestFetchWorkItemIds;

var
  lIds: TInt64DynArray;
begin
  Web.Enqueue(200,'{"data":{"project":{"workItems":{"pageInfo":{"hasNextPage":false},'
    +'"nodes":[{"id":"gid://gitlab/WorkItem/5"},{"id":"gid://gitlab/WorkItem/6"}]}}}}',[]);
  lIds:=FGraphQL.FetchWorkItemIds(wisProject,'g/p');
  AssertEquals('two ids',2,Length(lIds));
  AssertEquals('second id',6,lIds[1]);
end;


procedure TTestGraphQL.TestUpdateWorkItemBody;

var
  lItem: TJSONObject;
begin
  Web.Enqueue(200,'{"data":{"workItemUpdate":{"errors":[],"workItem":'+Node(9,'2025-06-10T00:00:00Z')+'}}}',[]);
  lItem:=FGraphQL.UpdateWorkItem(9,'In progress',[3],[4],[]);
  try
    AssertEquals('flattened item',9,lItem.Get('id',0));
  finally
    lItem.Free;
  end;
  AssertTrue('status',Pos('"statusWidget" : { "name" : "In progress" }',Web.RequestBodies[0])>0);
  AssertTrue('labels',Pos('"addLabelIds" : ["gid://gitlab/Label/3"], "removeLabelIds" : ["gid://gitlab/Label/4"]',
    Web.RequestBodies[0])>0);
  AssertTrue('assignees untouched',Pos('assigneesWidget',Web.RequestBodies[0])=0);
end;


procedure TTestGraphQL.TestUpdateWorkItemErrors;

begin
  Web.Enqueue(200,'{"data":{"workItemUpdate":{"errors":["Status not allowed"],"workItem":null}}}',[]);
  try
    FGraphQL.UpdateWorkItem(9,'Bogus',[],[],[]).Free;
    Fail('EGitLabGraphQLError expected');
  except
    on E: EGitLabGraphQLError do
      AssertEquals('payload error','Status not allowed',E.Message);
  end;
end;


procedure TTestGraphQL.TestFetchAssigneeIds;

var
  lIds: TInt64DynArray;
begin
  Web.Enqueue(200,'{"data":{"workItem":{"widgets":[{},{"assignees":{"nodes":[{"id":"gid://gitlab/User/11"}]}}]}}}',[]);
  lIds:=FGraphQL.FetchAssigneeIds(9);
  AssertEquals('one assignee',1,Length(lIds));
  AssertEquals('user id',11,lIds[0]);
end;


procedure TTestGraphQL.TestFlattenWorkItem;

var
  lNode, lFlat: TJSONObject;
begin
  lNode:=TJSONObject(GetJSON('{"id":"gid://gitlab/WorkItem/3","iid":"4","state":"OPEN","author":{"username":"carol"},'
    +'"workItemType":{"name":"Task"},"namespace":{"fullPath":"g/p"},"widgets":['
    +'{"type":"LABELS","labels":{"nodes":[{"id":"gid://gitlab/Label/8","title":"bug","color":""}]}},'
    +'{"type":"HIERARCHY","parent":{"id":"gid://gitlab/WorkItem/70","iid":"2","workItemType":{"name":"Epic"},'
    +'"namespace":{"name":"G"}}},{"type":"ASSIGNEES","assignees":{"nodes":[{"username":"alice"}]}}]}'));
  lFlat:=FlattenWorkItem(lNode);
  try
    AssertEquals('state','opened',lFlat.Get('state',''));
    AssertEquals('type','task',lFlat.Get('work_item_type',''));
    AssertEquals('author','carol',lFlat.FindPath('author.username').AsString);
    AssertEquals('project','g/p',lFlat.FindPath('project.path_with_namespace').AsString);
    AssertEquals('label default color','#808080',lFlat.FindPath('labels[0].color').AsString);
    AssertEquals('label id',8,lFlat.FindPath('labels[0].id').AsInteger);
    AssertEquals('epic id',70,lFlat.Get('epic_id',0));
    AssertEquals('epic group','G',lFlat.Get('epic_group_name',''));
    AssertEquals('assignee','alice',lFlat.FindPath('assignees[0].username').AsString);
  finally
    lFlat.Free;
    lNode.Free;
  end;
end;


initialization
  RegisterTests([TTestRestClient, TTestGraphQL]);
end.
