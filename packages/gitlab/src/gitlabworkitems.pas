{ This file is part of the Free Component Library (FCL).
  Copyright (c) 2026 by the Free Pascal development team.
  GitLab work items (issues, tasks, epics) over GraphQL, flattened to the REST issue shape.
  See the file COPYING.FPC, included in this distribution, for details about the copyright. }
{$IFNDEF FPC_DOTTEDUNITS}
unit gitlabworkitems;
{$ENDIF FPC_DOTTEDUNITS}

{$mode ObjFPC}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Types, FpJson.Data, Api.Gitlab.Client, Api.Gitlab.GraphQL;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, Types, fpjson, gitlabclient, gitlabgraphql;
{$ENDIF FPC_DOTTEDUNITS}

Type
  TWorkItemScope = (wisGroup, wisProject);

Const
  DefaultWorkItemTypes = 'ISSUE, TASK';

  // Fields of an issue or task read by FlattenWorkItem.
  WorkItemFields =
    '        id' + LineEnding +
    '        author { username }' + LineEnding +
    '        iid' + LineEnding +
    '        title' + LineEnding +
    '        state' + LineEnding +
    '        webUrl' + LineEnding +
    '        createdAt' + LineEnding +
    '        updatedAt' + LineEnding +
    '        closedAt' + LineEnding +
    '        workItemType { name }' + LineEnding +
    '        namespace { name fullPath }' + LineEnding +
    '        widgets {' + LineEnding +
    '          type' + LineEnding +
    '          ... on WorkItemWidgetDescription { description }' + LineEnding +
    '          ... on WorkItemWidgetStatus {' + LineEnding +
    '            status { id name color iconName }' + LineEnding +
    '          }' + LineEnding +
    '          ... on WorkItemWidgetLabels {' + LineEnding +
    '            labels { nodes { id title color } }' + LineEnding +
    '          }' + LineEnding +
    '          ... on WorkItemWidgetMilestone {' + LineEnding +
    '            milestone { id iid title }' + LineEnding +
    '          }' + LineEnding +
    '          ... on WorkItemWidgetIteration {' + LineEnding +
    '            iteration { id title startDate dueDate }' + LineEnding +
    '          }' + LineEnding +
    '          ... on WorkItemWidgetHierarchy {' + LineEnding +
    '            parent {' + LineEnding +
    '              id' + LineEnding +
    '              iid' + LineEnding +
    '              workItemType { name }' + LineEnding +
    '              namespace { name fullPath }' + LineEnding +
    '            }' + LineEnding +
    '          }' + LineEnding +
    '          ... on WorkItemWidgetWeight { weight }' + LineEnding +
    '          ... on WorkItemWidgetAssignees {' + LineEnding +
    '            assignees { nodes { username } }' + LineEnding +
    '          }' + LineEnding +
    '        }' + LineEnding;

  // Fields of an epic read by FlattenWorkItem.
  EpicFields =
    '        id' + LineEnding +
    '        iid' + LineEnding +
    '        title' + LineEnding +
    '        state' + LineEnding +
    '        webUrl' + LineEnding +
    '        createdAt' + LineEnding +
    '        updatedAt' + LineEnding +
    '        closedAt' + LineEnding +
    '        workItemType { name }' + LineEnding +
    '        namespace { name fullPath }' + LineEnding +
    '        widgets {' + LineEnding +
    '          type' + LineEnding +
    '          ... on WorkItemWidgetDescription { description }' + LineEnding +
    '          ... on WorkItemWidgetStartAndDueDate { startDate dueDate }' + LineEnding +
    '        }' + LineEnding;

  // Fields of the slim id query.
  WorkItemIdFields = '        id' + LineEnding;

Type

  { TGitLabWorkItems
    Reads and updates work items through GraphQL. Status, iterations, weights and epics need a GitLab tier
    that has them (Premium or Ultimate for epics, iterations and custom statuses).
    Not thread-safe: use it from the thread that owns the client. }

  TGitLabWorkItems = Class(TGitLabGraphQL)
  private
    FItems: TJSONArray;
    FIds: TInt64DynArray;
    FUpdatedAfter: TDateTime;
    procedure CollectItem(Sender: TObject; aNode: TJSONObject; var aContinue: Boolean);
    procedure CollectId(Sender: TObject; aNode: TJSONObject; var aContinue: Boolean);
    // Runs aQuery on aFullPath and returns the flattened nodes, stopping at items updated before aUpdatedAfter.
    function CollectItems(const aQuery: String; aScope: TWorkItemScope; const aFullPath: String;
      aUpdatedAfter: TDateTime): TJSONArray;
  Public
    // Returns the work items of aTypes in a group (with its subgroups) or a project, flattened, last updated first.
    // When aUpdatedAfter > 0 (UTC) the enumeration stops at the first item updated before it.
    Function FetchWorkItems(aScope: TWorkItemScope; const aFullPath: String; aUpdatedAfter: TDateTime = 0;
      const aTypes: String = DefaultWorkItemTypes): TJSONArray;
    // Returns the epics of a group and its subgroups, flattened, last updated first.
    Function FetchEpics(const aGroupFullPath: String; aUpdatedAfter: TDateTime = 0): TJSONArray;
    // Returns the ids of every work item of aTypes in a group or project.
    Function FetchWorkItemIds(aScope: TWorkItemScope; const aFullPath: String;
      const aTypes: String = DefaultWorkItemTypes): TInt64DynArray;
    // Sets the status (when aStatusName is not empty), adds and removes labels and, when aAssigneeIds is not
    // empty or aSetAssignees, replaces the assignees of work item aId; returns the updated item flattened.
    // Raises EGitLabGraphQLError with GitLab's messages when the change is refused.
    Function UpdateWorkItem(aId: Int64; const aStatusName: String; const aAddLabelIds, aRemoveLabelIds,
      aAssigneeIds: array of Int64; aSetAssignees: Boolean = False): TJSONObject;
    // Returns the user ids of the assignees of work item aId.
    Function FetchAssigneeIds(aId: Int64): TInt64DynArray;
  end;

// Returns a paginated workItems query of aTypes selecting aFields, for a group (with subgroups) or a project.
function WorkItemsQuery(aScope: TWorkItemScope; const aTypes: String = DefaultWorkItemTypes;
  const aFields: String = WorkItemFields; aLastUpdatedFirst: Boolean = True): String;
// Returns the UpdateWorkItem mutation, answering the item with WorkItemFields.
function UpdateWorkItemMutation: String;
// Flattens a GraphQL WorkItem node into the REST issue shape: id and iid as numbers, state opened or closed,
// labels as [{id,name,color}], assignees as [{username}], author as {username}, project as {name,
// path_with_namespace}, plus work_item_status, work_item_type, milestone, iteration, epic_id, epic_iid,
// epic_group_name, weight, description, start_date and end_date when present. The caller frees the result.
function FlattenWorkItem(aNode: TJSONObject): TJSONObject;

implementation

const
  CScopeNames: array[TWorkItemScope] of String = ('group', 'project');

  CAssigneesQuery =
    'query WorkItemAssignees($id: WorkItemID!) {' + LineEnding +
    '  workItem(id: $id) {' + LineEnding +
    '    widgets {' + LineEnding +
    '      ... on WorkItemWidgetAssignees { assignees { nodes { id } } }' + LineEnding +
    '    }' + LineEnding +
    '  }' + LineEnding +
    '}';

// Returns the string member aKey, or aDefault when absent or not a string.
function GetStr(aObject: TJSONObject; const aKey: String; const aDefault: String = ''): String;

var
  lData: TJSONData;
begin
  Result:=aDefault;
  if aObject=Nil then
    Exit;
  lData:=aObject.Find(aKey);
  if (lData<>Nil) and (lData.JSONType=jtString) then
    Result:=lData.AsString;
end;


// Returns the object member aKey, or nil when absent or not an object.
function GetObj(aObject: TJSONObject; const aKey: String): TJSONObject;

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


// Returns the array member aKey, or nil when absent or not an array.
function GetArr(aObject: TJSONObject; const aKey: String): TJSONArray;

var
  lData: TJSONData;
begin
  Result:=Nil;
  if aObject=Nil then
    Exit;
  lData:=aObject.Find(aKey);
  if (lData<>Nil) and (lData.JSONType=jtArray) then
    Result:=TJSONArray(lData);
end;


// Reads aKey as an integer from a whole number or a numeric string.
function TryGetInt(aObject: TJSONObject; const aKey: String; out aValue: Int64): Boolean;

var
  lData: TJSONData;
begin
  aValue:=0;
  Result:=False;
  if aObject=Nil then
    Exit;
  lData:=aObject.Find(aKey);
  if lData=Nil then
    Exit;
  case lData.JSONType of
    jtNumber:
      begin
      if TJSONNumber(lData).NumberType=ntFloat then
        begin
        if Frac(lData.AsFloat)<>0 then
          Exit;
        aValue:=Trunc(lData.AsFloat);
        end
      else
        aValue:=lData.AsInt64;
      Result:=True;
      end;
    jtString:
      Result:=TryStrToInt64(lData.AsString,aValue);
  else
    Result:=False;
  end;
end;


// Returns a copy of member aKey, or a JSON null when it is absent.
function CopyOrNull(aObject: TJSONObject; const aKey: String): TJSONData;

var
  lData: TJSONData;
begin
  lData:=Nil;
  if aObject<>Nil then
    lData:=aObject.Find(aKey);
  if lData=Nil then
    Result:=TJSONNull.Create
  else
    Result:=lData.Clone;
end;


// Returns the global id tail of member aKey as a number, or a JSON null.
function GidOrNull(aObject: TJSONObject; const aKey: String): TJSONData;

var
  lId: Int64;
begin
  if ParseGid(GetStr(aObject,aKey),lId) then
    Result:=TJSONInt64Number.Create(lId)
  else
    Result:=TJSONNull.Create;
end;


// Returns member aKey as an integer, or a JSON null.
function IntOrNull(aObject: TJSONObject; const aKey: String): TJSONData;

var
  lValue: Int64;
begin
  if TryGetInt(aObject,aKey,lValue) then
    Result:=TJSONInt64Number.Create(lValue)
  else
    Result:=TJSONNull.Create;
end;


// Returns aValue as a JSON string, or a JSON null when empty.
function StrOrNull(const aValue: String): TJSONData;

begin
  if aValue='' then
    Result:=TJSONNull.Create
  else
    Result:=TJSONString.Create(aValue);
end;


// Sets member aKey of aObject to aValue, replacing an existing member.
procedure PutMember(aObject: TJSONObject; const aKey: String; aValue: TJSONData);

begin
  if aObject.IndexOfName(aKey)>=0 then
    aObject.Delete(aKey);
  aObject.Add(aKey,aValue);
end;


function WorkItemsQuery(aScope: TWorkItemScope; const aTypes: String; const aFields: String;
  aLastUpdatedFirst: Boolean): String;

const
  CQueryNames: array[TWorkItemScope] of String = ('GroupWorkItems', 'ProjectWorkItems');
begin
  Result:='query '+CQueryNames[aScope]+'($fullPath: ID!, $cursor: String) {'+LineEnding+
    '  '+CScopeNames[aScope]+'(fullPath: $fullPath) {'+LineEnding+
    '    workItems('+LineEnding+
    '      first: 100'+LineEnding+
    '      after: $cursor'+LineEnding+
    '      types: ['+aTypes+']'+LineEnding+
    '      state: all'+LineEnding;
  if aLastUpdatedFirst then
    Result:=Result+'      sort: UPDATED_DESC'+LineEnding;
  if aScope=wisGroup then
    Result:=Result+'      includeDescendants: true'+LineEnding;
  Result:=Result+
    '    ) {'+LineEnding+
    '      pageInfo { endCursor hasNextPage }'+LineEnding+
    '      nodes {'+LineEnding+
    aFields+
    '      }'+LineEnding+
    '    }'+LineEnding+
    '  }'+LineEnding+
    '}';
end;


function UpdateWorkItemMutation: String;

begin
  Result:='mutation UpdateWorkItem($input: WorkItemUpdateInput!) {'+LineEnding+
    '  workItemUpdate(input: $input) {'+LineEnding+
    '    errors'+LineEnding+
    '    workItem {'+LineEnding+
    WorkItemFields+
    '    }'+LineEnding+
    '  }'+LineEnding+
    '}';
end;


// Copies the payload of one widget onto aFlat.
procedure ApplyWidget(aFlat, aWidget: TJSONObject);

var
  lType: String;
  lObj, lParent, lNamespace, lEntry: TJSONObject;
  lNodes, lList: TJSONArray;
  lIndex: Integer;
begin
  lType:=GetStr(aWidget,'type');
  if lType='DESCRIPTION' then
    PutMember(aFlat,'description',CopyOrNull(aWidget,'description'))
  else if lType='STATUS' then
    begin
    lObj:=GetObj(aWidget,'status');
    if lObj=Nil then
      Exit;
    lEntry:=TJSONObject.Create;
    lEntry.Add('id',GidOrNull(lObj,'id'));
    lEntry.Add('name',CopyOrNull(lObj,'name'));
    lEntry.Add('color',CopyOrNull(lObj,'color'));
    lEntry.Add('iconName',CopyOrNull(lObj,'iconName'));
    PutMember(aFlat,'work_item_status',lEntry);
    end
  else if lType='LABELS' then
    begin
    lNodes:=GetArr(GetObj(aWidget,'labels'),'nodes');
    lList:=TJSONArray.Create;
    if lNodes<>Nil then
      for lIndex:=0 to lNodes.Count-1 do
        begin
        if lNodes.Items[lIndex].JSONType<>jtObject then
          Continue;
        lObj:=TJSONObject(lNodes.Items[lIndex]);
        if GetStr(lObj,'title')='' then
          Continue;
        lEntry:=TJSONObject.Create;
        lEntry.Add('id',GidOrNull(lObj,'id'));
        lEntry.Add('name',GetStr(lObj,'title'));
        if GetStr(lObj,'color')='' then
          lEntry.Add('color','#808080')
        else
          lEntry.Add('color',GetStr(lObj,'color'));
        lList.Add(lEntry);
        end;
    PutMember(aFlat,'labels',lList);
    end
  else if lType='MILESTONE' then
    begin
    lObj:=GetObj(aWidget,'milestone');
    if lObj=Nil then
      Exit;
    lEntry:=TJSONObject.Create;
    lEntry.Add('id',GidOrNull(lObj,'id'));
    lEntry.Add('iid',IntOrNull(lObj,'iid'));
    lEntry.Add('title',CopyOrNull(lObj,'title'));
    PutMember(aFlat,'milestone',lEntry);
    end
  else if lType='ITERATION' then
    begin
    lObj:=GetObj(aWidget,'iteration');
    if lObj=Nil then
      Exit;
    lEntry:=TJSONObject.Create;
    lEntry.Add('id',GidOrNull(lObj,'id'));
    lEntry.Add('title',CopyOrNull(lObj,'title'));
    lEntry.Add('start_date',CopyOrNull(lObj,'startDate'));
    lEntry.Add('due_date',CopyOrNull(lObj,'dueDate'));
    PutMember(aFlat,'iteration',lEntry);
    end
  else if lType='HIERARCHY' then
    begin
    lParent:=GetObj(aWidget,'parent');
    if lParent=Nil then
      Exit;
    if LowerCase(GetStr(GetObj(lParent,'workItemType'),'name'))<>'epic' then
      Exit;
    PutMember(aFlat,'epic_id',GidOrNull(lParent,'id'));
    PutMember(aFlat,'epic_iid',IntOrNull(lParent,'iid'));
    lNamespace:=GetObj(lParent,'namespace');
    PutMember(aFlat,'epic_group_name',CopyOrNull(lNamespace,'name'));
    end
  else if lType='WEIGHT' then
    PutMember(aFlat,'weight',CopyOrNull(aWidget,'weight'))
  else if lType='ASSIGNEES' then
    begin
    lNodes:=GetArr(GetObj(aWidget,'assignees'),'nodes');
    lList:=TJSONArray.Create;
    if lNodes<>Nil then
      for lIndex:=0 to lNodes.Count-1 do
        if (lNodes.Items[lIndex].JSONType=jtObject)
          and (GetStr(TJSONObject(lNodes.Items[lIndex]),'username')<>'') then
          begin
          lEntry:=TJSONObject.Create;
          lEntry.Add('username',GetStr(TJSONObject(lNodes.Items[lIndex]),'username'));
          lList.Add(lEntry);
          end;
    PutMember(aFlat,'assignees',lList);
    end
  else if lType='START_AND_DUE_DATE' then
    begin
    PutMember(aFlat,'start_date',CopyOrNull(aWidget,'startDate'));
    PutMember(aFlat,'end_date',CopyOrNull(aWidget,'dueDate'));
    end;
end;


function FlattenWorkItem(aNode: TJSONObject): TJSONObject;

var
  lState, lType, lFullPath: String;
  lNamespace, lProject: TJSONObject;
  lWidgets: TJSONArray;
  lIndex: Integer;
begin
  Result:=TJSONObject.Create;
  Result.Add('id',GidOrNull(aNode,'id'));
  Result.Add('iid',IntOrNull(aNode,'iid'));
  Result.Add('title',CopyOrNull(aNode,'title'));
  Result.Add('web_url',CopyOrNull(aNode,'webUrl'));
  Result.Add('created_at',CopyOrNull(aNode,'createdAt'));
  Result.Add('updated_at',CopyOrNull(aNode,'updatedAt'));
  Result.Add('closed_at',CopyOrNull(aNode,'closedAt'));
  Result.Add('labels',TJSONArray.Create);
  if GetStr(GetObj(aNode,'author'),'username')<>'' then
    Result.Add('author',TJSONObject.Create(['username',GetStr(GetObj(aNode,'author'),'username')]));
  lState:=LowerCase(GetStr(aNode,'state'));
  if lState='open' then
    lState:='opened';
  if lState='' then
    lState:='opened';
  Result.Add('state',lState);
  lType:=LowerCase(GetStr(GetObj(aNode,'workItemType'),'name'));
  Result.Add('work_item_type',StrOrNull(lType));
  lNamespace:=GetObj(aNode,'namespace');
  if lNamespace<>Nil then
    begin
    lFullPath:=GetStr(lNamespace,'fullPath');
    lProject:=TJSONObject.Create;
    lProject.Add('name',StrOrNull(lFullPath));
    lProject.Add('path_with_namespace',StrOrNull(lFullPath));
    Result.Add('project',lProject);
    end;
  lWidgets:=GetArr(aNode,'widgets');
  if lWidgets<>Nil then
    for lIndex:=0 to lWidgets.Count-1 do
      if lWidgets.Items[lIndex].JSONType=jtObject then
        ApplyWidget(Result,TJSONObject(lWidgets.Items[lIndex]));
end;


{ TGitLabWorkItems }

procedure TGitLabWorkItems.CollectItem(Sender: TObject; aNode: TJSONObject; var aContinue: Boolean);

var
  lFlat: TJSONObject;
  lUpdated: TDateTime;
begin
  lFlat:=FlattenWorkItem(aNode);
  if (FUpdatedAfter>0) and TryParseGitLabDateTime(GetStr(lFlat,'updated_at'),lUpdated)
    and (lUpdated<FUpdatedAfter) then
    begin
    lFlat.Free;
    aContinue:=False;
    Exit;
    end;
  FItems.Add(lFlat);
end;


procedure TGitLabWorkItems.CollectId(Sender: TObject; aNode: TJSONObject; var aContinue: Boolean);

var
  lId: Int64;
begin
  if ParseGid(GetStr(aNode,'id'),lId) then
    begin
    SetLength(FIds,Length(FIds)+1);
    FIds[High(FIds)]:=lId;
    end;
end;


function TGitLabWorkItems.CollectItems(const aQuery: String; aScope: TWorkItemScope; const aFullPath: String;
  aUpdatedAfter: TDateTime): TJSONArray;

begin
  Result:=TJSONArray.Create;
  FItems:=Result;
  FUpdatedAfter:=aUpdatedAfter;
  try
    try
      ForEachNode(aQuery,TJSONObject.Create(['fullPath',aFullPath]),CScopeNames[aScope]+'.workItems',@CollectItem);
    except
      Result.Free;
      Raise;
    end;
  finally
    FItems:=Nil;
  end;
  Client.Log(gllInfo,Format('Fetched %d work items from %s %s',[Result.Count,CScopeNames[aScope],aFullPath]));
end;


function TGitLabWorkItems.FetchWorkItems(aScope: TWorkItemScope; const aFullPath: String; aUpdatedAfter: TDateTime;
  const aTypes: String): TJSONArray;

begin
  Result:=CollectItems(WorkItemsQuery(aScope,aTypes),aScope,aFullPath,aUpdatedAfter);
end;


function TGitLabWorkItems.FetchEpics(const aGroupFullPath: String; aUpdatedAfter: TDateTime): TJSONArray;

begin
  Result:=CollectItems(WorkItemsQuery(wisGroup,'EPIC',EpicFields),wisGroup,aGroupFullPath,aUpdatedAfter);
end;


function TGitLabWorkItems.FetchWorkItemIds(aScope: TWorkItemScope; const aFullPath: String;
  const aTypes: String): TInt64DynArray;

begin
  FIds:=Nil;
  try
    ForEachNode(WorkItemsQuery(aScope,aTypes,WorkItemIdFields,False),TJSONObject.Create(['fullPath',aFullPath]),
      CScopeNames[aScope]+'.workItems',@CollectId);
    Result:=FIds;
  finally
    FIds:=Nil;
  end;
end;


function TGitLabWorkItems.UpdateWorkItem(aId: Int64; const aStatusName: String; const aAddLabelIds, aRemoveLabelIds,
  aAssigneeIds: array of Int64; aSetAssignees: Boolean): TJSONObject;

var
  lInput, lLabels, lData, lPayload, lItem: TJSONObject;
  lErrors: TJSONArray;
begin
  lInput:=TJSONObject.Create;
  lInput.Add('id',GlobalId('WorkItem',aId));
  if aStatusName<>'' then
    lInput.Add('statusWidget',TJSONObject.Create(['name',aStatusName]));
  if (Length(aAddLabelIds)>0) or (Length(aRemoveLabelIds)>0) then
    begin
    lLabels:=TJSONObject.Create;
    lLabels.Add('addLabelIds',GlobalIds('Label',aAddLabelIds));
    lLabels.Add('removeLabelIds',GlobalIds('Label',aRemoveLabelIds));
    lInput.Add('labelsWidget',lLabels);
    end;
  if aSetAssignees or (Length(aAssigneeIds)>0) then
    lInput.Add('assigneesWidget',TJSONObject.Create(['assigneeIds',GlobalIds('User',aAssigneeIds)]));
  lData:=Query(UpdateWorkItemMutation,TJSONObject.Create(['input',lInput]));
  try
    lPayload:=GetObj(lData,'workItemUpdate');
    lErrors:=GetArr(lPayload,'errors');
    if (lErrors<>Nil) and (lErrors.Count>0) then
      Raise EGitLabGraphQLError.Create(GraphQLErrorMessages(lErrors));
    lItem:=GetObj(lPayload,'workItem');
    if lItem=Nil then
      Raise EGitLabGraphQLError.Create('GitLab returned no work item');
    Result:=FlattenWorkItem(lItem);
  finally
    lData.Free;
  end;
  Client.Log(gllInfo,Format('Updated work item %d',[aId]));
end;


function TGitLabWorkItems.FetchAssigneeIds(aId: Int64): TInt64DynArray;

var
  lData, lWidget: TJSONObject;
  lWidgets, lNodes: TJSONArray;
  lIndex, lNode: Integer;
  lUserId: Int64;
begin
  Result:=Nil;
  lData:=Query(CAssigneesQuery,TJSONObject.Create(['id',GlobalId('WorkItem',aId)]));
  try
    lWidgets:=GetArr(GetObj(lData,'workItem'),'widgets');
    if lWidgets=Nil then
      Raise EGitLabGraphQLError.CreateFmt('Work item %d not found',[aId]);
    for lIndex:=0 to lWidgets.Count-1 do
      begin
      if lWidgets.Items[lIndex].JSONType<>jtObject then
        Continue;
      lWidget:=TJSONObject(lWidgets.Items[lIndex]);
      lNodes:=GetArr(GetObj(lWidget,'assignees'),'nodes');
      if lNodes=Nil then
        Continue;
      for lNode:=0 to lNodes.Count-1 do
        if (lNodes.Items[lNode].JSONType=jtObject)
          and ParseGid(GetStr(TJSONObject(lNodes.Items[lNode]),'id'),lUserId) then
          begin
          SetLength(Result,Length(Result)+1);
          Result[High(Result)]:=lUserId;
          end;
      end;
  finally
    lData.Free;
  end;
end;

end.
