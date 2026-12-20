{ Lists the issues and tasks of a GitLab group or project through the GraphQL work items API,
  and optionally sets the status of one work item. }
program workitems;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes, SysUtils, DateUtils, CustApp, fpjson, opensslsockets, gitlabclient, gitlabgraphql, gitlabworkitems;

type

  { TWorkItemsApplication }

  TWorkItemsApplication = class(TCustomApplication)
  private
    FQuiet: Boolean;
    procedure DoClientLog(Sender: TObject; aLevel: TGitLabLogLevel; const aMessage: string);
    // Writes one flattened work item as a line.
    procedure WriteItem(aItem: TJSONObject);
  protected
    procedure DoRun; override;
  public
    // Writes the command-line help, preceded by aError when not empty.
    procedure Usage(const aError: String);
  end;


procedure TWorkItemsApplication.DoClientLog(Sender: TObject; aLevel: TGitLabLogLevel; const aMessage: string);

begin
  if FQuiet and (aLevel<gllWarning) then
    Exit;
  Writeln(StdErr,'[',aLevel,'] ',aMessage);
end;


procedure TWorkItemsApplication.WriteItem(aItem: TJSONObject);

var
  lStatus: String;
  lData: TJSONData;
begin
  lStatus:='';
  lData:=aItem.FindPath('work_item_status.name');
  if Assigned(lData) and (lData.JSONType=jtString) then
    lStatus:=lData.AsString;
  Writeln(Format('%10d  %-8s %-6s %-14s %s',[aItem.Get('id',Int64(0)),aItem.Get('work_item_type',''),
    aItem.Get('state',''),lStatus,aItem.Get('title','')]));
end;


procedure TWorkItemsApplication.Usage(const aError: String);

begin
  if aError<>'' then
    Writeln('Error: ',aError);
  Writeln('Usage: ',ExeName,' [options]');
  Writeln('  -c --config=FILE     configuration file with a [Gitlab] section (BaseURL, APIKey)');
  Writeln('  -g --group=PATH      full path of the group to list (with its subgroups)');
  Writeln('  -p --project=PATH    full path of the project to list');
  Writeln('  -d --days=N          only the work items updated in the last N days');
  Writeln('  -i --id=ID           work item to change with --status');
  Writeln('  -s --status=NAME     new status of the work item given by --id');
  Writeln('  -q --quiet           only log warnings and errors');
  Writeln('  -h --help            this help');
  ExitCode:=Ord(aError<>'');
end;


procedure TWorkItemsApplication.DoRun;

var
  lConfig: TGitlabConfig;
  lClient: TGitLabClient;
  lItems: TGitLabWorkItems;
  lList: TJSONArray;
  lItem: TJSONObject;
  lScope: TWorkItemScope;
  lPath: String;
  lSince: TDateTime;
  lIndex: Integer;
begin
  Terminate;
  if HasOption('h','help') then
    begin
    Usage('');
    Exit;
    end;
  FQuiet:=HasOption('q','quiet');
  lConfig.Reset;
  if HasOption('c','config') then
    lConfig.LoadFromFile(GetOptionValue('c','config'),'');
  if HasOption('i','id') then
    begin
    if not HasOption('s','status') then
      begin
      Usage('--id needs --status');
      Exit;
      end;
    end
  else if HasOption('g','group') then
    begin
    lScope:=wisGroup;
    lPath:=GetOptionValue('g','group');
    end
  else if HasOption('p','project') then
    begin
    lScope:=wisProject;
    lPath:=GetOptionValue('p','project');
    end
  else
    begin
    Usage('Give --group, --project or --id');
    Exit;
    end;
  lSince:=0;
  if HasOption('d','days') then
    lSince:=IncDay(LocalTimeToUniversal(Now),-StrToInt(GetOptionValue('d','days')));
  lClient:=TGitLabClient.Create(lConfig);
  lItems:=TGitLabWorkItems.Create(lClient);
  try
    lClient.OnLogMessage:=@DoClientLog;
    try
      if HasOption('i','id') then
        begin
        lItem:=lItems.UpdateWorkItem(StrToInt64(GetOptionValue('i','id')),GetOptionValue('s','status'),[],[],[]);
        try
          WriteItem(lItem);
        finally
          lItem.Free;
        end;
        end
      else
        begin
        lList:=lItems.FetchWorkItems(lScope,lPath,lSince);
        try
          for lIndex:=0 to lList.Count-1 do
            WriteItem(lList.Objects[lIndex]);
        finally
          lList.Free;
        end;
        end;
    except
      on E: EGitLab do
        begin
        Writeln(StdErr,E.ClassName,': ',E.Message);
        ExitCode:=1;
        end;
    end;
  finally
    lItems.Free;
    lClient.Free;
  end;
end;


var
  Application: TWorkItemsApplication;
begin
  Application:=TWorkItemsApplication.Create(Nil);
  Application.Title:='GitLab work items';
  Application.Run;
  Application.Free;
end.
