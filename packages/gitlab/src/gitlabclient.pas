{ This file is part of the Free Component Library (FCL).
  Copyright (c) 2023-2026 by the Free Pascal development team.
  Client for the GitLab REST API v4: requests with retries, pagination and typed helpers.
  See the file COPYING.FPC, included in this distribution, for details about the copyright. }
{$IFNDEF FPC_DOTTEDUNITS}
unit gitlabclient;
{$ENDIF FPC_DOTTEDUNITS}

{$mode ObjFPC}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.IniFiles, FpJson.Data, FpWeb.Client, FpWeb.Client.Http;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, inifiles, fpjson, fpwebclient, fphttpwebclient;
{$ENDIF FPC_DOTTEDUNITS}

Const
  SGitlabClient = 'Gitlab'; // Default section
  DefaultGitURL = 'https://gitlab.com/api/v4/';
  DefaultGitKey = ''; // API Key, default none
  DefaultProjectID = 0; // Gitlab Project ID, default none
  DefaultMaxRetries = 3;
  DefaultBackoffBase = 1.0; // seconds
  DefaultMaxBackoff = 60.0; // seconds
  DefaultPageSize = 100;

Type
  EGitLab = Class(Exception);

  { EGitLabHttpError }

  EGitLabHttpError = Class(EGitLab)
  private
    FStatusCode: Integer;
    FURL: String;
    FBody: String;
  public
    // Creates the error for status aStatusCode on aURL with the response body aBody.
    constructor CreateStatus(aStatusCode: Integer; const aURL, aBody: String);
    // HTTP status code of the answer.
    property StatusCode: Integer read FStatusCode;
    // URL of the request.
    property URL: String read FURL;
    // Body of the answer.
    property Body: String read FBody;
  end;

  EGitLabTransportError = Class(EGitLab);
  EGitLabAborted = Class(EGitLab);

  TGitLabLogLevel = (gllDebug, gllInfo, gllWarning, gllError);
  TGitLabUploadOwner = (guoProject, guoGroup);

  { TGitlabConfig }

  TGitlabConfig = Record
    // REST API root, ending in /api/v4/.
    BaseURL : String;
    // Personal, group or project access token.
    APIkey : String;
    // Project used by GetProjectResourceURL.
    ProjectID : Int64;
    // GraphQL endpoint; empty means derived from BaseURL.
    GraphQLURL : String;
    // Sets the gitlab.com API root, no token, no project and a derived GraphQL endpoint.
    Procedure Reset;
    // Reads BaseURL, APIKey, ProjectID and GraphQLURL from section aSection (default Gitlab) of an ini file.
    Procedure LoadFromFile(const aFileName,aSection : String);
    // Reads BaseURL, APIKey, ProjectID and GraphQLURL from section aSection (default Gitlab) of aIni.
    Procedure LoadFromIni(aIni : TCustomInifile; const aSection : String);
    // Returns GraphQLURL, or BaseURL with its api/v4/ part replaced by api/graphql.
    Function GraphQLEndpoint : String;
  end;

  { TGitLabRetryPolicy }

  TGitLabRetryPolicy = record
    // Retries after the first attempt.
    MaxRetries: Integer;
    // Delay in seconds before the first retry; each retry multiplies it by 4.
    BackoffBase: Double;
    // Upper bound in seconds of the computed delay.
    MaxBackoff: Double;
    // Minimum interval in seconds between two requests; 0 disables the rate limit.
    MinInterval: Double;
    // Sets the defaults: 3 retries, 1 s base, 60 s maximum, no rate limit.
    procedure Reset;
  end;

  TLogEvent = Procedure (Sender : TObject; Const aMessage : string) of object;
  TGitLabLogEvent = Procedure (Sender : TObject; aLevel : TGitLabLogLevel; Const aMessage : string) of object;
  TGitLabRequestEvent = Procedure (Sender : TObject; Const aVerb, aURL : String; aStatusCode : Integer;
    aSeconds : Double) of object;
  TResourceCallback = procedure (Sender : TObject; aPage,aIndex,aCount : Integer; aObject : TJSONObject;
    var aContinue : Boolean) of object;
  TGitLabRandomFunction = function : Double;

  { TGitLabClient
    Not thread-safe: an instance, its web client and its rate-limit state belong to one thread at a time.
    Abort is the exception: any thread may call it. }

  TGitLabClient = class(TObject)
  private
    FConfig: TGitlabConfig;
    FClient : TAbstractWebClient;
    FOwnsClient : Boolean;
    FOnLog: TLogEvent;
    FOnLogMessage: TGitLabLogEvent;
    FOnRequestDone: TGitLabRequestEvent;
    FSudo: String;
    FRetryPolicy: TGitLabRetryPolicy;
    FPageSize: Integer;
    FRandomFunc: TGitLabRandomFunction;
    FAborted: Boolean;
    FNextAvailableAt: QWord;
    procedure SetConfig(const aValue: TGitlabConfig);
    procedure SetPageSize(aValue: Integer);
    // Waits aSeconds; raises EGitLabAborted when Abort is called meanwhile.
    procedure Pause(aSeconds: Double);
    // Waits until the rate limit allows the next request.
    procedure Throttle;
    // Returns the delay before retry number aAttempt (0-based), with jitter.
    function ComputeBackoff(aAttempt: Integer): Double;
    // Returns the delay asked by the Retry-After header in aHeaders, or a computed backoff.
    function RetryAfterSeconds(aHeaders: TStrings): Double;
    // Signals OnRequestDone for a request started at tick aStarted.
    procedure DoRequestDone(const aVerb, aURL: String; aStatusCode: Integer; aStarted: QWord);
    // Fetches page aPage of a list resource; aNextPage is 0 after the last page.
    function FetchPage(const aResource: String; const aParams: array of string; aPage: Integer;
      out aNextPage: Integer): TJSONArray;
    // Returns the JSON object at aName; raises EGitLab when the answer is not an object.
    function GetObject(const aName: String; const aParams: array of string): TJSONObject;
  Protected
    procedure DoLog(const aMessage : string); overload;
    procedure DoLog(const aFmt : string; aArgs : Array of const);  overload;
    procedure DoLog(aLevel : TGitLabLogLevel; const aMessage : string); overload;
    procedure DoLog(aLevel : TGitLabLogLevel; const aFmt : string; aArgs : Array of const); overload;
    function CreateURL(aName: string; aParams: array of string; useSUDO : Boolean = False): String;
    procedure DoResourceRequest(aVerb, aName: String; aSrc: TStream; ADest: TStream; aContentType: String);
    procedure CreateResource(aName : String; aSrc : TStream; ADest : TStream; aContentType : String = '');
    procedure UpdateResource(aName : String; aSrc : TStream; ADest : TStream; aContentType : String = '');
  public
    // Creates a client over a new TFPHTTPWebClient with the default configuration.
    Constructor Create; overload;
    // Creates a client over a new TFPHTTPWebClient with aConfig.
    Constructor Create(const aConfig : TGitlabConfig); overload;
    // Creates a client over aWebClient, which the client frees when aOwnsWebClient.
    Constructor Create(const aConfig : TGitlabConfig; aWebClient : TAbstractWebClient; aOwnsWebClient : Boolean); overload;
    Destructor Destroy; override;
    // Interrupts the current and later waits for a retry or the rate limit with EGitLabAborted.
    procedure Abort;
    // Sends aMessage to OnLogMessage and OnLog.
    procedure Log(aLevel: TGitLabLogLevel; const aMessage: String);
    // Sends one request to the absolute aURL with authentication, rate limit and retries, and returns the status.
    // Retries transport failures, 429 and 503 (after Retry-After) and other 5xx answers.
    // A 2xx answer is copied to aDest and its headers to aResponseHeaders; any other status raises EGitLabHttpError,
    // and a transport failure on the last attempt raises EGitLabTransportError.
    function Execute(const aVerb, aURL: String; aSrc: TStream; aDest: TStream; const aContentType: String = '';
      aResponseHeaders: TStrings = nil): Integer;

    // Returns the absolute URL of aResource in the configured project.
    function GetProjectResourceURL(aResource: string): String;
    // Returns the absolute URL of aResource.
    function GetResourceURL(aResource: string): String;
    // Uploads a local file to aURL (relative to BaseURL, such as projects/1/uploads) and returns its Markdown link.
    Function UploadFile(const aURL,aLocalFileName,aRemoteFileName : String) : TJSONStringType;
    // Uploads a local file to aURL and returns the JSON answer as text.
    function UploadFileRaw(const aURL,aLocalFileName,aRemoteFileName: string): TJSONStringType;
    // Uploads a local file to aURL and returns the JSON answer; the caller frees it.
    Function UploadFileObject(const aURL,aLocalFileName,aRemoteFileName : String) : TJSONObject;
    // Posts aObj to resource aName and returns the answer as text.
    Function CreateResourceRaw(aName : String; aObj : TJSONObject) : TJSONStringType;
    // Posts aObj to resource aName and returns the created object; the caller frees it.
    Function CreateResourceObject(aName : String; aObj : TJSONObject) : TJSONObject;
    // Posts aObj to resource aName and returns the id of the created object, or -1.
    Function CreateResource(aName : String; aObj : TJSONObject) : Int64;
    // Puts aObj to resource aName and returns the answer as text.
    Function UpdateResourceRaw(aName : String; aObj : TJSONObject) : TJSONStringType;
    // Puts aObj to resource aName and returns the id of the updated object, or -1.
    Function UpdateResource(aName : String; aObj : TJSONObject) : Int64;
    // Puts aObj to resource aName and returns the updated object; the caller frees it.
    Function UpdateResourceObject(aName : String; aObj : TJSONObject) : TJSONObject;
    // Returns the object at resource aName with the query parameters aParams (name, value pairs), or nil for an
    // empty answer; the caller frees it.
    Function GetSingleResource(aName : String; aParams : array of string) : TJSONObject;
    // Returns the array at resource aName (one page only); the caller frees it.
    Function GetResourceList(aName : String; aParams : array of string) : TJSONArray;
    // Writes the answer of resource aName to aResult.
    Procedure GetResource(aName : String; aParams : array of string; aResult : TStream);
    // Calls CallBack for every item of a paginated list until it clears aContinue; returns the number of calls.
    Function ForEachResource(aResource : String; aParams : array of string; CallBack : TResourceCallback) : Integer;
    // Returns every item of a paginated list.
    Function GetAllResources(const aResource : String; const aParams : array of string) : TJSONArray;
    // Deletes resource aName.
    Procedure DeleteResource(aName : String);

    // Returns the user owning the token.
    function GetCurrentUser: TJSONObject;
    // Returns the groups the token can see, or only its memberships when not aAllAvailable.
    function GetGroups(aAllAvailable: Boolean = True): TJSONArray;
    // Returns the group with id or full path aGroup.
    function GetGroup(const aGroup: String): TJSONObject;
    // Returns the project with id or full path aProject.
    function GetProject(const aProject: String): TJSONObject;
    // Returns the labels of a group, optionally with those of its ancestors, descendants and their projects.
    function GetGroupLabels(const aGroup: String; aIncludeAncestors: Boolean = True;
      aIncludeDescendants: Boolean = False; aOnlyGroupLabels: Boolean = True): TJSONArray;
    // Returns the labels of a project, optionally with those of its ancestor groups.
    function GetProjectLabels(const aProject: String; aIncludeAncestors: Boolean = True): TJSONArray;
    // Returns the milestones of a group; when aUpdatedAfter > 0, only those updated after it (UTC).
    function GetGroupMilestones(const aGroup: String; aUpdatedAfter: TDateTime = 0): TJSONArray;
    // Returns the milestones of a project, optionally with those of its ancestor groups.
    function GetProjectMilestones(const aProject: String; aIncludeAncestors: Boolean = True;
      aUpdatedAfter: TDateTime = 0): TJSONArray;
    // Returns the iterations of a group in every state; empty when GitLab answers 404 (no iterations in the tier).
    function GetGroupIterations(const aGroup: String; aUpdatedAfter: TDateTime = 0): TJSONArray;
    // Returns the iterations visible to a project; empty when GitLab answers 404.
    function GetProjectIterations(const aProject: String; aIncludeAncestors: Boolean = True;
      aUpdatedAfter: TDateTime = 0): TJSONArray;
    // Writes the Markdown upload aSecret/aFileName of a project or group to aDest (GitLab 17.4 or later).
    procedure DownloadUpload(aOwnerKind: TGitLabUploadOwner; const aOwner, aSecret, aFileName: String;
      aDest: TStream; out aContentType: String);

    // Server, token and project.
    Property Config : TGitlabConfig Read FConfig write SetConfig;
    // Receives every log message as text.
    Property OnLog : TLogEvent Read FOnLog Write FOnLog;
    // Receives every log message with its level.
    Property OnLogMessage : TGitLabLogEvent Read FOnLogMessage Write FOnLogMessage;
    // Called after each HTTP exchange; the status is 0 when no answer was received.
    Property OnRequestDone : TGitLabRequestEvent Read FOnRequestDone Write FOnRequestDone;
    // User to impersonate on writes (admin tokens); cleared when GitLab refuses it.
    Property Sudo : String Read FSudo Write FSudo;
    // Retries, backoff and rate limit.
    Property RetryPolicy : TGitLabRetryPolicy Read FRetryPolicy Write FRetryPolicy;
    // Items per page of list requests (1-100).
    Property PageSize : Integer Read FPageSize Write SetPageSize;
    // Source of the backoff jitter, returning values in [0, 1).
    Property RandomFunc : TGitLabRandomFunction Read FRandomFunc Write FRandomFunc;
    // Web client sending the requests.
    Property WebClient : TAbstractWebClient Read FClient;
  end;

// Encodes aValue for a URL path segment or query value: everything except A-Z a-z 0-9 - _ . ~ is percent-encoded.
function GitLabURLEncode(const aValue: String): String;
// Returns the trimmed value of header aName (case-insensitive) in "Name: value" lines, or ''.
function HeaderValue(aHeaders: TStrings; const aName: String): String;
// Returns True and the trimmed value when header aName is present in aHeaders.
function FindHeader(aHeaders: TStrings; const aName: String; out aValue: String): Boolean;
// Formats a UTC time as yyyy-mm-ddThh:nn:ssZ.
function FormatGitLabDateTime(aValue: TDateTime): String;
// Parses an ISO 8601 date or timestamp (with Z or an offset) into UTC; returns False on malformed input.
function TryParseGitLabDateTime(const aText: String; out aValue: TDateTime): Boolean;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.DateUtils, System.Math, FpJson.Parser;
{$ELSE FPC_DOTTEDUNITS}
uses
  DateUtils, Math, jsonparser;
{$ENDIF FPC_DOTTEDUNITS}

const
  SGraphQLPath = 'api/graphql';
  SRestPath = 'api/v4/';

// Returns a uniform random value in [0, 1).
function DefaultRandom: Double;

begin
  Result:=Random;
end;


// Returns the bytes of aStream as a string, from its start.
function StreamText(aStream: TStream): String;

begin
  Result:='';
  if (aStream=Nil) or (aStream.Size=0) then
    Exit;
  SetLength(Result,aStream.Size);
  aStream.Position:=0;
  aStream.ReadBuffer(Result[1],aStream.Size);
  aStream.Position:=0;
end;


function GitLabURLEncode(const aValue: String): String;

const
  CSafe = ['A'..'Z', 'a'..'z', '0'..'9', '-', '_', '.', '~'];
var
  lIndex: Integer;
begin
  Result:='';
  for lIndex:=1 to Length(aValue) do
    if aValue[lIndex] in CSafe then
      Result:=Result+aValue[lIndex]
    else
      Result:=Result+'%'+IntToHex(Ord(aValue[lIndex]),2);
end;


function FindHeader(aHeaders: TStrings; const aName: String; out aValue: String): Boolean;

var
  lIndex, lPos: Integer;
  lLine: String;
begin
  aValue:='';
  Result:=False;
  if aHeaders=Nil then
    Exit;
  for lIndex:=0 to aHeaders.Count-1 do
    begin
    lLine:=aHeaders[lIndex];
    lPos:=Pos(':',lLine);
    if (lPos>0) and SameText(Trim(Copy(lLine,1,lPos-1)),aName) then
      begin
      aValue:=Trim(Copy(lLine,lPos+1,MaxInt));
      Exit(True);
      end;
    end;
end;


function HeaderValue(aHeaders: TStrings; const aName: String): String;

begin
  FindHeader(aHeaders,aName,Result);
end;


function FormatGitLabDateTime(aValue: TDateTime): String;

var
  lSettings: TFormatSettings;
begin
  lSettings:=DefaultFormatSettings;
  lSettings.TimeSeparator:=':';
  Result:=FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss"Z"',aValue,lSettings);
end;


// Reads aCount decimal digits of aText at aPos into aValue and advances aPos.
function ReadDigits(const aText: String; var aPos: Integer; aCount: Integer; out aValue: Integer): Boolean;

var
  lIndex: Integer;
begin
  aValue:=0;
  if aPos+aCount-1>Length(aText) then
    Exit(False);
  for lIndex:=0 to aCount-1 do
    begin
    if not (aText[aPos+lIndex] in ['0'..'9']) then
      Exit(False);
    aValue:=aValue*10+Ord(aText[aPos+lIndex])-Ord('0');
    end;
  Inc(aPos,aCount);
  Result:=True;
end;


// Returns True and advances aPos when aText has aChar at aPos.
function ExpectChar(const aText: String; var aPos: Integer; aChar: Char): Boolean;

begin
  Result:=(aPos<=Length(aText)) and (aText[aPos]=aChar);
  if Result then
    Inc(aPos);
end;


function TryParseGitLabDateTime(const aText: String; out aValue: TDateTime): Boolean;

var
  lPos, lYear, lMonth, lDay, lHour, lMinute, lSecond, lMilli, lDigits: Integer;
  lOffsetHour, lOffsetMinute, lSign: Integer;
  lDate, lTime: TDateTime;
begin
  aValue:=0;
  lPos:=1;
  if not (ReadDigits(aText,lPos,4,lYear) and ExpectChar(aText,lPos,'-')
    and ReadDigits(aText,lPos,2,lMonth) and ExpectChar(aText,lPos,'-')
    and ReadDigits(aText,lPos,2,lDay)) then
    Exit(False);
  if not TryEncodeDate(lYear,lMonth,lDay,lDate) then
    Exit(False);
  if lPos>Length(aText) then
    begin
    aValue:=lDate;
    Exit(True);
    end;
  if not (aText[lPos] in ['T','t',' ']) then
    Exit(False);
  Inc(lPos);
  if not (ReadDigits(aText,lPos,2,lHour) and ExpectChar(aText,lPos,':')
    and ReadDigits(aText,lPos,2,lMinute)) then
    Exit(False);
  lSecond:=0;
  if ExpectChar(aText,lPos,':') and not ReadDigits(aText,lPos,2,lSecond) then
    Exit(False);
  lMilli:=0;
  if ExpectChar(aText,lPos,'.') then
    begin
    lDigits:=0;
    while (lPos<=Length(aText)) and (aText[lPos] in ['0'..'9']) do
      begin
      if lDigits<3 then
        lMilli:=lMilli*10+Ord(aText[lPos])-Ord('0');
      Inc(lDigits);
      Inc(lPos);
      end;
    if lDigits=0 then
      Exit(False);
    while lDigits<3 do
      begin
      lMilli:=lMilli*10;
      Inc(lDigits);
      end;
    end;
  if not TryEncodeTime(lHour,lMinute,lSecond,lMilli,lTime) then
    Exit(False);
  aValue:=lDate+lTime;
  if lPos>Length(aText) then
    Exit(True);
  if aText[lPos] in ['Z','z'] then
    Exit(lPos=Length(aText));
  if aText[lPos]='+' then
    lSign:=1
  else if aText[lPos]='-' then
    lSign:=-1
  else
    Exit(False);
  Inc(lPos);
  if not ReadDigits(aText,lPos,2,lOffsetHour) then
    Exit(False);
  ExpectChar(aText,lPos,':');
  lOffsetMinute:=0;
  if (lPos<=Length(aText)) and not ReadDigits(aText,lPos,2,lOffsetMinute) then
    Exit(False);
  if lPos<>Length(aText)+1 then
    Exit(False);
  aValue:=IncMinute(aValue,-lSign*(lOffsetHour*60+lOffsetMinute));
  Result:=True;
end;


{ EGitLabHttpError }

constructor EGitLabHttpError.CreateStatus(aStatusCode: Integer; const aURL, aBody: String);

begin
  inherited CreateFmt('GitLab answered HTTP %d for %s',[aStatusCode,aURL]);
  FStatusCode:=aStatusCode;
  FURL:=aURL;
  FBody:=aBody;
end;


{ TGitlabConfig }

procedure TGitlabConfig.Reset;

begin
  BaseURL:=DefaultGitURL;
  APIKey:=DefaultGitKey;
  ProjectID:=DefaultProjectID;
  GraphQLURL:='';
end;


procedure TGitlabConfig.LoadFromFile(const aFileName, aSection: String);

Var
  lIni : TMemIniFile;
begin
  lIni:=TMemIniFile.Create(aFileName);
  try
    LoadFromIni(lIni,aSection);
  finally
    lIni.Free;
  end;
end;


procedure TGitlabConfig.LoadFromIni(aIni: TCustomInifile; const aSection: String);

Var
  lSection : String;
begin
  lSection:=aSection;
  if lSection='' then
    lSection:=SGitlabClient;
  BaseURL:=aIni.ReadString(lSection,'BaseURL',BaseURL);
  APIkey:=aIni.ReadString(lSection,'APIKey',APIKey);
  ProjectID:=aIni.ReadInt64(lSection,'ProjectID',ProjectID);
  GraphQLURL:=aIni.ReadString(lSection,'GraphQLURL',GraphQLURL);
end;


function TGitlabConfig.GraphQLEndpoint: String;

var
  lBase: String;
begin
  if GraphQLURL<>'' then
    Exit(GraphQLURL);
  lBase:=BaseURL;
  if (lBase<>'') and (lBase[Length(lBase)]<>'/') then
    lBase:=lBase+'/';
  if SameText(Copy(lBase,Length(lBase)-Length(SRestPath)+1,Length(SRestPath)),SRestPath) then
    SetLength(lBase,Length(lBase)-Length(SRestPath));
  Result:=lBase+SGraphQLPath;
end;


{ TGitLabRetryPolicy }

procedure TGitLabRetryPolicy.Reset;

begin
  MaxRetries:=DefaultMaxRetries;
  BackoffBase:=DefaultBackoffBase;
  MaxBackoff:=DefaultMaxBackoff;
  MinInterval:=0;
end;


{ TGitLabClient }

constructor TGitLabClient.Create;

begin
  Create(Default(TGitlabConfig),TFPHTTPWebClient.Create(Nil),True);
  FConfig.Reset;
end;


constructor TGitLabClient.Create(const aConfig: TGitlabConfig);

begin
  Create(aConfig,TFPHTTPWebClient.Create(Nil),True);
end;


constructor TGitLabClient.Create(const aConfig: TGitlabConfig; aWebClient: TAbstractWebClient; aOwnsWebClient: Boolean);

begin
  inherited Create;
  FConfig:=aConfig;
  FClient:=aWebClient;
  FOwnsClient:=aOwnsWebClient;
  FRetryPolicy.Reset;
  FPageSize:=DefaultPageSize;
  FRandomFunc:=@DefaultRandom;
end;


destructor TGitLabClient.Destroy;

begin
  if FOwnsClient then
    FreeAndNil(FClient);
  inherited Destroy;
end;


procedure TGitLabClient.SetConfig(const aValue: TGitlabConfig);

begin
  FConfig:=aValue;
end;


procedure TGitLabClient.SetPageSize(aValue: Integer);

begin
  FPageSize:=EnsureRange(aValue,1,100);
end;


procedure TGitLabClient.Abort;

begin
  FAborted:=True;
end;


procedure TGitLabClient.Log(aLevel: TGitLabLogLevel; const aMessage: String);

begin
  DoLog(aLevel,aMessage);
end;


procedure TGitLabClient.DoLog(const aMessage: string);

begin
  DoLog(gllInfo,aMessage);
end;


procedure TGitLabClient.DoLog(const aFmt: string; aArgs: array of const);

begin
  DoLog(gllInfo,Format(aFmt,aArgs));
end;


procedure TGitLabClient.DoLog(aLevel: TGitLabLogLevel; const aMessage: string);

begin
  If Assigned(FOnLogMessage) then
    FOnLogMessage(Self,aLevel,aMessage);
  If Assigned(FOnLog) then
    FOnLog(Self,aMessage);
end;


procedure TGitLabClient.DoLog(aLevel: TGitLabLogLevel; const aFmt: string; aArgs: array of const);

begin
  DoLog(aLevel,Format(aFmt,aArgs));
end;


procedure TGitLabClient.Pause(aSeconds: Double);

const
  CSlice = 50;
var
  lEnd, lNow: QWord;
begin
  lEnd:=GetTickCount64+QWord(Round(Max(0.0,aSeconds)*1000));
  repeat
    if FAborted then
      Raise EGitLabAborted.Create('GitLab client stopped');
    lNow:=GetTickCount64;
    if lNow>=lEnd then
      Break;
    Sleep(Min(QWord(CSlice),lEnd-lNow));
  until False;
end;


procedure TGitLabClient.Throttle;

var
  lNow: QWord;
begin
  if FRetryPolicy.MinInterval<=0 then
    Exit;
  lNow:=GetTickCount64;
  if FNextAvailableAt>lNow then
    begin
    Pause((FNextAvailableAt-lNow)/1000);
    lNow:=GetTickCount64;
    end;
  FNextAvailableAt:=lNow+QWord(Round(FRetryPolicy.MinInterval*1000));
end;


function TGitLabClient.ComputeBackoff(aAttempt: Integer): Double;

begin
  Result:=Min(FRetryPolicy.BackoffBase*Power(4,aAttempt),FRetryPolicy.MaxBackoff);
  Result:=Result*(0.75+0.5*FRandomFunc());
end;


function TGitLabClient.RetryAfterSeconds(aHeaders: TStrings): Double;

var
  lValue: String;
  lSettings: TFormatSettings;
  lWhen: TDateTime;
begin
  if not FindHeader(aHeaders,'Retry-After',lValue) or (lValue='') then
    Exit(ComputeBackoff(0));
  lSettings:=DefaultFormatSettings;
  lSettings.DecimalSeparator:='.';
  if TryStrToFloat(lValue,Result,lSettings) then
    Exit(Max(0.0,Result));
  try
    lWhen:=ScanDateTime('ddd, dd mmm yyyy hh:nn:ss',Copy(lValue,1,25));
    Result:=Max(0.0,(lWhen-LocalTimeToUniversal(Now))*SecsPerDay);
  except
    on EConvertError do
      Result:=ComputeBackoff(0);
  end;
end;


procedure TGitLabClient.DoRequestDone(const aVerb, aURL: String; aStatusCode: Integer; aStarted: QWord);

begin
  if Assigned(FOnRequestDone) then
    FOnRequestDone(Self,aVerb,aURL,aStatusCode,(GetTickCount64-aStarted)/1000);
end;


function TGitLabClient.Execute(const aVerb, aURL: String; aSrc: TStream; aDest: TStream; const aContentType: String;
  aResponseHeaders: TStrings): Integer;

var
  lAttempt: Integer;
  lRequest: TWebClientRequest;
  lResponse: TWebClientResponse;
  lBody: TMemoryStream;
  lHeaders: TStringList;
  lWait: Double;
  lStarted: QWord;
  lDone: Boolean;
  lContentType: String;
begin
  Result:=0;
  lWait:=0;
  lBody:=TMemoryStream.Create;
  lHeaders:=TStringList.Create;
  try
    lHeaders.NameValueSeparator:=':';
    lAttempt:=0;
    lDone:=False;
    repeat
      Throttle;
      lBody.Clear;
      lHeaders.Clear;
      lResponse:=Nil;
      lRequest:=FClient.CreateRequest;
      try
        lRequest.Headers.Add('Authorization: Bearer '+FConfig.APIkey);
        if Assigned(aSrc) then
          begin
          lContentType:=aContentType;
          if lContentType='' then
            lContentType:='application/json';
          lRequest.Headers.Add('Content-Type: '+lContentType);
          lRequest.Content.CopyFrom(aSrc,0);
          lRequest.Content.Position:=0;
          end;
        lRequest.ResponseContent:=lBody;
        DoLog(gllDebug,'URL : %s %s',[aVerb,aURL]);
        lStarted:=GetTickCount64;
        try
          lResponse:=FClient.ExecuteRequest(aVerb,aURL,lRequest);
        except
          on E: Exception do
            begin
            DoRequestDone(aVerb,aURL,0,lStarted);
            if lAttempt>=FRetryPolicy.MaxRetries then
              Raise EGitLabTransportError.CreateFmt('%s %s failed: %s',[aVerb,aURL,E.Message]);
            lWait:=ComputeBackoff(lAttempt);
            DoLog(gllWarning,'%s %s failed with %s; retrying in %.1fs (attempt %d/%d)',
              [aVerb,aURL,E.Message,lWait,lAttempt+1,FRetryPolicy.MaxRetries]);
            end;
        end;
        if Assigned(lResponse) then
          begin
          Result:=lResponse.StatusCode;
          lHeaders.Assign(lResponse.Headers);
          DoRequestDone(aVerb,aURL,Result,lStarted);
          if (Result=429) or (Result=503) then
            lWait:=RetryAfterSeconds(lHeaders)
          else if (Result>=500) and (Result<600) then
            lWait:=ComputeBackoff(lAttempt)
          else
            lDone:=True;
          if not lDone then
            if lAttempt>=FRetryPolicy.MaxRetries then
              lDone:=True
            else
              DoLog(gllWarning,'GitLab answered %d on %s %s; retrying in %.1fs (attempt %d/%d)',
                [Result,aVerb,aURL,lWait,lAttempt+1,FRetryPolicy.MaxRetries]);
          end;
      finally
        lResponse.Free;
        lRequest.Free;
      end;
      if not lDone then
        begin
        Pause(lWait);
        Inc(lAttempt);
        end;
    until lDone;
    if lAttempt>0 then
      DoLog(gllDebug,'%s %s answered %d after %d retries',[aVerb,aURL,Result,lAttempt]);
    if Assigned(aResponseHeaders) then
      aResponseHeaders.Assign(lHeaders);
    if (Result div 100)<>2 then
      Raise EGitLabHttpError.CreateStatus(Result,aURL,StreamText(lBody));
    if Assigned(aDest) then
      begin
      if lBody.Size>0 then
        aDest.CopyFrom(lBody,0);
      aDest.Position:=0;
      end;
  finally
    lHeaders.Free;
    lBody.Free;
  end;
end;


function TGitLabClient.UploadFile(const aURL, aLocalFileName, aRemoteFileName: String): TJSONStringType;

Var
  lObj : TJSONObject;
begin
  lObj:=UploadFileObject(aURL,aLocalFileName,aRemoteFilename);
  try
    Result:=lObj.Get('markdown','');
  finally
    lObj.Free;
  end;
end;


function TGitLabClient.UploadFileRaw(const aURL, aLocalFileName, aRemoteFileName: string): TJSONStringType;

Const
  CRLF = #13#10;
Var
  lText, lSep : string;
  lSrc, lDest : TRawByteStringStream;
  lFile : TFileStream;
begin
  lSep:=Format('%.8x_multipart_boundary',[Random($ffffff)]);
  lFile:=Nil;
  lDest:=Nil;
  lSrc:=TRawByteStringStream.Create('');
  try
    lFile:=TFileStream.Create(aLocalFileName,fmOpenRead or fmShareDenyWrite);
    lText:='--'+lSep+CRLF;
    lText:=lText+Format('Content-Disposition: form-data; name="%s"; filename="%s"'+CRLF,['file',aRemoteFileName]);
    lText:=lText+'Content-Type: application/octet-stream'+CRLF+CRLF;
    lSrc.WriteBuffer(lText[1],Length(lText));
    lFile.Seek(0,soFromBeginning);
    lSrc.CopyFrom(lFile,lFile.Size);
    lText:=CRLF+'--'+lSep+'--'+CRLF;
    lSrc.WriteBuffer(lText[1],Length(lText));
    lSrc.Position:=0;
    lDest:=TRawByteStringStream.Create('');
    DoResourceRequest('POST',aURL,lSrc,lDest,'multipart/form-data; boundary='+lSep);
    Result:=lDest.DataString;
  finally
    lDest.Free;
    lSrc.Free;
    lFile.Free;
  end;
end;


// Parses aJSON as an object; raises EGitLab naming aContext when it is not one.
function ParseObject(const aJSON: TJSONStringType; const aContext: String): TJSONObject;

var
  lData: TJSONData;
begin
  lData:=Nil;
  try
    lData:=GetJSON(aJSON);
    if not (lData is TJSONObject) then
      Raise EGitLab.Create('Not a JSON object');
    Result:=TJSONObject(lData);
  except
    on E : Exception do
      begin
      lData.Free;
      E.Message:='Invalid JSON returned by '+aContext+': '+E.Message;
      Raise;
      end;
  end;
end;


function TGitLabClient.UploadFileObject(const aURL, aLocalFileName, aRemoteFileName: String): TJSONObject;

begin
  Result:=ParseObject(UploadFileRaw(aURL,aLocalFileName,aRemoteFileName),'upload of '+aLocalFileName);
end;


function TGitLabClient.CreateResourceRaw(aName: String; aObj: TJSONObject): TJSONStringType;

Var
  lSrc, lDest : TStringStream;
begin
  lDest:=nil;
  lSrc:=Nil;
  if Assigned(aObj) then
    lSrc:=TStringStream.Create(aObj.AsJSON);
  try
    lDest:=TStringStream.Create('');
    CreateResource(aName,lSrc,lDest,'application/json');
    Result:=lDest.DataString;
  finally
    lSrc.Free;
    lDest.Free;
  end;
end;


function TGitLabClient.CreateResourceObject(aName: String; aObj: TJSONObject): TJSONObject;

begin
  Result:=ParseObject(CreateResourceRaw(aName,aObj),'Create of '+aName);
end;


function TGitLabClient.CreateResource(aName: String; aObj: TJSONObject): Int64;

Var
  lObj : TJSONObject;
begin
  lObj:=CreateResourceObject(aName,aObj);
  try
    Result:=lObj.Get('id',Int64(-1));
  finally
    lObj.Free;
  end;
end;


function TGitLabClient.UpdateResourceRaw(aName: String; aObj: TJSONObject): TJSONStringType;

Var
  lSrc, lDest : TStringStream;
begin
  lDest:=nil;
  lSrc:=TStringStream.Create(aObj.AsJSON);
  try
    lDest:=TStringStream.Create('');
    UpdateResource(aName,lSrc,lDest,'application/json');
    Result:=lDest.DataString;
  finally
    lSrc.Free;
    lDest.Free;
  end;
end;


function TGitLabClient.UpdateResource(aName: String; aObj: TJSONObject): Int64;

Var
  lObj : TJSONObject;
begin
  lObj:=UpdateResourceObject(aName,aObj);
  try
    Result:=lObj.Get('id',Int64(-1));
  finally
    lObj.Free;
  end;
end;


function TGitLabClient.UpdateResourceObject(aName: String; aObj: TJSONObject): TJSONObject;

begin
  Result:=ParseObject(UpdateResourceRaw(aName,aObj),'Update of '+aName);
end;


function TGitLabClient.GetSingleResource(aName: String; aParams: array of string): TJSONObject;

Var
  lStream : TStream;
  lData : TJSONData;
begin
  lData:=Nil;
  lStream:=TMemoryStream.Create;
  try
    GetResource(aName,aParams,lStream);
    try
      if lStream.Size>0 then
        lData:=GetJSON(lStream);
      if (lData<>Nil) and Not (lData is TJSONObject) then
        Raise EGitlab.Create('Not a JSON object '+lData.AsJSON);
      Result:=TJSONObject(lData);
    except
      On E :Exception do
        begin
        lData.Free;
        E.Message:='Error getting resource '+aName+': '+E.Message;
        Raise;
        end;
    end;
  finally
    lStream.Free;
  end;
end;


function TGitLabClient.GetResourceList(aName: String; aParams: array of string): TJSONArray;

Var
  lStream : TStream;
  lData : TJSONData;
begin
  lData:=Nil;
  lStream:=TMemoryStream.Create;
  try
    GetResource(aName,aParams,lStream);
    try
      lData:=GetJSON(lStream);
      if Not (lData is TJSONArray) then
        Raise EGitlab.Create('Not a JSON array '+lData.AsJSON);
      Result:=TJSONArray(lData);
    except
      On E :Exception do
        begin
        lData.Free;
        E.Message:='Error getting resource '+aName+': '+E.Message;
        Raise;
        end;
    end;
  finally
    lStream.Free;
  end;
end;


function TGitLabClient.GetObject(const aName: String; const aParams: array of string): TJSONObject;

begin
  Result:=GetSingleResource(aName,aParams);
  if Result=Nil then
    Raise EGitLab.Create('Empty answer for '+aName);
end;


function TGitLabClient.CreateURL(aName: string; aParams: array of string; useSUDO : Boolean = False): String;

Var
  lIndex : Integer;
begin
  Result:=FConfig.BaseURL;
  if (Result<>'') and (Result[Length(Result)]<>'/') then
    Result:=Result+'/';
  Result:=Result+aName;
  if (Length(aParams) mod 2<>0) then
    Raise EGitLab.Create('URL Parameters must come in key=value pairs');
  lIndex:=0;
  While lIndex<Length(aParams)-1 do
    begin
    if lIndex=0 then
      Result:=Result+'?'
    else
      Result:=Result+'&';
    Result:=Result+GitLabURLEncode(aParams[lIndex])+'='+GitLabURLEncode(aParams[lIndex+1]);
    inc(lIndex,2);
    end;
  if UseSUDO and (Sudo<>'') then
    begin
    if Length(aParams)=0 then
      Result:=Result+'?'
    else
      Result:=Result+'&';
    Result:=Result+'sudo='+GitLabURLEncode(Sudo);
    end;
end;


procedure TGitLabClient.CreateResource(aName: String; aSrc: TStream; ADest: TStream; aContentType: String);

begin
  DoResourceRequest('POST',aName,aSrc,aDest,aContentType);
end;


procedure TGitLabClient.DoResourceRequest(aVerb, aName: String; aSrc: TStream; ADest: TStream; aContentType: String);

var
  lUseSudo: Boolean;
begin
  lUseSudo:=(Sudo<>'') and not SameText(aVerb,'GET');
  try
    Execute(aVerb,CreateURL(aName,[],lUseSudo),aSrc,aDest,aContentType);
  except
    on E: EGitLabHttpError do
      begin
      if not (lUseSudo and ((E.StatusCode=403) or (E.StatusCode=404))) then
        Raise;
      DoLog(gllWarning,'SUDO request for %s failed, switching to non-sudo request',[Sudo]);
      Sudo:='';
      Execute(aVerb,CreateURL(aName,[]),aSrc,aDest,aContentType);
      end;
  end;
end;


procedure TGitLabClient.UpdateResource(aName: String; aSrc: TStream; ADest: TStream; aContentType: String);

begin
  DoResourceRequest('PUT',aName,aSrc,aDest,aContentType);
end;


procedure TGitLabClient.GetResource(aName: String; aParams: array of string; aResult: TStream);

begin
  Execute('GET',CreateURL(aName,aParams),Nil,aResult);
end;


function TGitLabClient.GetProjectResourceURL(aResource: string): String;

begin
  Result:=GetResourceURL(Format('projects/%d/%s/',[FConfig.ProjectID,aResource]))
end;


function TGitLabClient.GetResourceURL(aResource: string): String;

begin
  Result:=FConfig.BaseURL;
  if (Result<>'') and (Result[Length(Result)]<>'/') then
    Result:=Result+'/';
  Result:=Result+aResource;
end;


function TGitLabClient.FetchPage(const aResource: String; const aParams: array of string; aPage: Integer;
  out aNextPage: Integer): TJSONArray;

var
  lParams: array of string;
  lIndex, lTotal: Integer;
  lHeaders: TStringList;
  lStream: TMemoryStream;
  lData: TJSONData;
  lValue: String;
begin
  lParams:=Nil;
  SetLength(lParams,Length(aParams)+4);
  lParams[0]:='per_page';
  lParams[1]:=IntToStr(FPageSize);
  lParams[2]:='page';
  lParams[3]:=IntToStr(aPage);
  for lIndex:=0 to High(aParams) do
    lParams[lIndex+4]:=aParams[lIndex];
  lData:=Nil;
  lHeaders:=TStringList.Create;
  lStream:=TMemoryStream.Create;
  try
    Execute('GET',CreateURL(aResource,lParams),Nil,lStream,'',lHeaders);
    try
      lData:=GetJSON(lStream);
      if not (lData is TJSONArray) then
        Raise EGitLab.Create('Not a JSON array');
    except
      On E :Exception do
        begin
        lData.Free;
        E.Message:='Error getting resource '+aResource+': '+E.Message;
        Raise;
        end;
    end;
    Result:=TJSONArray(lData);
    if Result.Count=0 then
      aNextPage:=0
    else if FindHeader(lHeaders,'x-next-page',lValue) then
      aNextPage:=StrToIntDef(lValue,0)
    else if FindHeader(lHeaders,'x-total-pages',lValue) and (StrToIntDef(lValue,0)>0) then
      begin
      lTotal:=StrToIntDef(lValue,0);
      if aPage<lTotal then
        aNextPage:=aPage+1
      else
        aNextPage:=0;
      end
    else if Result.Count>=FPageSize then
      aNextPage:=aPage+1
    else
      aNextPage:=0;
    DoLog(gllDebug,'Fetched page %d of %s: %d items',[aPage,aResource,Result.Count]);
  finally
    lStream.Free;
    lHeaders.Free;
  end;
end;


function TGitLabClient.ForEachResource(aResource: String; aParams: array of string; CallBack: TResourceCallback): Integer;

Var
  lItems : TJSONArray;
  lIndex, lCount, lPage, lNext : Integer;
  lContinue : Boolean;
begin
  Result:=0;
  lPage:=1;
  lContinue:=True;
  while lContinue and (lPage>0) do
    begin
    lItems:=FetchPage(aResource,aParams,lPage,lNext);
    try
      lCount:=lItems.Count;
      lIndex:=0;
      While lContinue and (lIndex<lCount) do
        begin
        CallBack(Self,lPage,lIndex,lCount,lItems.Objects[lIndex],lContinue);
        Inc(lIndex);
        Inc(Result);
        end;
    finally
      lItems.Free;
    end;
    lPage:=lNext;
    end;
end;


function TGitLabClient.GetAllResources(const aResource: String; const aParams: array of string): TJSONArray;

var
  lItems: TJSONArray;
  lPage, lNext: Integer;
begin
  Result:=TJSONArray.Create;
  try
    lPage:=1;
    while lPage>0 do
      begin
      lItems:=FetchPage(aResource,aParams,lPage,lNext);
      try
        while lItems.Count>0 do
          Result.Add(lItems.Extract(0));
      finally
        lItems.Free;
      end;
      lPage:=lNext;
      end;
  except
    Result.Free;
    Raise;
  end;
  DoLog(gllDebug,'Fetched %d items from %s',[Result.Count,aResource]);
end;


procedure TGitLabClient.DeleteResource(aName: String);

begin
  DoResourceRequest('DELETE',aName,Nil,Nil,'');
end;


function TGitLabClient.GetCurrentUser: TJSONObject;

begin
  Result:=GetObject('user',[]);
end;


function TGitLabClient.GetGroups(aAllAvailable: Boolean): TJSONArray;

begin
  if aAllAvailable then
    Result:=GetAllResources('groups',['all_available','true'])
  else
    Result:=GetAllResources('groups',[]);
end;


function TGitLabClient.GetGroup(const aGroup: String): TJSONObject;

begin
  Result:=GetObject('groups/'+GitLabURLEncode(aGroup),[]);
end;


function TGitLabClient.GetProject(const aProject: String): TJSONObject;

begin
  Result:=GetObject('projects/'+GitLabURLEncode(aProject),[]);
end;


// Returns 'true' or 'false'.
function BoolParam(aValue: Boolean): String;

begin
  if aValue then
    Result:='true'
  else
    Result:='false';
end;


function TGitLabClient.GetGroupLabels(const aGroup: String; aIncludeAncestors: Boolean; aIncludeDescendants: Boolean;
  aOnlyGroupLabels: Boolean): TJSONArray;

begin
  Result:=GetAllResources('groups/'+GitLabURLEncode(aGroup)+'/labels',
    ['include_ancestor_groups',BoolParam(aIncludeAncestors),
     'include_descendant_groups',BoolParam(aIncludeDescendants),
     'only_group_labels',BoolParam(aOnlyGroupLabels)]);
end;


function TGitLabClient.GetProjectLabels(const aProject: String; aIncludeAncestors: Boolean): TJSONArray;

begin
  Result:=GetAllResources('projects/'+GitLabURLEncode(aProject)+'/labels',
    ['include_ancestor_groups',BoolParam(aIncludeAncestors)]);
end;


// Appends the name/value pair to aParams.
procedure AddParam(var aParams: TStringArray; const aName, aValue: String);

begin
  SetLength(aParams,Length(aParams)+2);
  aParams[High(aParams)-1]:=aName;
  aParams[High(aParams)]:=aValue;
end;


function TGitLabClient.GetGroupMilestones(const aGroup: String; aUpdatedAfter: TDateTime): TJSONArray;

var
  lParams: TStringArray;
begin
  lParams:=Nil;
  if aUpdatedAfter>0 then
    AddParam(lParams,'updated_after',FormatGitLabDateTime(aUpdatedAfter));
  Result:=GetAllResources('groups/'+GitLabURLEncode(aGroup)+'/milestones',lParams);
end;


function TGitLabClient.GetProjectMilestones(const aProject: String; aIncludeAncestors: Boolean;
  aUpdatedAfter: TDateTime): TJSONArray;

var
  lParams: TStringArray;
begin
  lParams:=Nil;
  if aIncludeAncestors then
    AddParam(lParams,'include_ancestors','true');
  if aUpdatedAfter>0 then
    AddParam(lParams,'updated_after',FormatGitLabDateTime(aUpdatedAfter));
  Result:=GetAllResources('projects/'+GitLabURLEncode(aProject)+'/milestones',lParams);
end;


// Returns the iterations at aResource; an empty array when GitLab answers 404.
function IterationsAt(aClient: TGitLabClient; const aResource: String; aIncludeAncestors: Boolean;
  aUpdatedAfter: TDateTime): TJSONArray;

var
  lParams: TStringArray;
begin
  lParams:=Nil;
  AddParam(lParams,'state','all');
  if aIncludeAncestors then
    AddParam(lParams,'include_ancestors','true');
  if aUpdatedAfter>0 then
    AddParam(lParams,'updated_after',FormatGitLabDateTime(aUpdatedAfter));
  try
    Result:=aClient.GetAllResources(aResource,lParams);
  except
    on E: EGitLabHttpError do
      begin
      if E.StatusCode<>404 then
        Raise;
      aClient.DoLog(gllWarning,'Iterations not available for %s (requires Premium or Ultimate)',[aResource]);
      Result:=TJSONArray.Create;
      end;
  end;
end;


function TGitLabClient.GetGroupIterations(const aGroup: String; aUpdatedAfter: TDateTime): TJSONArray;

begin
  Result:=IterationsAt(Self,'groups/'+GitLabURLEncode(aGroup)+'/iterations',False,aUpdatedAfter);
end;


function TGitLabClient.GetProjectIterations(const aProject: String; aIncludeAncestors: Boolean;
  aUpdatedAfter: TDateTime): TJSONArray;

begin
  Result:=IterationsAt(Self,'projects/'+GitLabURLEncode(aProject)+'/iterations',aIncludeAncestors,aUpdatedAfter);
end;


procedure TGitLabClient.DownloadUpload(aOwnerKind: TGitLabUploadOwner; const aOwner, aSecret, aFileName: String;
  aDest: TStream; out aContentType: String);

const
  CKinds: array[TGitLabUploadOwner] of String = ('projects', 'groups');
var
  lHeaders: TStringList;
begin
  lHeaders:=TStringList.Create;
  try
    Execute('GET',CreateURL(Format('%s/%s/uploads/%s/%s',[CKinds[aOwnerKind],GitLabURLEncode(aOwner),
      GitLabURLEncode(aSecret),GitLabURLEncode(aFileName)]),[]),Nil,aDest,'',lHeaders);
    aContentType:=HeaderValue(lHeaders,'Content-Type');
  finally
    lHeaders.Free;
  end;
end;


initialization
  Randomize;
end.
