{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2019 by the Free Pascal development team

    Classes to implement a file serving mechanism.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$mode objfpc}
{$h+}
{$modeswitch advancedrecords}

{$IFNDEF FPC_DOTTEDUNITS}
unit FpWebFile;
{$ENDIF FPC_DOTTEDUNITS}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses System.SysUtils, System.Classes, FpWeb.Http.Defs, FpWeb.Http.Base, FpWeb.Route, System.Types;
{$ELSE FPC_DOTTEDUNITS}
uses SysUtils, Classes, httpdefs, fphttp, httproute, types;
{$ENDIF FPC_DOTTEDUNITS}

Type
  EFileLocation = class(EHTTP);

  TSimpleFileLog = Procedure (EventType : TEventType; Const Msg : String) of object;

  { TFPCustomFileModule }

  TFPCustomFileModule = Class(TCustomHTTPModule)
  private
    class var _globalHeaders : TstringList;
  private
    FCacheControlMaxAge: Integer;
    FScriptName:string;
    // BaseURL without the script name: the key of the location in Locations.
    function LocationKey: String;
  Protected
    // Determine filename frome request.
    Function GetRequestFileName(Const ARequest : TRequest) : String; virtual;
    // Map request filename to physical filename.
    Function MapFileName(Const AFileName : String) : String; virtual;
    // Override to implement security. Returns true by default.
    Function AllowFile(Const AFileName : String) : Boolean; virtual;
    // Actually Send file to client.
    Procedure SendFile(Const AFileName : String; AResponse : TResponse); virtual;
    // Return HTML listing the contents of directory aDir. aBaseURL is the request path (trailing /).
    function GetDirectoryListing(const aDir, aBaseURL : String) : String; virtual;
    // Send a generated directory listing for a directory request. Returns True when it handled the request.
    function ServeDirectoryListing(aRequest : TRequest; const aFileName : String; aResponse : TResponse) : Boolean; virtual;
    // Prepare response. This can be overridden to add headers
    procedure PrepareResponse(aResponse: TResponse); virtual;
  Public
    Constructor CreateNew(AOwner: TComponent; CreateMode: Integer); override; overload;
    // Overrides TCustomHTTPModule to implement file serving.
    Procedure HandleRequest(ARequest : TRequest; AResponse : TResponse); override;
    Property CacheControlMaxAge : Integer Read FCacheControlMaxAge Write FCacheControlMaxAge;
  Public
    Type
      TPrepareFileResponseCallback = procedure(Sender : TObject; aResponse : TResponse) of object;
    Class Var
      // If you want some logging, set this.
      OnLog : TSimpleFileLog;
      // If you want to customize the response, call this.
      OnPrepareResponse : TPrepareFileResponseCallback;
      // If set, a directory request with no index page returns a generated file listing.
      AllowDirectoryListing : Boolean;
      // You can add some global headers.
    class procedure RegisterGlobalResponseHeader(const aName,aValue : String);
  Published
    Property CORS;
    property Kind;
    Property BaseURL;
    Property AfterInitModule;
  end;
  TFPCustomFileModuleClass = Class of TFPCustomFileModule;

  TFPWebFileLocationAPIModule = Class;
  TFPWebFileLocationAPIModuleClass = Class of TFPWebFileLocationAPIModule;

  { TFPWebFileLocationAPIModule }

  TFPWebFileLocationAPIModule = class(TCustomHTTPModule)
  Private
    Class Var APIPassword : String;
  Private
    FCors: TCORSSupport;
    procedure SetCors(AValue: TCORSSupport);
  Protected
    function IsLocationAllowed(const aPath: String): boolean; virtual;
    procedure CreateLocation(ARequest: TRequest; AResponse: TResponse); virtual;
    procedure DeleteLocation(ARequest: TRequest; AResponse: TResponse); virtual;
    procedure GetLocations(ARequest: TRequest; AResponse: TResponse); virtual;
    procedure UpdateLocation(ARequest: TRequest; AResponse: TResponse); virtual;
    Function IsRequestAuthenticated(aRequest : TRequest): Boolean; virtual; deprecated 'Use overload with isRead';
    Function IsRequestAuthenticated(aRequest : TRequest; aIsRead : Boolean): Boolean; virtual;
    class procedure HandleFileLocationAPIModuleRequest(ARequest: TRequest; AResponse: TResponse); static;
  Public
    Class var LocationAPIModuleClass : TFPWebFileLocationAPIModuleClass;
    class var AllowedBaseDirs : TStringDynArray;
    // Excluded has priority over allowed.
    class var ExcludedBaseDirs : TStringDynArray;
    class var AllowKeyInQueryField : Boolean;
  Public
    Constructor CreateNew(aOwner : TComponent; CreateMode: Integer); override;
    Destructor Destroy; override;
    Procedure HandleRequest(ARequest : TRequest; AResponse : TResponse); override;
    Class procedure RegisterFileLocationAPI(Const aPath,aPassword : String);
    Property CORS : TCORSSupport Read FCors Write SetCors;
  end;

  TSimpleFileModule = Class;
  TSimpleFileModuleClass = class of TSimpleFileModule;

  { TSimpleFileModule }

  TSimpleFileModule = class(TFPCustomFileModule,IRouteInterface)
  Private
    class var
      FPrivateRoute : THTTPRoute;
  private
    FRequestedFileName,
    FMappedFileName : String;
    class procedure HandleSimpleFileRequest(ARequest: TRequest; AResponse: TResponse); static;
  Protected
    Function AllowFile(Const AFileName : String) : Boolean; override;
    Function MapFileName(Const AFileName : String) : String; override;
    Function GetRequestFileName(Const ARequest : TRequest) : String; override;
  Public
  Class var
    // Where to serve files from
    BaseDir : String;
    // For directories, convert to index.html if this is set.
    IndexPageName : String;
    DefaultSimpleFileModuleClass: TSimpleFileModuleClass;
    Class Procedure RegisterDefaultRoute(OverAllDefault : Boolean = True);
    Class function DefaultRouteActive : Boolean;
  end;

Var
  // Set this if you want a descendent class to serve the files.
  // You can use this to customize the behaviour in the descendent, for instance if you have multiple virtual hosts.
  DefaultFileModuleClass : TFPCustomFileModuleClass = TFPCustomFileModule;
  // Setting this will load mime types from that file.
  MimeTypesFile : string;
  DefaultCacheControlMaxAge : Integer = 0;

// use this to map locations (relative to BaseURL of the application) to physical directories.
// More than one location can be registered. Directory must exist, location must not have / or \
Procedure RegisterFileLocation(Const ALocation,ADirectory : String);
Procedure UnRegisterFileLocation(Const ALocation: String);

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.StrUtils, FpWeb.MimeTypes, FpWeb.Http.Protocol, FpJson.Data, FpWeb.Http.Json;
{$ELSE FPC_DOTTEDUNITS}
uses strutils, fpmimetypes, httpprotocol, fpjson, httpjson;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrNoLocation = 'Cannot register an empty location.';
  SErrInvalidLocation = 'Location %s contains invalid characters.';
  SErrInvalidDirectory = 'Directory "%s" does not exist';
  SErrNeedAPath = 'Need a path for the API';
  SErrRequiredField = 'Field "%s" is required';



Var
  Locations : TStrings;
  MimeLoaded : Boolean;

Procedure CheckMimeLoaded;
begin
  If (Not MimeLoaded) and (MimeTypesFile<>'') then
    begin
    MimeTypes.LoadFromFile(MimeTypesFile);
    MimeLoaded:=true;
    end;
end;

Procedure SetFileLocationPath(Const ALocation,ADirectory : String);

begin
  Locations.Values[IncludeHTTPPathDelimiter(ALocation)]:=aDirectory
end;

Procedure RegisterFileLocation(Const ALocation,ADirectory : String);

Var
  D,BaseDir : String;
  C : TFPCustomFileModuleClass;

begin
  if (ALocation='') then
    Raise HTTPError.Create(SErrNoLocation);
  if Pos('/',ALocation)<>0 then
    Raise HTTPError.CreateFmt(SErrInvalidLocation,[aLocation]);
  if (Locations=Nil) then
    Locations:=TStringList.Create;
  C:=DefaultFileModuleClass;
  if C=Nil then
    C:=TFPCustomFileModule;
  BaseDir:=ExtractFilePath(ParamStr(0));
  if (ADirectory='') then
    setFileLocationPath(aLocation,BaseDir)
  else
    begin
    D:=ADirectory;
    if (D<>ExpandFileName(D)) then
      D:=BaseDir+D;
    if not DirectoryExists(D) then
      Raise HTTPError.CreateFmt(SErrInvalidDirectory,[D]);
    SetFileLocationPath(ALocation,IncludeTrailingPathDelimiter(D));
    end;
  RegisterHTTPModule(ALocation,C,true);
  ModuleFactory.MoveModuleBeforeDefault(ALocation);
end;

Function IndexOfFileLocation(const ALocation: String) : Integer;

begin
  if Not Assigned(Locations) then
    Result:=-1
  else
    Result:=Locations.IndexOfName(IncludeHTTPPathDelimiter(ALocation))
end;

procedure UnRegisterFileLocation(const ALocation: String);

Var
  Idx : Integer;

begin
  if Not Assigned(Locations) then
    Exit;
  Idx:=IndexOfFileLocation(aLocation);
  if Idx<>-1 then
    begin
    Locations.Delete(Idx);
    ModuleFactory.RemoveModule(aLocation);
    end;
end;

{ TSimpleFileModule }

Class Procedure TSimpleFileModule.HandleSimpleFileRequest(ARequest : TRequest; AResponse : TResponse); static;

Var
  aClass : TSimpleFileModuleClass;

begin
  aClass:=DefaultSimpleFileModuleClass;
  if aClass=Nil then
    aClass:=TSimpleFileModule;
  With aClass.CreateNew(Nil) do
    try
      HandleRequest(ARequest,AResponse);
    finally
      Free;
    end;
end;


function TSimpleFileModule.AllowFile(const AFileName: String): Boolean;

Var
  FN : String;

begin
  FN:=ExpandFileName(aFileName);
  FN:=ExtractRelativepath(IncludeTrailingPathDelimiter(BaseDir),FN);
  Result:=Pos('..'+PathDelim,FN)=0;
end;

function TSimpleFileModule.MapFileName(const AFileName: String): String;

begin
  Result:=AFileName;
  While (Result<>'') and (Result[1]='/') do
    Delete(Result,1,1);
  Result:=ExpandFileName(IncludeTrailingPathDelimiter(BaseDir)+Result);
  FRequestedFileName:=AFileName;
  FMappedFileName:=Result;
end;

function TSimpleFileModule.GetRequestFileName(const ARequest: TRequest): String;
begin
  Result:=inherited GetRequestFileName(ARequest);
  if (IndexPageName<>'') and ((Result='') or (Result[Length(Result)]='/')) then
    Result:=Result+IndexPageName;
end;

class procedure TSimpleFileModule.RegisterDefaultRoute(OverAllDefault : Boolean = True);
begin
  if BaseDir='' then
    BaseDir:=IncludeTrailingPathDelimiter(GetCurrentDir);
  FPrivateRoute:=httprouter.RegisterRoute('/*',@HandleSimpleFileRequest);
  if OverallDefault then
    FPrivateRoute.Default:=True;
end;

class function TSimpleFileModule.DefaultRouteActive: Boolean;
begin
  Result:=FPrivateRoute<>Nil;
end;

function TFPCustomFileModule.GetRequestFileName(const ARequest: TRequest): String;

  procedure sb;

  begin
    If (Result<>'') and (Result[1]='/') then
      Delete(Result,1,1);
  end;

Var
  P : Integer;

begin
  Result:=ARequest.PathInfo;
  If (Result='') then
    Result:=ARequest.URI;
  // Drop any query string before mapping to a file name.
  P:=Pos('?',Result);
  if P>0 then
    Result:=Copy(Result,1,P-1);
  sb;
  If (BaseURL<>'') and (Pos(BaseURL,Result)=1) then
    Delete(Result,1,Length(BaseURL));
  sb;
  // Percent-decode the path. Unlike form data, '+' stays literal in a path.
  Result:=HTTPDecode(Result,False);
end;

function TFPCustomFileModule.LocationKey: String;

begin
  if FScriptName<>'' then
    Result:=Copy(BaseURL,Length(FScriptName)+2,MaxInt)
  else
    Result:=BaseURL;
end;


function TFPCustomFileModule.MapFileName(const AFileName: String): String;

Var
  D,localBaseURL : String;

begin
  if (BaseURL='') then
    Result:=AFileName
  else
    begin
    localBaseURL:=LocationKey;
    D:=Locations.Values[localBaseURL];
    If (D='') then
      Result:=''
    else
      begin
      if FScriptName<>'' then
        Result:=D+Copy(AFileName,Length(localBaseURL)+1,MaxInt)
      else
        Result:=D+AFileName;
      Result:=ExpandFileName(Result);
      end;
    end;
end;

function TFPCustomFileModule.AllowFile(const AFileName: String): Boolean;

Var
  BaseDir,FN : String;

begin
  FN:=ExpandFileName(aFileName);
  if (BaseURL='') then
    BaseDir:=ExtractFilePath(Paramstr(0))
  else
    begin
    BaseDir:=Locations.Values[LocationKey];
    if (BaseDir='') then
      BaseDir:=ExtractFilePath(Paramstr(0))
    end;
  FN:=ExtractRelativepath(BaseDir,FN);
  Result:=Pos('..'+PathDelim,FN)=0;
end;

procedure TFPCustomFileModule.SendFile(const AFileName: String; AResponse: TResponse);

Var
  F : TFileStream;

begin
  CheckMimeLoaded;
  AResponse.ContentType:=MimeTypes.GetMimeType(ExtractFileExt(AFileName));
  If (AResponse.ContentType='') then
    AResponse.ContentType:='Application/octet-stream';
  if CacheControlMaxAge>0 then
    aResponse.CacheControl:=Format('max-age=%d',[CacheControlMaxAge]);
  F:=TFileStream.Create(AFileName,fmOpenRead or fmShareDenyWrite);
  try
    AResponse.ContentStream:=F; // Sets size
    AResponse.SendContent;
    AResponse.ContentStream:=Nil;
    // We set it again so an after request interceptor can see it
    AResponse.ContentLength:=F.Size;
  finally
    F.Free;
  end;
end;

function TFPCustomFileModule.GetDirectoryListing(const aDir, aBaseURL: String): String;

  function EncHTML(const S : String) : String;

  begin
    Result:=StringReplace(S,'&','&amp;',[rfReplaceAll]);
    Result:=StringReplace(Result,'<','&lt;',[rfReplaceAll]);
    Result:=StringReplace(Result,'>','&gt;',[rfReplaceAll]);
    Result:=StringReplace(Result,'"','&quot;',[rfReplaceAll]);
  end;

Var
  lRec : TSearchRec;
  lDirs,lFiles : TStringList;
  S,lTitle,lSafeBase : String;
  B : TStringBuilder;

begin
  lDirs:=TStringList.Create;
  lFiles:=TStringList.Create;
  B:=TStringBuilder.Create;
  try
    lDirs.Sorted:=True;
    lFiles.Sorted:=True;
    if FindFirst(aDir+AllFilesMask,faAnyFile,lRec)=0 then
      try
        Repeat
          if (lRec.Name<>'.') and (lRec.Name<>'..') then
            if (lRec.Attr and faDirectory)<>0 then
              lDirs.Add(lRec.Name)
            else
              lFiles.Add(lRec.Name);
        Until FindNext(lRec)<>0;
      finally
        FindClose(lRec);
      end;
    lTitle:='Index of '+aBaseURL;
    B.Append('<!DOCTYPE html>'+sLineBreak);
    B.Append('<html>'+sLineBreak+'<head>'+sLineBreak);
    B.Append('<meta charset="utf-8">'+sLineBreak);
    B.Append('<title>'+EncHTML(lTitle)+'</title>'+sLineBreak);
    B.Append('</head>'+sLineBreak+'<body>'+sLineBreak);
    B.Append('<h1>'+EncHTML(lTitle)+'</h1>'+sLineBreak);
    B.Append('<ul>'+sLineBreak);
    if aBaseURL<>'/' then
      B.Append('<li><a href="../">../</a></li>'+sLineBreak);
    // Percent-encode each name for the href. '%' is marked unsafe so a literal '%'
    // in a name round-trips through GetRequestFileName's HTTPDecode.
    lSafeBase:=EncHTML(aBaseURL);
    For S in lDirs do
      B.Append('<li><a href="'+lSafeBase+HTTPEncode(S,[Ord('%')],False)+'/">'+EncHTML(S)+'/</a></li>'+sLineBreak);
    For S in lFiles do
      B.Append('<li><a href="'+lSafeBase+HTTPEncode(S,[Ord('%')],False)+'">'+EncHTML(S)+'</a></li>'+sLineBreak);
    B.Append('</ul>'+sLineBreak+'</body>'+sLineBreak+'</html>'+sLineBreak);
    Result:=B.ToString;
  finally
    B.Free;
    lFiles.Free;
    lDirs.Free;
  end;
end;


function TFPCustomFileModule.ServeDirectoryListing(aRequest: TRequest; const aFileName: String; aResponse: TResponse): Boolean;

Var
  lDir,lRaw,lBase : String;
  P : Integer;

begin
  Result:=False;
  if not AllowDirectoryListing then
    Exit;
  // Determine the physical directory this request maps to, if it is a directory request.
  if DirectoryExists(aFileName) then
    lDir:=aFileName
  else
    begin
    lRaw:=aRequest.PathInfo;
    if lRaw='' then
      lRaw:=aRequest.URI;
    // A trailing slash (or root) means a directory was requested; GetRequestFileName
    // appended the (missing) index page name, so strip it back to the directory.
    if (lRaw='') or (lRaw[Length(lRaw)]='/') then
      lDir:=ExtractFileDir(aFileName)
    else
      Exit;
    end;
  if not DirectoryExists(lDir) then
    Exit;
  lDir:=IncludeTrailingPathDelimiter(lDir);
  if not AllowFile(lDir) then
    Exit;
  // Build the base URL for hrefs from the request path, forcing a trailing slash.
  lBase:=aRequest.PathInfo;
  if lBase='' then
    lBase:=aRequest.URI;
  P:=Pos('?',lBase);
  if P>0 then
    lBase:=Copy(lBase,1,P-1);
  if lBase='' then
    lBase:='/';
  if lBase[1]<>'/' then
    lBase:='/'+lBase;
  lBase:=IncludeHTTPPathDelimiter(lBase);
  PrepareResponse(aResponse);
  if aResponse.ContentSent then
    Exit(True);
  aResponse.ContentType:='text/html; charset=utf-8';
  aResponse.Content:=GetDirectoryListing(lDir,lBase);
  aResponse.ContentLength:=Length(aResponse.Content);
  aResponse.SendContent;
  Result:=True;
end;


procedure TFPCustomFileModule.PrepareResponse(aResponse: TResponse);

var
  I : Integer;
  N,V : String;

begin
  if Assigned(_globalHeaders) then
    For I:=0 to _GlobalHeaders.Count-1 do
      begin
      _GlobalHeaders.GetNameValue(I,N,V);
      aResponse.CustomHeaders.Values[N]:=V;
      end;
  if Assigned(OnPrepareResponse) then
     OnPrepareResponse(Self,aResponse);
end;

constructor TFPCustomFileModule.CreateNew(AOwner: TComponent; CreateMode: Integer);
begin
  inherited CreateNew(aOwner,CreateMode);
  CacheControlMaxAge:=DefaultCacheControlMaxAge;
  Kind:=wkOneShot;
end;


procedure TFPCustomFileModule.HandleRequest(ARequest: TRequest; AResponse: TResponse);

Var
  RFN,FN : String;

begin
  FScriptName:=ARequest.ScriptName;
  If CompareText(ARequest.Method,'GET')<>0 then
    begin
    AResponse.SetStatus(405,True);
    Exit;
    end;
  RFN:=GetRequestFileName(ARequest);
  if (RFN='') and Not AllowDirectoryListing then
    begin
    AResponse.SetStatus(400,True);
    if Assigned (OnLog) then
      OnLog(etInfo,Format('%d serving "%s"',[AResponse.Code,aRequest.URL]));
    exit;
    end;
  FN:=MapFileName(RFN);
  if (FN='') or not AllowFile(FN) then
    begin
    AResponse.SetStatus(403,True);
    if Assigned (OnLog) then
      OnLog(etInfo,Format('%d serving "%s"',[AResponse.Code,aRequest.URL]));
    exit;
    end;
  if  not FileExists(FN) then
    begin
    if AllowDirectoryListing and ServeDirectoryListing(aRequest,FN,aResponse) then
      begin
      if Assigned (OnLog) then
        OnLog(etInfo,Format('%d listing "%s"',[AResponse.Code,aRequest.URL]));
      exit;
      end;
    AResponse.SetStatus(404,True);
    if Assigned (OnLog) then
      OnLog(etInfo,Format('%d serving "%s"',[AResponse.Code,aRequest.URL]));
    exit;
    end;
  PrepareResponse(aResponse);
  if not aResponse.ContentSent then
    SendFile(FN,AResponse)
  else if Assigned (OnLog) then
    OnLog(etInfo,Format('Skipping serving "%s", handled in user code',[aRequest.URL]));
  if Assigned (OnLog) then
    OnLog(etInfo,Format('%d serving "%s" -> "%s"',[AResponse.Code,RFN,FN]));
end;

class procedure TFPCustomFileModule.RegisterGlobalResponseHeader(const aName, aValue: String);
begin
  if not assigned(_GlobalHeaders) then
    begin
    _globalHeaders:=TStringList.Create;
    _globalHeaders.NameValueSeparator:=':';
    end;
  _GlobalHeaders.Values[aName]:=aValue;
end;

procedure TFPWebFileLocationAPIModule.SetCors(AValue: TCORSSupport);
begin
  if FCors=AValue then Exit;
  FCors.Assign(AValue);
end;

class procedure TFPWebFileLocationAPIModule.HandleFileLocationAPIModuleRequest(ARequest: TRequest; AResponse: TResponse);

Var
  aClass : TFPWebFileLocationAPIModuleClass;

begin
  aClass:=LocationAPIModuleClass;
  if aClass=Nil then
    aClass:=TFPWebFileLocationAPIModule;
  With aClass.CreateNew(Nil) do
    try
      HandleRequest(aRequest,aResponse);
    finally
      Free
    end;
end;

constructor TFPWebFileLocationAPIModule.CreateNew(aOwner: TComponent; CreateMode: Integer);
begin
  inherited CreateNew(aOwner,CreateMode);
  FCors:=TCORSSupport.Create;
  FCors.Enabled:=True;
  FCors.Options:=[coAllowCredentials];
  FCors.AllowedOrigins:='localhost';
end;

destructor TFPWebFileLocationAPIModule.Destroy;
begin
  FreeAndNil(FCors);
  inherited Destroy;
end;

Type

  { TLocationData }

  TLocationData = Record
    Location : String;
    Path : String;
    Procedure Verify;
    Procedure FromJSON(aJSON : TJSONObject);
    Procedure ToJSON(aJSON : TJSONObject);
  end;

{ TLocationData }

procedure TLocationData.Verify;

  Procedure DoError(aFmt, aField : String);

  Var
    E : EFileLocation;

  begin
    E:=EFileLocation.CreateFmt(aFmt,[aField]);
    E.StatusText:='BAD REQUEST';
    E.StatusCode:=400;
    Raise E;
  end;

begin
  if Location='' then
    DoError(SErrRequiredField,'location');
  if Path='' then
    DoError(SErrRequiredField,'path');
  if Pos('/',Location)<>0 then
    DoError(SErrInvalidLocation,Location);
  if not DirectoryExists(Path) then
    DoError(SErrInvalidDirectory,Location);
end;

procedure TLocationData.FromJSON(aJSON: TJSONObject);

begin
  Location:=aJSON.Get('location','');
  Path:=aJSON.Get('path','');
end;

procedure TLocationData.ToJSON(aJSON: TJSONObject);
begin
  aJSON.Add('location',Location);
  aJSON.Add('path',path);
end;

function TFPWebFileLocationAPIModule.IsLocationAllowed(const aPath : String) : boolean;


  Function IsBelow(const aParent,aChild : String) : boolean;
  var
    lParent : string;
  begin
    lParent:=IncludeTrailingPathDelimiter(ExpandFileName(aParent));
    {$IFDEF UNIX}
    Result:=StartsStr(lParent,aChild);
    {$ELSE}
    Result:=StartsText(lParent,aChild);
    {$ENDIF}
  end;

var
  lPath,S : String;

begin
  Result:=(Length(AllowedBaseDirs)=0) and (Length(ExcludedBaseDirs)=0);
  // Resolves '.' and '..' and makes a relative path absolute
  lPath:=IncludeTrailingPathDelimiter(ExpandFileName(aPath));
  if Result then
    exit;
  for S in ExcludedBaseDirs do
    begin
    Result:=Not IsBelow(S,lPath);
    if Not Result then
      Exit;
    end;
  for S in AllowedBaseDirs do
    begin
    Result:=IsBelow(S,lPath);
    if Result then
      Exit;
    end;
end;

procedure TFPWebFileLocationAPIModule.CreateLocation(ARequest: TRequest; AResponse: TResponse);

Var
  aJSON : TJSONObject;
  aLoc : TLocationData;

begin
  aJSON:=aRequest.ContentAsJSONObject;
  try
    ALoc.FromJSON(aJSON);
    ALoc.Verify;
    if not isLocationAllowed(Aloc.Path) then
      aResponse.SetStatus(400,True)
    else
      begin
      RegisterFileLocation(aLoc.Location,Aloc.Path);
      aJSON.Clear;
      aLoc.ToJSON(aJSON);
      aResponse.ContentAsJSON:=aJSON;
      aResponse.SetStatus(201,True);
      end;
  finally
    aJSON.Free;
  end;
end;

procedure TFPWebFileLocationAPIModule.UpdateLocation(ARequest: TRequest; AResponse: TResponse);

Var
  aJSON : TJSONObject;
  aLoc : TLocationData;
  aOldLoc : String;
  Idx: Integer;

begin
  aJSON:=aRequest.ContentAsJSONObject;
  try
    ALoc.FromJSON(aJSON);
    aOldLoc:=aRequest.RouteParams['location'];
    if aOldLoc='' then // Location name in payload
      aOldLoc:=aLoc.Location;
    if aLoc.Location='' then // Only path in payload
      aLoc.Location:=aOldLoc;
    ALoc.Verify;
    if not isLocationAllowed(Aloc.Path) then
      aResponse.SetStatus(400,True)
    else
      begin
      Idx:=IndexOfFileLocation(aOldLoc);
      if Idx=-1 then
        aResponse.SetStatus(404,True)
      else  if not SameText(aOldLoc,aLoc.Location) then
        begin
        UnRegisterFileLocation(aOldLoc);
        RegisterFileLocation(aLoc.Location,Aloc.Path);
        end
      else
        SetFileLocationPath(aLoc.Location,aLoc.Path);
      aJSON.Clear;
      aLoc.ToJSON(aJSON);
      aResponse.ContentAsJSON:=aJSON;
      aResponse.SendContent;
      end;
  finally
    aJSON.Free;
  end;
end;

function TFPWebFileLocationAPIModule.IsRequestAuthenticated(aRequest: TRequest): Boolean;

begin
  Result:=IsRequestAuthenticated(aRequest,True); // Old behaviour
end;

function TFPWebFileLocationAPIModule.IsRequestAuthenticated(aRequest: TRequest; aIsRead: Boolean): Boolean;
Var
  aAuth : String;

begin
  // Without password only reads are allowed
  if APIPassword='' then
    Exit(aIsRead);
  aAuth:=aRequest.Authorization;
  if (aAuth<>'') and SameText(ExtractWord(1,aAuth,[' ']),'Bearer') then
    aAuth:=ExtractWord(2,aAuth,[' '])
  else if AllowKeyInQueryField then
    aAuth:=aRequest.QueryFields.Values['APIKey'];
  Result:=SecureCompare(aAuth,APIPassword);
end;


procedure TFPWebFileLocationAPIModule.DeleteLocation(ARequest: TRequest; AResponse: TResponse);

Var
  aOldLoc : String;
  Idx: Integer;

begin
  aOldLoc:=aRequest.RouteParams['location'];
  if aOldLoc='' then
    aResponse.SetStatus(400,True)
  else
    begin
    Idx:=IndexOfFileLocation(aOldLoc);
    if Idx=-1 then
      aResponse.SetStatus(404,True)
    else
      begin
      UnRegisterFileLocation(aOldLoc);
      aResponse.SetStatus(204,True);
      end;
    end;
end;

procedure TFPWebFileLocationAPIModule.GetLocations(ARequest: TRequest; AResponse: TResponse);

Var
  Res,Loc : TJSONObject;
  Arr: TJSONArray;
  I : Integer;
  aLoc : TLocationData;

begin
  Res:=TJSONObject.Create;
  try
    Arr:=TJSONArray.Create;
    Res.Add('data',Arr);
    if Assigned(Locations) then
      For I:=0 to Locations.Count-1 do
        begin
        Loc:=TJSONObject.Create;
        Arr.Add(Loc);
        with aLoc do
          begin
          Locations.GetNameValue(I,Location,Path);
          aLoc.Location:=ExcludeHTTPPathDelimiter(aLoc.Location);
          aLoc.ToJSON(Loc);
          end;
        end;
    if TSimpleFileModule.DefaultRouteActive then
      begin
      Loc:=TJSONObject.Create;
      Arr.Add(Loc);
      aLoc.Location:='*';
      aLoc.Path:=TSimpleFileModule.BaseDir;
      aLoc.ToJSON(Loc);
      end;
    aResponse.SetContentFromJSON(Res,aRequest.QueryFields.Values['fmt']='1');
    aResponse.SendContent;
  finally
    Res.Free;
  end;
end;

procedure TFPWebFileLocationAPIModule.HandleRequest(ARequest: TRequest; AResponse: TResponse);
var
  IsRead : Boolean;

begin
  isRead:=IndexText(aRequest.Method,['GET','HEAD','OPTIONS'])<>-1;
  if Not IsRequestAuthenticated(aRequest,IsRead) then
    begin
    aResponse.SetStatus(401,True);
    exit;
    end
  else
    Cors.HandleRequest(aRequest,aResponse,[]);
  try
    Case UpperCase(ARequest.Method) of
      'GET'    : GetLocations(ARequest,aResponse);
      'POST'   : CreateLocation(ARequest,aResponse);
      'PUT'    : UpdateLocation(aRequest,aResponse);
      'DELETE' : DeleteLocation(aRequest,aResponse);
      'OPTIONS' :  Cors.HandleRequest(aRequest,aResponse,[hcSend]);
    else
      aResponse.SetStatus(405);
    end;
  except
    on E : Exception do
      aResponse.SendExceptionJSON(E);
  end;
end;

class procedure TFPWebFileLocationAPIModule.RegisterFileLocationAPI(const aPath, aPassword: String);

Var
  P : String;

begin
  APIPassword:=aPassword;
  if aPath='' then
    Raise EFileLocation.Create(SErrNeedAPath);
  P:=aPath;
  if P[1]<>'/' then
    P:='/'+P;
  httprouter.RegisterRoute(P,@HandleFileLocationAPIModuleRequest); // Get and post
  httprouter.RegisterRoute(IncludeHTTPPathDelimiter(P)+':Location',@HandleFileLocationAPIModuleRequest); // Put & Delete
end;


initialization

finalization
  FreeAndNil(Locations);
  FreeAndNil(TFPCustomFileModule._globalHeaders);
  TFPWebFileLocationAPIModule.AllowKeyInQueryField:=False;
end.
