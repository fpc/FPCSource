{
    $Id: header,v 1.1 2000/07/13 06:33:45 michael Exp $
    This file is part of the Free Component Library (Fcl)
    Copyright (c) 1999-2000 by the Free Pascal development team

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{

    HTTPDefs: Basic HTTP protocol declarations and classes

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{$mode objfpc}
{$modeswitch advancedrecords}
{$H+}
{ $DEFINE CGIDEBUG}
{$IFNDEF FPC_DOTTEDUNITS}
unit HTTPDefs;
{$ENDIF FPC_DOTTEDUNITS}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses System.TypInfo, System.Classes, System.SysUtils, FpWeb.Http.Protocol, Fcl.UriParser;
{$ELSE FPC_DOTTEDUNITS}
uses typinfo, Classes, Sysutils, httpprotocol, uriparser;
{$ENDIF FPC_DOTTEDUNITS}

const
  DefaultTimeOut = 15;
  DefaultMaxBodySize = MaxInt;
  DefaultMaxUploadFiles = 256;
  DefaultMaxUploadFileSize = MaxInt;
  DefaultMaxMimeParts = 10000;
  SFPWebSession  = 'FPWebSession'; // Cookie name for session.


  fieldAccept = HeaderAccept deprecated;
  FieldAcceptCharset = HeaderAcceptCharset deprecated;
  FieldAcceptEncoding = HeaderAcceptEncoding deprecated;
  FieldAcceptLanguage = HeaderAcceptLanguage deprecated;
  FieldAcceptRanges = HeaderAcceptRanges deprecated;
  FieldAge = HeaderAge deprecated;
  FieldAllow = HeaderAllow deprecated;
  FieldAuthorization = HeaderAuthorization deprecated;
  FieldCacheControl = HeaderCacheControl deprecated;
  FieldConnection = HeaderConnection deprecated;
  FieldContentEncoding = HeaderContentEncoding deprecated;
  FieldContentLanguage = HeaderContentLanguage deprecated;
  FieldContentLength = HeaderContentLength deprecated;
  FieldContentLocation = HeaderContentLocation deprecated;
  FieldContentMD5 = HeaderContentMD5 deprecated;
  FieldContentRange = HeaderContentRange deprecated;
  FieldContentType = HeaderContentType deprecated;
  FieldDate = HeaderDate deprecated;
  FieldETag = HeaderETag deprecated;
  FieldExpires = HeaderExpires deprecated;
  FieldExpect = HeaderExpect deprecated;
  FieldFrom = HeaderFrom deprecated;
  FieldHost = HeaderHost deprecated;
  FieldIfMatch = HeaderIfMatch deprecated;
  FieldIfModifiedSince = HeaderIfModifiedSince deprecated;
  FieldIfNoneMatch = HeaderIfNoneMatch deprecated;
  FieldIfRange = HeaderIfRange deprecated;
  FieldIfUnModifiedSince = HeaderIfUnModifiedSince deprecated;
  FieldLastModified = HeaderLastModified deprecated;
  FieldLocation = HeaderLocation deprecated;
  FieldMaxForwards = HeaderMaxForwards deprecated;
  FieldPragma = HeaderPragma deprecated;
  FieldProxyAuthenticate = HeaderProxyAuthenticate deprecated;
  FieldProxyAuthorization = HeaderProxyAuthorization deprecated;
  FieldRange = HeaderRange deprecated;
  FieldReferer = HeaderReferer deprecated;
  FieldRetryAfter = HeaderRetryAfter deprecated;
  FieldServer = HeaderServer deprecated;
  FieldTE = HeaderTE deprecated;
  FieldTrailer = HeaderTrailer deprecated;
  FieldTransferEncoding = HeaderTransferEncoding deprecated;
  FieldUpgrade = HeaderUpgrade deprecated;
  FieldUserAgent = HeaderUserAgent deprecated;
  FieldVary = HeaderVary deprecated;
  FieldVia = HeaderVia deprecated;
  FieldWarning = HeaderWarning deprecated;
  FieldWWWAuthenticate = HeaderWWWAuthenticate deprecated;

  // These fields are NOT in the HTTP 1.1 definition.
  FieldXRequestedWith = HeaderXRequestedWith deprecated;
  FieldCookie = HeaderCookie deprecated;
  FieldSetCookie = HeaderSetCookie deprecated;

  NoHTTPFields    = 28;

  HTTPDateFmt     = {$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.HTTPDateFmt;
  SCookieExpire   = {$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.SCookieExpire;
  SCookieDomain   = {$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.SCookieDomain;
  SCookiePath     = {$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.SCookiePath;
  SCookieSecure   = {$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.SCookieSecure;
  SCookieHttpOnly = {$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.SCookieHttpOnly;
  SCookieSameSite = {$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.SCookieSameSite;

  HTTPMonths : array[1..12] of string[3] = (
    'Jan', 'Feb', 'Mar', 'Apr',
    'May', 'Jun', 'Jul', 'Aug',
    'Sep', 'Oct', 'Nov', 'Dec');
  HTTPDays: array[1..7] of string[3] = (
    'Sun', 'Mon', 'Tue', 'Wed',
    'Thu', 'Fri', 'Sat');

Type
{$IF NOT DECLARED(RTLString)}
  RTLString = Ansistring;
{$ENDIF}

  // HTTP related variables.
  THTTPVariableType = (hvUnknown,hvHTTPVersion, hvMethod, hvCookie, hvSetCookie, hvXRequestedWith,
                   hvPathInfo,hvPathTranslated,hvRemoteAddress,hvRemoteHost,hvScriptName,
                   hvServerPort,hvURL,hvQuery,hvContent);
  THTTPVariableTypes = Set of THTTPVariableType;

Type
  THTTPVariables = Array[THTTPVariableType] of string;
  THttpFields  = Array[1..NoHTTPFields] of string deprecated;
  THttpIndexes = Array[1..NoHTTPFields] of integer deprecated;

Const
  HeaderBasedVariables = [hvCookie,hvSetCookie,hvXRequestedWith];
  // For this constant, the header names corresponds to the property index used in THTTPHeader.
  HTTPFieldNames : THttpFields
              = (fieldAccept, fieldAcceptCharset, fieldAcceptEncoding,
                 fieldAcceptLanguage, fieldAuthorization, fieldConnection,
                 fieldContentEncoding, fieldContentLanguage, fieldContentLength,
                 fieldContentType, fieldCookie, fieldDate, fieldExpires,
                 fieldFrom, fieldIfModifiedSince, fieldLastModified, fieldLocation,
                 fieldPragma, fieldReferer, fieldRetryAfter, fieldServer,
                 fieldSetCookie, fieldUserAgent, fieldWWWAuthenticate,
                  fieldHost, fieldCacheControl,fieldXRequestedWith,fieldIfNoneMatch) deprecated;

  // Map header names on indexes in property getter/setter. 0 means not mapped !
  HTTPFieldIndexes : THTTPIndexes
                   =  (1,2,3,
                       4,5,6,
                       7,8,9,
                       10,11,12,13,
                       14,15,16,17,
                       18,19,20,21,
                       22,23,24,
                       34,0,36,26) deprecated;

type
  TContentStreamingState = (cssStart, cssData, cssEnd);


type
  TRequest = Class;

  { TCookie }
  TSameSite = (ssEmpty,ssNone,ssStrict,ssLax);

  TCookie = class(TCollectionItem)
  private
    FHttpOnly: Boolean;
    FMaxAge: Integer;
    FName: string;
    FPartitioned: boolean;
    FSameSite: TSameSite;
    FValue: string;
    FPath: string;
    FDomain: string;
    FExpires: TDateTime;
    FSecure: Boolean;
    procedure SetDomain(AValue: string);
    procedure SetName(AValue: string);
    procedure SetPath(AValue: string);
    procedure SetValue(AValue: string);
  protected
    class procedure CheckValue(const aProperty, aValue: String);
    Function GetAsString: string;
  public
    constructor Create(ACollection: TCollection); override;
    procedure Assign(Source: TPersistent); override;
    procedure Expire;
    property Name: string read FName write SetName;
    property Value: string read FValue write SetValue;
    property Domain: string read FDomain write SetDomain;
    property Path: string read FPath write SetPath;
    property Expires: TDateTime read FExpires write FExpires;
    property MaxAge : Integer Read FMaxAge Write FMaxAge;
    property Secure: Boolean read FSecure write FSecure;
    property HttpOnly: Boolean read FHttpOnly write FHttpOnly;
    property SameSite: TSameSite Read FSameSite Write FSameSite;
    property Partitioned : boolean Read FPartitioned Write FPartitioned;
    Property AsString : String Read GetAsString;
  end;

{ TCookies }

  TCookies = class(TCollection)
  private
  protected
    function GetCookie(Index: Integer): TCookie;
    procedure SetCookie(Index: Integer; Value: TCookie);
  public
    function  Add: TCookie;
    function AddFromString(S: String): TCookie;
    Function CookieByName(const AName : String) : TCookie;
    Function FindCookie(const AName : String): TCookie;
    Function IndexOfCookie(const AName : String) : Integer;
    property Items[Index: Integer]: TCookie read GetCookie write SetCookie; default;
  end;

  { TUploadedFile }

  TUploadedFile = Class(TCollectionItem)
  Private
    FContentType: String;
    FDescription: String;
    FDisposition: String;
    FFieldName: String;
    FFileName: String;
    FLocalFileName: String;
    FSize: Int64;
    FStream : TStream;
  Protected
    // Note that this will free the file stream, to be able to close it - file is share deny write locked!
    Procedure DeleteTempUploadedFile; virtual;
    function GetStream: TStream; virtual;
    Procedure FreeStream; virtual;
  Public
    Destructor Destroy; override;
    Property FieldName : String Read FFieldName Write FFieldName;
    Property FileName : String Read FFileName Write FFileName;
    Property Stream : TStream Read GetStream;
    Property Size : Int64 Read FSize Write FSize;
    Property ContentType : String Read FContentType Write FContentType;
    Property Disposition : String Read FDisposition Write FDisposition;
    Property LocalFileName : String Read FLocalFileName Write FLocalFileName;
    Property Description : String Read FDescription Write FDescription;
  end;
  TUploadedFileClass = Class of TUploadedFile;

  { TUploadedFiles }

  TUploadedFiles = Class(TCollection)
  private
    FRequest : TRequest; // May be nil
    function GetFile(Index : Integer): TUploadedFile;
    procedure SetFile(Index : Integer; const AValue: TUploadedFile);
  Protected
    Function GetTempUploadFileName(Const AName, AFileName : String; ASize : Int64): String;
    Procedure DeleteTempUploadedFiles; virtual;
  public
    class var MaxUploadFiles : Word;
    class var MaxUploadFileSize : Int64;
  public
    Function First : TUploadedFile;
    Function Last : TUploadedFile;
    Function IndexOfFile(const AName : String) : Integer;
    Function FileByName(const AName : String) : TUploadedFile;
    Function FindFile(const AName : String) : TUploadedFile;
    Property Files[Index : Integer] : TUploadedFile read GetFile Write SetFile; default;
  end;
  TUploadedFilesClass = Class of TUploadedFiles;

  { TMimeItem }
  // Used to decode multipart encoded content

  TMimeItem = Class(TCollectionItem)
  private
    FUploadAdded : Boolean;
    function GetData: String;
    procedure SetData(AValue: String);
  protected
    FLocalFilename: string;
    FRawData : TBytes;
    Function CreateUploadedFileStreaming(Files : TUploadedFiles) : TUploadedFile; virtual;
    Function CreateUploadedFile(Files : TUploadedFiles) : TUploadedFile; virtual;
    function CreateFile(Files: TUploadedFiles): TUploadedFile; virtual;
    Function ProcessHeader(Const AHeader,AValue : String) : Boolean; virtual;
    procedure SaveToFile(const AFileName: String); virtual;
    // Write the data of the item to aStream
    procedure SaveToStream(aStream: TStream); virtual;
    function GetIsFile: Boolean; virtual;
    // These must be implemented in descendents;
    function GetDataSize: Int64; virtual; abstract;
    function GetHeader(AIndex: Integer): String; virtual; abstract;
    Procedure SetHeader(AIndex: Integer; Const AValue: String); virtual; abstract;
  Public
    // Deletes the local file of the item when it was not added to the uploaded files
    Destructor Destroy; override;
    Procedure ProcessStreaming(const State: TContentStreamingState; const Buf; const Size: Integer); virtual; abstract;
    Procedure Process(Stream : TStream); virtual; abstract;
    Property RawData : TBytes Read FRawData Write FRawData;
    Property Data : String Read GetData Write SetData;
    Property Name : String index 1 Read GetHeader Write SetHeader;
    Property Disposition : String index 2 Read GetHeader Write SetHeader;
    Property FileName : String index 3 Read GetHeader Write SetHeader;
    Property ContentType : String index 4 Read GetHeader Write SetHeader;
    Property Description : String index 5 Read GetHeader Write SetHeader;
    Property IsFile : Boolean  Read GetIsFile;
    Property DataSize : Int64 Read GetDataSize;
  end;
  TMimeItemClass = Class of TMimeItem;
  { TMimeItems }

  TMimeItems = Class(TCollection)
  private
    FBoundary: string;
    FFiles: TUploadedFiles;
    FPreamble: string;
    function GetP(AIndex : Integer): TMimeItem;
    // Adds a part; raises a 413 EHTTP when MaxParts is reached
    Function AddPart : TMimeItem;
  Protected
    Procedure CreateUploadFiles(Files : TUploadedFiles; Vars : TStrings); virtual;
    procedure FormSplit(var Cnt: RawByteString; const boundary: RawByteString); virtual;
    procedure ProcessStreamingMultiPart(const State: TContentStreamingState; const Buf; const Size: Integer); virtual;
    // With streaming is meant that the incoming data is processed in smaller
    // chunks. To support streaming descendents have to implement
    // ProcessStreamingMultiPart
    class function SupportsStreamingProcessing: Boolean; virtual;
    procedure SetBoundary(const AValue: string); virtual;
  Public
    // Maximum number of parts in a multipart body, 0 for no limit
    class var MaxParts : Integer;
  Public
    Function First : TMimeItem;
    Function Last : TMimeItem;
    Property Parts[AIndex : Integer] : TMimeItem Read GetP; default;
    property Preamble: string read FPreamble;
    Property Boundary: string read FBoundary write SetBoundary;
    Property Files: TUploadedFiles read FFiles write FFiles;
  end;
  TMimeItemsClass = Class of TMimeItems;

  { TStreamingMimeItems }

  TStreamingMimeItems = class(TMimeItems)
  private
    FBuffer: Ansistring;
    FBufferCount: SizeInt;
    FCurrentItem: TMimeItem;
    FMimeEndFound: Boolean;
    FAtStart: Boolean;
    FPreambleData: RawByteString;
    FPreambleCount: SizeInt;
  protected
    procedure SetBoundary(const AValue: String); override;
    procedure ProcessStreamingMultiPart(const State: TContentStreamingState; const Buf; const Size: Integer); override;
    class function SupportsStreamingProcessing: Boolean; override;
  end;

  { THTTPHeader }

  THTTPHeader = class(TObject)
  private
    FContentBytes: TBytes;
    FContentFields: TStrings;
    FCookieFields: TStrings;
    FHTTPVersion: String;
    FFields : THeadersArray;
    FVariables : THTTPVariables;
    FQueryFields: TStrings;
    FCustomHeaders : TStringList;
    FContentDirty : Boolean;
    class function CleanHeader(AValue: string): string;
    function GetCustomHeaders: TStringList;
    function GetSetField(AIndex: Integer): String;
    function GetSetFieldName(AIndex: Integer): String;
    procedure SetContentBytes(AValue: TBytes);
    procedure SetCookieFields(const AValue: TStrings);
    Function GetFieldCount : Integer;
    Function GetContentLength : Int64;
    Procedure SetContentLength(Value : Int64);
    Function GetFieldOrigin(AIndex : Integer; Out H : THeader; Out V : THTTPVAriableType) : Boolean;
    Function GetServerPort : Word;
    Procedure SetServerPort(AValue : Word);
    Function GetSetFieldValue(Index : Integer) : String; virtual;
    // These are private, because we need to know for sure the index is in the correct enumerated.
    Function GetHeaderValue(AIndex : Integer) : String;
    Procedure SetHeaderValue(AIndex : Integer; const AValue : String);
    procedure SetHTTPVariable(AIndex: Integer; const AValue : String);
    Function  GetHTTPVariable(AIndex : Integer) : String;
  Protected
    // Kept for backwards compatibility
    Class Function IndexToHTTPHeader (AIndex : Integer) : THeader;
    Class Function IndexToHTTPVariable (AIndex : Integer) : THTTPVariableType;
    procedure SetHTTPVariable(AVariable : THTTPVariableType; const AValue: String);
    Function  GetFieldValue(Index : Integer) : String; virtual; deprecated;
    Procedure SetFieldValue(Index : Integer; const Value : String); virtual; deprecated;
    procedure ParseFirstHeaderLine(const line: String);virtual;
    Procedure ParseCookies; virtual;
    Procedure SetContentFromString(aValue : AnsiString);
    Procedure SetContentFromString(aValue : UnicodeString);
  public
    constructor Create; virtual;
    destructor Destroy; override;
    // This is the clean way to get HTTP headers.
    Function HeaderIsSet(AHeader : THeader) : Boolean;
    Function GetHeader(AHeader : THeader) : String;
    Procedure SetHeader(AHeader : THeader; Const AValue : String);
    // Get/Set a field by name. These calls handle 'known' fields. For unknown fields, Get/SetCustomheader is called.
    procedure SetFieldByName(const AName, AValue: String);
    function GetFieldByName(const AName: String): String;
    // Variables
    Class Function GetVariableHeaderName(AVariable : THTTPVariableType) : String;
    Class Function GetVariableHeaderType(Const aName : string) : THTTPVariableType;
    Function  GetHTTPVariable(AVariable : THTTPVariableType) : String;
    Class Function ParseContentType(const AContentType: String; Parameters: TStrings) : String;
    // Get/Set custom headers.
    Function GetCustomHeader(const Name: String) : String; virtual;
    Procedure SetCustomHeader(const Name, Value: String); virtual;
    Function LoadFromStream(Stream : TStream; IncludeCommand : Boolean) : integer;
    Function LoadFromStrings(Strings: TStrings; IncludeCommand : Boolean) : integer; virtual;
    // Common access
    // This is an internal table. We should try to get rid of it,
    // It requires a lot of duplication.
    property FieldCount: Integer read GetFieldCount; deprecated;
    property Fields[AIndex: Integer]: String read GetSetField ; deprecated;
    property FieldNames[AIndex: Integer]: String read GetSetFieldName ;deprecated;
    property FieldValues[AIndex: Integer]: String read GetSetFieldValue ;deprecated;
    // Official HTTP headers.
    property Accept: String Index Ord(hhAccept) read GetHeaderValue write SetHeaderValue;
    property AcceptCharset: String Index Ord(hhAcceptCharset) Read GetHeaderValue Write SetHeaderValue;
    property AcceptEncoding: String Index Ord(hhAcceptEncoding) Read GetHeaderValue Write SetHeaderValue;
    property AcceptLanguage: String Index Ord(hhAcceptLanguage) Read GetHeaderValue Write SetHeaderValue;
    property Authorization: String Index Ord(hhAuthorization) Read GetHeaderValue Write SetHeaderValue;
    property Connection: String Index Ord(hhConnection) Read GetHeaderValue Write SetHeaderValue;
    property ContentEncoding: String Index Ord(hhContentEncoding) Read GetHeaderValue Write SetHeaderValue;
    property ContentLanguage: String Index Ord(hhContentLanguage) Read GetHeaderValue Write SetHeaderValue;
    property ContentLength: Int64 Read GetContentLength Write SetContentLength; // Index 9
    property ContentType: String Index Ord(hhContentType) Read GetHeaderValue Write SetHeaderValue;
    property Date: String Index Ord(hhDate) Read GetHeaderValue Write SetHeaderValue;
    property Expires: String Index Ord(hhExpires) Read GetHeaderValue Write SetHeaderValue;
    property From: String Index Ord(hhFrom) Read GetHeaderValue Write SetHeaderValue;
    Property Host : String Index Ord(hhHost) Read GetHeaderValue Write SetHeaderValue;
    property IfModifiedSince: String Index Ord(hhIfModifiedSince) Read GetHeaderValue Write SetHeaderValue;
    property LastModified: String Index Ord(hhLastModified) Read GetHeaderValue Write SetHeaderValue;
    property Location: String Index Ord(hhLocation) Read GetHeaderValue Write SetHeaderValue;
    property Pragma: String Index Ord(hhPragma) Read GetHeaderValue Write SetHeaderValue;
    property Referer: String Index Ord(hhReferer) Read GetHeaderValue Write SetHeaderValue;
    property RetryAfter: String Index Ord(hhRetryAfter) Read GetHeaderValue Write SetHeaderValue;
    property Server: String Index Ord(hhServer) Read GetHeaderValue Write SetHeaderValue;
    property UserAgent: String Index Ord(hhUserAgent) Read GetHeaderValue Write SetHeaderValue;
    property Warning: String Index Ord(hhWarning) Read GetHeaderValue Write SetHeaderValue;
    property WWWAuthenticate: String Index Ord(hhWWWAuthenticate) Read GetHeaderValue Write SetHeaderValue;
    property Via: String Index Ord(hhVia) Read GetHeaderValue Write SetHeaderValue;
    // HTTP headers, Delphi compatibility
    Property HTTPAccept : String Index Ord(hhAccept) read GetFieldValue Write SetFieldValue;
    Property HTTPAcceptCharset : String Index Ord(hhAcceptCharset) read GetFieldValue Write SetFieldValue;
    Property HTTPAcceptEncoding : String Index Ord(hhAcceptEncoding) read GetFieldValue Write SetFieldValue;
    Property HTTPIfModifiedSince : String Index Ord(hhIfModifiedSince) read GetFieldValue Write SetFieldValue; // Maybe change to TDateTime ??
    Property HTTPReferer : String Index Ord(hhReferer) read GetFieldValue Write SetFieldValue;
    Property HTTPUserAgent : String Index Ord(hhUserAgent) read GetFieldValue Write SetFieldValue;
    // Headers, not in HTTP spec.
    property Cookie: String Index Ord(hvCookie) Read GetHTTPVariable Write SetHTTPVariable;
    property SetCookie: String Index Ord(hvSetCookie) Read GetHTTPVariable Write SetHTTPVariable;
    Property HTTPXRequestedWith : String Index Ord(hvXRequestedWith) read GetHTTPVariable Write SetHTTPVariable;
    Property HttpVersion : String Index ord(hvHTTPVErsion) Read GetHTTPVariable Write SetHTTPVariable;
    Property ProtocolVersion : String Index ord(hvHTTPVErsion) Read GetHTTPVariable Write SetHTTPVariable;
    // Specials, mostly from CGI protocol/Apache.
    Property PathInfo : String index Ord(hvPathInfo) read GetHTTPVariable Write SetHTTPVariable;
    Property PathTranslated : String index Ord(hvPathTranslated) read GetHTTPVariable Write SetHTTPVariable;
    Property RemoteAddress : String Index Ord(hvRemoteAddress) read GetHTTPVariable Write SetHTTPVariable;
    Property RemoteAddr : String Index Ord(hvRemoteAddress) read GetHTTPVariable Write SetHTTPVariable; // Alias, Delphi-compat
    Property RemoteHost : String Index Ord(hvRemoteHost) read  GetHTTPVariable Write SetHTTPVariable;
    Property ScriptName : String Index Ord(hvScriptName) read  GetHTTPVariable Write SetHTTPVariable;
    Property ServerPort : Word Read GetServerPort Write SetServerPort; // Index 30
    Property Method : String Index Ord(hvMethod) read GetHTTPVariable Write SetHTTPVariable;
    Property URL : String Index Ord(hvURL) read GetHTTPVariable Write SetHTTPVariable;
    Property Query : String Index Ord(hvQuery) read GetHTTPVariable Write SetHTTPVariable;
    Property Content : String Index Ord(hvContent) Read GetHTTPVariable  Write SetHTTPVariable;
    Property ContentBytes : TBytes Read FContentBytes Write SetContentBytes;
    // Lists
    Property CookieFields : TStrings Read FCookieFields Write SetCookieFields;
    Property ContentFields: TStrings read FContentFields;
    property QueryFields : TStrings read FQueryFields;
    Property CustomHeaders: TStringList read GetCustomHeaders;
  end;

  TStreamingContentType = (sctUnknown, sctMultipart, sctFormUrlEncoded);
  TOnStreamEncodingEvent = Procedure (Sender : TRequest; const State: TContentStreamingState; const Buf; const Size: Integer) of object;
  TOnUnknownEncodingEvent = Procedure (Sender : TRequest; Const ContentType : String;Stream : TStream) of object;
  { TRequest }

  TRequest = class(THttpHeader)
  Private
    class var _RequestCount : {$IFDEF CPU64}QWord{$ELSE}Cardinal{$ENDIF};
  private
    FCommand: String;
    FCommandLine: String;
    FHandleGetOnPost: Boolean;
    FOnUnknownEncoding: TOnUnknownEncodingEvent;
    FFiles : TUploadedFiles;
    FRequestID: String;
    FReturnedPathInfo : String;
    FLocalPathPrefix : string;
    FContentRead : Boolean;
    FRouteParams : TStrings;
    FStreamingContentType: TStreamingContentType;
    FMimeItems: TMimeItems;
    FKeepFullContents: Boolean;
    FStreamingContent: TBytes;
    FStreamingContentRead: SizeInt;
    FStreamingBodySize: Int64;
    FOnStreamEncodingEvent: TOnStreamEncodingEvent;
    FKeepUploadedFiles: Boolean;
    FIsEarlyData: Boolean;
    function GetLocalPathPrefix: string;
    function GetFirstHeaderLine: String;
    function GetRP(const AParam : String): String;
    procedure SetRP(const AParam : String; const AValue: String);

  Protected
    procedure AllocateRequestID; virtual;
    Function AllowReadContent : Boolean; virtual;
    Function CreateUploadedFiles : TUploadedFiles; virtual;
    Function CreateMimeItems : TMimeItems; virtual;
    procedure HandleUnknownEncoding(Const AContentType : String;Stream : TStream); virtual;
    procedure HandleStreamEncoding(const State: TContentStreamingState; const Buf; const Size: Integer); virtual;
    procedure ParseFirstHeaderLine(const line: String);override;
    procedure ReadContent; virtual;
    Procedure ProcessMultiPart(Stream : TStream; Const Boundary : String;SL:TStrings); virtual;
    Procedure ProcessQueryString(Const FQueryString : String; SL:TStrings); virtual;
    procedure ProcessURLEncoded(Stream : TStream;SL:TStrings); virtual;
    Function RequestUploadDir : String; virtual;
    Function GetTempUploadFileName(Const AName, AFileName : String; ASize : Int64) : String; virtual;
    // This will free any TUPloadedFile.Streams that may exist, as they may lock the files and thus prevent them
    Procedure DeleteTempUploadedFiles; virtual;

    Procedure InitRequestVars; virtual;
    procedure InitContentRequestVars; virtual;
    procedure InitHeaderRequestVars; virtual;

    Procedure InitPostVars; virtual;
    Procedure InitGetVars; virtual;
    Procedure InitContent(const AContent : String); deprecated 'use contentbytes';

    procedure ProcessStreamingContent(const State: TContentStreamingState; const Buf; const Size: SizeInt); virtual;
    function DerriveStreamingContentType(): TStreamingContentType;
    procedure ProcessStreamingURLEncoded(const State: TContentStreamingState; const Buf; const Size: SizeInt); virtual;
    procedure ProcessStreamingMultiPart(const State: TContentStreamingState; const Buf; const Size: SizeInt); virtual;
    // ProcessStreamingSetContent collects all data and stores it into Content
    procedure ProcessStreamingSetContent(const State: TContentStreamingState; const Buf; const Size: SizeInt); virtual;
    procedure HandleStreamingUnknownEncoding(const State: TContentStreamingState; const Buf; const Size: SizeInt);
    Property ContentRead : Boolean Read FContentRead Write FContentRead;
  Public
    Type
      TConnectionIDAllocator = Procedure(out aID : String) of object;
    class var IDAllocator : TConnectionIDAllocator;
    class var MaxBodySize : SizeInt;
  public
    Class Var DefaultRequestUploadDir : String;
    // Initial value of KeepUploadedFiles
    Class Var DefaultKeepUploadedFiles : Boolean;
    constructor Create; override;
    destructor destroy; override;
    Function GetNextPathInfo : String;
    Function ToString: RTLString; override;
    Property RequestID : String Read FRequestID;
    Property RouteParams[AParam : String] : String Read GetRP Write SetRP;
    Property ReturnedPathInfo : String Read FReturnedPathInfo Write FReturnedPathInfo;
    Property LocalPathPrefix : string Read GetLocalPathPrefix;
    Property CommandLine : String Read FCommandLine;
    Property Command : String read FCommand;
    Property URI : String Index Ord(hvURL) read GetHTTPVariable Write SetHTTPVariable;                // Uniform Resource Identifier
    Property QueryString : String Index Ord(hvQuery) read GetHTTPVariable Write SetHTTPVariable;
    Property HeaderLine : String read GetFirstHeaderLine;
    Property Files : TUploadedFiles Read FFiles;
    // When False, the destructor deletes the local files of the uploaded files
    Property KeepUploadedFiles : Boolean Read FKeepUploadedFiles Write FKeepUploadedFiles;
    // True when the request arrived as TLS early data (0-RTT)
    Property IsEarlyData : Boolean Read FIsEarlyData Write FIsEarlyData;
    Property HandleGetOnPost : Boolean Read FHandleGetOnPost Write FHandleGetOnPost;
    Property OnUnknownEncoding : TOnUnknownEncodingEvent Read FOnUnknownEncoding Write FOnUnknownEncoding;
    Property OnStreamEncodingEvent: TOnStreamEncodingEvent read FOnStreamEncodingEvent write FOnStreamEncodingEvent;
    Property IfMatch : String Index ord(hhIfMatch) Read GetHeaderValue Write SetHeaderValue;
    Property IfNoneMatch : String  Index ord(hhIfNoneMatch) Read GetHeaderValue Write SetHeaderValue;
    Property IfRange : String  Index ord(hhIfRange) Read GetHeaderValue Write SetHeaderValue;
    Property IfUnModifiedSince : String  Index ord(hhIfUnmodifiedSince) Read GetHeaderValue Write SetHeaderValue;
    Property ContentRange : String Index ord(hhContentRange) Read GetHeaderValue Write SetHeaderValue;
    Property TE : String Index ord(hhTE) Read GetHeaderValue Write SetHeaderValue;
    Property Upgrade : String Index ord(hhUpgrade) Read GetHeaderValue Write SetHeaderValue;
    property KeepFullContents: Boolean read FKeepFullContents write FKeepFullContents;
  end;


  { THTTPServerEvent }

  THTTPServerEvent = record
    Id : string;
    Data : Array of string;
    Event : string;
    Comment : string;
    Retry : integer;
    // Return formattted event message. Includes terminating newlines.
    Function ToString : AnsiString;
  end;

  { TResponse }

  TResponse = class(THttpHeader)
  private
    FContents: TStrings;
    FContentStream : TStream;
    FCode: Integer;
    FCodeText: String;
    FFreeContentStream: Boolean;
    FHeadersSent: Boolean;
    FContentSent: Boolean;
    FRequest : TRequest;
    FCookies : TCookies;
    FEventsStarted : Boolean;
    function GetContent: RawByteString;
    procedure SetContent(const AValue: RawByteString);
    procedure SetContents(AValue: TStrings);
    procedure SetContentStream(const AValue: TStream);
    procedure SetFirstHeaderLine(const line: String);
    function  GetFirstHeaderLine: String;
    procedure ContentsChanged(Sender : TObject);
  Protected
    Procedure DoSendHeaders(Headers : TStrings); virtual; abstract;
    Procedure DoSendContent; virtual; abstract;
    Procedure CollectHeaders(Headers : TStrings); virtual;
    procedure CheckServerEvents; virtual;
    property EventsStarted : Boolean Read FEventsStarted;
  public
    constructor Create(ARequest : TRequest); overload;
    destructor destroy; override;
    Procedure SendContent;
    Procedure SendHeaders;
    Procedure SendResponse; // Delphi compatibility
    procedure StartServerEvents; virtual;
    Procedure SendServerEvent(const aEvent : THTTPServerEvent); virtual;
    Procedure EndServerEvents; virtual;
    Procedure SendRedirect(const TargetURL:String);
    Function ToString: RTLstring; override;
    // Set Code and CodeText. Send content if aSend=True
    Procedure SetStatus(aStatus : Cardinal; aSend : Boolean = False);
    Property Request : TRequest Read FRequest;
    Property Code: Integer Read FCode Write FCode;
    Property CodeText: String Read FCodeText Write FCodeText;
    Property Age : String  Index Ord(hhAge) Read GetHeaderValue Write SetHeaderValue;
    Property Allow : String  Index Ord(hhAllow) Read GetHeaderValue Write SetHeaderValue;
    Property CacheControl : String Index Ord(hhCacheControl) Read GetHeaderValue Write SetHeaderValue;
    Property ContentLocation : String Index Ord(hhContentLocation) Read GetHeaderValue Write SetHeaderValue;
    Property ContentMD5 : String Index Ord(hhContentMD5) Read GetHeaderValue Write SetHeaderValue;
    Property ContentRange : String Index Ord(hhContentRange) Read GetHeaderValue Write SetHeaderValue;
    Property ETag : String  Index Ord(hhEtag) Read GetHeaderValue Write SetHeaderValue;
    Property ProxyAuthenticate : String Index Ord(hhProxyAuthenticate) Read GetHeaderValue Write SetHeaderValue;
    Property RetryAfter : String  Index Ord(hhRetryAfter) Read GetHeaderValue Write SetHeaderValue;
    Property FirstHeaderLine : String Read GetFirstHeaderLine Write SetFirstHeaderLine;
    Property ContentStream : TStream Read FContentStream Write SetContentStream;
    Property Content : RawByteString Read GetContent Write SetContent;
    property Contents : TStrings read FContents Write SetContents;
    Property HeadersSent : Boolean Read FHeadersSent;
    Property ContentSent : Boolean Read FContentSent;
    property Cookies: TCookies read FCookies;
    Property FreeContentStream : Boolean Read FFreeContentStream Write FFreeContentStream;
  end;

  { TSessionVariable }


  { TCustomSession }
  TSessionState = (ssNew,ssExpired,ssActive,ssResponseInitialized);
  TSessionStates = set of TSessionState;

  TCustomSession = Class(TComponent)
  Private
    FOnSessionStateChange: TNotifyEvent;
    FSameSitePolicy: TSameSite;
    FSecureSession: Boolean;
    FSessionCookie: String;
    FSessionCookiePath: String;
    FStates: TSessionStates;
    FTimeOut: Integer;
    Procedure SetSessionState(aValue : TSessionStates);
  Protected
    Procedure AddToSessionState(aValue : TSessionState);
    Procedure RemoveFromSessionState(aValue : TSessionState);
    // Can be overridden to provide custom behaviour.
    procedure SetSessionCookie(const AValue: String); virtual;
    procedure SetSessionCookiePath(const AValue: String); virtual;
    // Check if the session ID is a valid ID: It must have the proper form, but does not need to exist.
    function IsValidSessionID(const S: String): Boolean; virtual;
    // When called, generates a new GUID. Override to retrieve GUID from cookie/URL/...
    Function GetSessionID : String; virtual;
    // These must be overridden to actually store/retrieve variables.
    Function GetSessionVariable(const VarName : String) : String; Virtual; abstract;
    procedure SetSessionVariable(const VarName : String; const AValue: String);Virtual;abstract;
  Public
    Constructor Create(AOwner : TComponent); override;
    // Init session from request.
    Procedure InitSession(ARequest : TRequest; OnNewSession,OnExpired : TNotifyEvent); virtual;
    // Init response from session (typically, add cookie to response).
    Procedure InitResponse(AResponse : TResponse); virtual;
    // Update response from session (typically, change cookie to response and write session data).
    Procedure UpdateResponse(AResponse : TResponse); virtual; Abstract;
    // Remove variable from list of variables.
    Procedure RemoveVariable(const VariableName : String); virtual; abstract;
    // Regenerate session ID (to rotate session, for example after login
    procedure RegenerateSessionID(aResponse : TResponse); virtual;
    // Terminate session
    Procedure Terminate; virtual; abstract;
    // checks if session variable exists
    Function SessionVariableExists(const VarName : String) : Boolean; Virtual; abstract;
    // Session timeout in minutes
    Property TimeOutMinutes : Integer Read FTimeOut Write FTimeOut default 15;
    // ID of this session.
    Property SessionID : String Read GetSessionID;
    // Name of cookie used when tracing session. (may or may not be used)
    property SessionCookie : String Read FSessionCookie Write SetSessionCookie;
    // Path of cookie used when tracing session. (may or may not be used)
    Property SessionCookiePath : String Read FSessionCookiePath write SetSessionCookiePath;
    // Variables, tracked in session.
    Property Variables[VarName : String] : String Read GetSessionVariable Write SetSessionVariable;
    // Session state
    Property SessionState : TSessionStates Read FStates;
    // Called when state changes
    Property OnSessionStateChange : TNotifyEvent Read FOnSessionStateChange Write FOnSessionStateChange;
    // Secure session ? If set, then the cookie will be marked 'secure', only usable in https.
    Property SecureSession : Boolean Read FSecureSession Write FSecureSession default false;
    // Same Site Policy: TSameSite
    Property SameSitePolicy : TSameSite Read FSameSitePolicy Write FSameSitePolicy default ssLax;
  end;

  TRequestEvent = Procedure (Sender: TObject; ARequest : TRequest) of object;
  TResponseEvent = Procedure (Sender: TObject; AResponse : TResponse) of object;

  { EHTTP }

  EHTTP = Class(Exception)
  private
    FStatusCode: Integer;
    FStatusText: String;
    function GetStatusCode: Integer;virtual;
  Public
    // These are transformed to the HTTP status code and text. Helpcontext is taken as the default for statuscode.
    Property StatusCode : Integer Read GetStatusCode Write FStatusCode;
    Property StatusText : String Read FStatusText Write FStatusText;
  end;

  HTTPError = EHTTP;
  { CORS Support }

  TCORSOption = (coAllowCredentials   // Set Access-Control-Allow-Credentials header
                 );
  TCORSOptions = Set of TCORSOption;

  THandleCORSOption = (hcDetect, // Detect OPTIONS request, send full headers
                       hcFull,   // Force sending full headers
                       hcHumanReadable, // Human readable result
                       hcSend    // In case of full headers, send response
                       );
  THandleCORSOptions = set of THandleCORSOption;

  { TCORSSupport }

  TCORSSupport = Class(TPersistent)
  private
    FAllowedHeaders: String;
    FAllowedMethods: String;
    FAllowedOrigins: String;
    FMaxAge: Integer;
    FEnabled: Boolean;
    FOptions: TCORSOptions;
    procedure SetAllowedMethods(const AValue: String);
  Public
    Constructor Create; virtual;
    // Value for Access-Control-Allow-Origin: *, the request origin when AllowedOrigins lists it, or '' when it does not.
    function ResolvedCORSAllowedOrigins(aRequest: TRequest): String; virtual;
    // Handle CORS headers. Returns TRUE if the full headers were added and response was sent.
    Function HandleRequest(aRequest: TRequest; aResponse: TResponse; aOptions : THandleCORSOptions = [hcDetect]) : Boolean; virtual;
    Procedure Assign(Source : TPersistent); override;
  Published
    // Enable CORS Support ? if False, the HandleRequest will exit at once
    Property Enabled : Boolean Read FEnabled Write FEnabled;
    // Options that control the behaviour
    Property Options : TCORSOptions Read FOptions Write FOptions;
    // Allowed methods
    Property AllowedMethods : String Read FAllowedMethods Write SetAllowedMethods;
    // Comma- or space-separated origins (scheme://host[:port]) or host names allowed to use this service; * allows any origin
    Property AllowedOrigins: String Read FAllowedOrigins  Write FAllowedOrigins;
    // Value of the Access-Control-Allow-Headers header
    Property AllowedHeaders: String Read FAllowedHeaders Write FAllowedHeaders;
    // Access-Control-Max-Age header value. Set to zero not to send the header
    Property MaxAge : Integer Read FMaxAge Write FMaxAge;
  end;


Function HTTPDecode(const AStr: String): String;
Function HTTPEncode(const AStr: String): String;
Function IncludeHTTPPathDelimiter(const AStr: String): String;
// Raise an exception with HTTP code 413
Procedure PayloadTooLarge(const aMessage : string);
{ Match origin aOrigin against aAllowed, a comma- or space-separated list.
  Returns * when an entry is *, aOrigin when an entry equals it (case-insensitive)
  or when an entry without a scheme equals its host or host:port, and '' otherwise. }
Function MatchCORSOrigin(const aAllowed, aOrigin: String): String;
// Add aName to the Vary header of aResponse unless it is listed there already.
Procedure AddVaryHeader(aResponse: TResponse; const aName: String);

Var
  // Default classes used when instantiating the collections.
  UploadedFilesClass : TUploadedFilesClass = TUploadedFiles;
  UploadedFileClass : TUploadedFileClass = TUploadedFile;
  MimeItemsClass : TMimeItemsClass = TStreamingMimeItems;
  MimeItemClass : TMimeItemClass = nil;

Const
  DefaultAllowedHeaders = 'x-requested-with, content-type, authorization';
  DefaultAllowedOrigins = '*';
  DefaultAllowedMethods = 'GET, PUT, POST, OPTIONS, HEAD';

//Procedure Touch(Const AName : String);

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
{$ifdef CGIDEBUG}
  dbugintf,
{$endif}
  System.StrUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
{$ifdef CGIDEBUG}
  dbugintf,
{$endif}
  strutils;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrContentAlreadySent        = 'HTTP Response content was already sent';
  SErrHeadersAlreadySent        = 'HTTP headers were already sent';
  SErrInternalUploadedFileError = 'Internal uploaded file configuration error';
  SErrTooManyMimeParts          = 'Too many parts in multipart content';
  SErrNoSuchUploadedFile        = 'No such uploaded file : "%s"';
  SErrUnknownCookie             = 'Unknown cookie: "%s"';
  SErrNoRequestMethod           = 'No REQUEST_METHOD passed from server.';
  SErrServerEventsNotSupported  = 'Server events not supported';
  SErrCannotStartServerEventsWrongStatus = 'Cannot start server event stream: Status is not 200';
  SErrCannotStartServerEventsHaveContents = 'Cannot start server event stream: Content already set';
  SErrCannotStartServerEventsWrongContentType = 'Cannot start server event stream: Content-Type is not text/event-stream';
  SErrCannotStartServerEventsWrongContentLength = 'Cannot start server event stream: Content-Length is nonzero';
  SErrCannotStartServerEventsWrongConnection = 'Cannot start server event stream: Connection header is not close';

const
   hexTable = '0123456789ABCDEF';

{ ---------------------------------------------------------------------
  Auxiliary functions
  ---------------------------------------------------------------------}
Procedure Touch(Const AName : String);

begin
//  FileClose(FileCreate('/tmp/touch-'+StringReplace(AName,'/','_',[rfReplaceAll])));
end;

Function GetFieldNameIndex(const AName : String) : Integer;

var
  Name: String;
begin
  Name := UpperCase(AName);
  Result:=NoHTTPFields;
  While (Result>0) and (UpperCase(HTTPFieldNames[Result])<>Name) do
    Dec(Result);
  If Result>0 then
    Result:=HTTPFieldIndexes[Result];
end;

Function HTTPDecode(const AStr: String): String;

begin
  Result:={$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.HTTPDecode(AStr);
end;

Function HTTPEncode(const AStr: String): String;

begin
  Result:={$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.HTTPEncode(AStr);
end;

Function IncludeHTTPPathDelimiter(const AStr: String): String;

begin
  Result:={$IFDEF FPC_DOTTEDUNITS}FpWeb.Http.Protocol{$ELSE}httpProtocol{$ENDIF}.IncludeHTTPPathDelimiter(AStr);
end;

Procedure PayloadTooLarge(const aMessage : string);
var
  Err : EHTTP;
begin
  Err:=EHTTP.Create(aMessage);
  Err.StatusCode:=413;
  Err.StatusText:='PAYLOAD TOO LARGE';
  Raise Err;
end;

// A file name in aDir: aPrefix, 32 random hexadecimal digits and '.tmp'
Function RandomTempFileName(const aDir, aPrefix: String): String;

var
  lGUID : TGUID;
  lHex : String;

begin
  CreateGUID(lGUID);
  lHex:=GUIDToString(lGUID);
  lHex:=StringReplace(Copy(lHex,2,Length(lHex)-2),'-','',[rfReplaceAll]);
  Result:=IncludeTrailingPathDelimiter(aDir)+aPrefix+lHex+'.tmp';
end;


// Creates a new file for an upload, named by aFiles (in GetTempDir if aFiles is Nil); tries another name when it exists
Function CreateTempUploadFile(aFiles: TUploadedFiles; const aName, aFileName: String; aSize: Int64;
  out aLocalFileName: String): TFileStream;

const
  MaxAttempts = 10;

var
  lAttempt : Integer;

begin
  Result:=Nil;
  lAttempt:=0;
  repeat
    Inc(lAttempt);
    if Assigned(aFiles) then
      aLocalFileName:=aFiles.GetTempUploadFileName(aName,aFileName,aSize)
    else
      aLocalFileName:=RandomTempFileName(GetTempDir,'CGI');
    try
      Result:=TFileStream.Create(aLocalFileName,fmCreate or fmExclusive,&600);
    except
      on EFCreateError do
        if lAttempt>=MaxAttempts then
          Raise;
    end;
  until Assigned(Result);
end;


// The next word of a MIME header line S, starting at aPos; aPos is moved past the word
Function GetMimeHeaderWord(const S: RawByteString; var aPos: SizeInt): RawByteString;

var
  lLen, lCount : SizeInt;
  lQuoted : Boolean;
  C : AnsiChar;

begin
  Result:='';
  lLen:=Length(S);
  if aPos>lLen then
    Exit;
  SetLength(Result,lLen-aPos+1);
  lCount:=0;
  lQuoted:=False;
  while aPos<=lLen do
    begin
    C:=S[aPos];
    Inc(aPos);
    if (C='"') then
      lQuoted:=Not lQuoted
    else
      begin
      if not (C in [' ','=',';',':']) or lQuoted then
        begin
        Inc(lCount);
        Result[lCount]:=C;
        end;
      if (C in [';',':','=']) and (not lQuoted) then
        Break;
      end;
    end;
  SetLength(Result,lCount);
end;


{ -------------------------------------------------------------------
  THTTPMimeItem, default used by TRequest to process Multipart-encoded data.
  -------------------------------------------------------------------}

Type
  { THTTPMimeItem }

  THTTPMimeItem = Class(TMimeItem)
  private
    FData : Array[0..5] of string;
    FHeadersProcessed: Boolean;
    FBuffer: string;
    FStream: TStream;
    FDataSize: Int64;
    FRawCount: SizeInt;
  protected
    Procedure SetHeader(AIndex: Integer; Const AValue: String); override;
    function GetDataSize: Int64; override;
    function GetHeader(AIndex: Integer): String; override;
    function GetIsFile: Boolean; override;
  public
    destructor Destroy; override;
    Procedure Process(Stream : TStream); override;
    Procedure ProcessStreaming(const State: TContentStreamingState; const Buf; const Size: Integer); override;
  end;

  { THTTPStreamingMimeItem }
  THTTPStreamingMimeItem = Class(THTTPMimeItem)
  protected
    function GetDataSize: Int64; override;
  end;

function THTTPStreamingMimeItem.GetDataSize: Int64;
begin
  if GetIsFile then
    Result:=FDataSize
  else
    Result:=Length(Data);
end;


{ TStreamingMimeItems }

procedure TStreamingMimeItems.ProcessStreamingMultiPart(const State: TContentStreamingState; const Buf; const Size: Integer);

Const
  DashDash : RawByteString = '--';
  CRLF : RawByteString = #13#10;

var
  lDelim : RawByteString;
  lDelimLen, lLen, lAvail, P : SizeInt;

  // Address of the byte at FBufferCount
  function Current : PAnsiChar;
  begin
    Result:=PAnsiChar(FBuffer)+FBufferCount-1;
  end;

  // Passes aCount bytes from FBufferCount on to the current part, or to the preamble before the first part
  procedure Flush(aCount : SizeInt; aState : TContentStreamingState);
  begin
    if Assigned(FCurrentItem) then
      FCurrentItem.ProcessStreaming(aState,Current^,aCount)
    else if FAtStart and (aCount>0) then
      begin
      if FPreambleCount+aCount>Length(FPreambleData) then
        SetLength(FPreambleData,2*(FPreambleCount+aCount));
      System.Move(Current^,FPreambleData[FPreambleCount+1],aCount);
      Inc(FPreambleCount,aCount);
      end;
    Inc(FBufferCount,aCount);
  end;

begin
  {$IF SIZEOF(CHAR)=2}
  lDelim:=CRLF+DashDash+UTF8Encode(Boundary);
  {$ELSE}
  lDelim:=CRLF+DashDash+Boundary;
  {$ENDIF}
  lDelimLen:=Length(lDelim);
  if State=cssStart then
    begin
    FMimeEndFound:=False;
    FAtStart:=True;
    FCurrentItem:=Nil;
    FPreambleData:='';
    FPreambleCount:=0;
    // The first delimiter may be at the very start of the content, without CR/LF
    FBuffer:=CRLF;
    FBufferCount:=1;
    end;
  if FMimeEndFound then
    Exit;
  if Size>0 then
    begin
    lLen:=Length(FBuffer);
    SetLength(FBuffer,lLen+Size);
    System.Move(Buf,FBuffer[lLen+1],Size);
    end;
  while not FMimeEndFound do
    begin
    P:=Pos(lDelim,FBuffer,FBufferCount);
    if P=0 then
      begin
      // Keep what may be the start of a delimiter
      lAvail:=Length(FBuffer)-FBufferCount+1;
      if State<>cssEnd then
        Dec(lAvail,lDelimLen-1);
      if lAvail>0 then
        Flush(lAvail,cssData);
      Break;
      end;
    if (P+lDelimLen+1>Length(FBuffer)) and (State<>cssEnd) then
      begin
      // The two bytes after the delimiter are not there yet
      Flush(P-FBufferCount,cssData);
      Break;
      end;
    if Assigned(FCurrentItem) then
      begin
      Flush(P-FBufferCount,cssEnd);
      FCurrentItem:=Nil;
      end
    else
      begin
      Flush(P-FBufferCount,cssData);
      if FAtStart then
        begin
        // Without the CR/LF added at the start
        {$IF SIZEOF(CHAR)=2}
        FPreamble:=UTF8Decode(Copy(FPreambleData,3,FPreambleCount-2));
        {$ELSE}
        FPreamble:=Copy(FPreambleData,3,FPreambleCount-2);
        {$ENDIF}
        FPreambleData:='';
        FAtStart:=False;
        end;
      end;
    FBufferCount:=P+lDelimLen;
    if Copy(FBuffer,FBufferCount,2)=DashDash then
      FMimeEndFound:=True
    else
      begin
      Inc(FBufferCount,2);
      FCurrentItem:=AddPart;
      FCurrentItem.ProcessStreaming(cssStart,Current^,0);
      end;
    end;
  if (State=cssEnd) and Assigned(FCurrentItem) then
    begin
    FCurrentItem.ProcessStreaming(cssEnd,Current^,0);
    FCurrentItem:=Nil;
    end;
  if FMimeEndFound or (State=cssEnd) then
    begin
    FBuffer:='';
    FBufferCount:=1;
    end
  else if FBufferCount>1 then
    begin
    System.Delete(FBuffer,1,FBufferCount-1);
    FBufferCount:=1;
    end;
end;

class function TStreamingMimeItems.SupportsStreamingProcessing: Boolean;
begin
  Result := True;
end;

procedure TStreamingMimeItems.SetBoundary(const AValue: string);
begin
  if Length(FBuffer) > 0 then
    Raise Exception.Create('It is not possible to adapt the binary when the evaluation of streaming data has already been started.');
  inherited SetBoundary(AValue);
end;

function MatchCORSOrigin(const aAllowed, aOrigin: String): String;

const
  cSeparators = [',',' ',#9];

var
  lOrigin, lHostPort, lHost, lEntry: String;
  lStart, lPos, lLen: Integer;

begin
  Result:='';
  lOrigin:=Trim(aOrigin);
  lHostPort:='';
  lHost:='';
  lPos:=Pos('://',lOrigin);
  if lPos>0 then
    begin
    lHostPort:=Copy(lOrigin,lPos+3,MaxInt);
    lPos:=Pos('/',lHostPort);
    if lPos>0 then
      SetLength(lHostPort,lPos-1);
    if (lHostPort<>'') and (lHostPort[1]='[') then
      lHost:=Copy(lHostPort,1,Pos(']',lHostPort))
    else
      begin
      lPos:=Pos(':',lHostPort);
      if lPos>0 then
        lHost:=Copy(lHostPort,1,lPos-1)
      else
        lHost:=lHostPort;
      end;
    end;
  lLen:=Length(aAllowed);
  lPos:=1;
  while lPos<=lLen do
    begin
    while (lPos<=lLen) and (aAllowed[lPos] in cSeparators) do
      Inc(lPos);
    lStart:=lPos;
    while (lPos<=lLen) and not (aAllowed[lPos] in cSeparators) do
      Inc(lPos);
    lEntry:=Copy(aAllowed,lStart,lPos-lStart);
    if (Length(lEntry)>1) and (lEntry[Length(lEntry)]='/') then
      SetLength(lEntry,Length(lEntry)-1);
    if lEntry='*' then
      Exit('*');
    if (lEntry='') or (lOrigin='') then
      Continue;
    if SameText(lEntry,lOrigin) then
      Result:=lOrigin
    else if (Pos('://',lEntry)=0) and (lHost<>'')
            and (SameText(lEntry,lHost) or SameText(lEntry,lHostPort)) then
      Result:=lOrigin;
    end;
end;


procedure AddVaryHeader(aResponse: TResponse; const aName: String);

var
  lVary, lItem: String;
  lStart, lPos, lLen: Integer;

begin
  lVary:=aResponse.GetHeader(hhVary);
  lLen:=Length(lVary);
  lPos:=1;
  while lPos<=lLen do
    begin
    lStart:=lPos;
    while (lPos<=lLen) and (lVary[lPos]<>',') do
      Inc(lPos);
    lItem:=Trim(Copy(lVary,lStart,lPos-lStart));
    if (lItem='*') or SameText(lItem,aName) then
      Exit;
    Inc(lPos);
    end;
  if Trim(lVary)='' then
    aResponse.SetHeader(hhVary,aName)
  else
    aResponse.SetHeader(hhVary,lVary+', '+aName);
end;


{ TCORSSupport }

procedure TCORSSupport.SetAllowedMethods(const AValue: String);

var
  V : String;

begin
  V:=UpperCase(aValue);
  if FAllowedMethods=V then Exit;
  FAllowedMethods:=V;
end;

constructor TCORSSupport.Create;
begin
  // Do not allow credentials by default. It is a security leak.
  FOptions:=[];
  AllowedHeaders:=DefaultAllowedHeaders;
  AllowedOrigins:=DefaultAllowedOrigins;
  AllowedMethods:=DefaultAllowedMethods;
end;

procedure TCORSSupport.Assign(Source: TPersistent);

Var
  CS : TCORSSupport absolute source;

begin
  if (Source is TPersistent) then
    begin
    Enabled:=CS.Enabled;
    Options:=CS.Options;
    AllowedHeaders:=CS.AllowedHeaders;
    AllowedOrigins:=CS.AllowedOrigins;
    AllowedMethods:=CS.AllowedMethods;
    MaxAge:=CS.MaxAge;
    end
  else
  inherited Assign(Source);
end;

function TCORSSupport.ResolvedCORSAllowedOrigins(aRequest : TRequest): String;

begin
  if Trim(FAllowedOrigins)='' then
    Exit('*');
  Result:=MatchCORSOrigin(FAllowedOrigins,Trim(aRequest.GetCustomHeader('Origin')));
end;


function TCORSSupport.HandleRequest(aRequest: TRequest; aResponse: TResponse; aOptions: THandleCORSOptions): Boolean;

Var
  Full : Boolean;
  lOrigin : String;

begin
  Result:=False;
  if Not Enabled then
    exit;
  Full:=(hcFull in aOptions) or ((hcDetect in aOptions) and SameText(aRequest.Method,'OPTIONS'));
  lOrigin:=ResolvedCORSAllowedOrigins(aRequest);
  With aResponse do
    begin
    if lOrigin<>'*' then
      AddVaryHeader(aResponse,'Origin');
    if lOrigin<>'' then
      begin
      SetCustomHeader('Access-Control-Allow-Origin',lOrigin);
      if (coAllowCredentials in Options) then
        SetCustomHeader('Access-Control-Allow-Credentials','true');
      if Full then
        begin
        SetCustomHeader('Access-Control-Allow-Methods',AllowedMethods);
        SetCustomHeader('Access-Control-Allow-Headers',AllowedHeaders);
        if MaxAge>0 then
          SetCustomHeader('Access-Control-Max-Age',IntToStr(MaxAge));
        end;
      end;
    if Full and (hcSend in aOptions) then
      begin
      SetStatus(200,True);
      Result:=True;
      end;
    end;
end;

{ EHTTP }

function EHTTP.GetStatusCode: Integer;
begin
  Result:=FStatusCode;
  if Result=0 then
    Result:=HelpContext;
end;


procedure THTTPMimeItem.SetHeader(AIndex: Integer; const AValue: String);
begin
  FData[AIndex]:=Avalue;
end;

function THTTPMimeItem.GetDataSize: int64;
begin
  Result:=Length(Data);
end;

function THTTPMimeItem.GetHeader(AIndex: Integer): String;
begin
  Result:=FData[AIndex];
end;

function THTTPMimeItem.GetIsFile: Boolean;
begin
  Result:=inherited GetIsFile;
end;

procedure THTTPMimeItem.Process(Stream: TStream);

const
  CRLF : RawByteString = #13#10;

Var
  Line : RawByteString;
  len : SizeInt;
  D,S : RawBytestring;
  B : TBytes;
  lPos, lEnd, lWordPos : SizeInt;

begin
  D:='';
  B:=[];
  {$ifdef CGIDEBUG}SendMethodEnter('THTTPMimeItem.Process');{$ENDIF}
  SetLength(D,Stream.Size);
  if Length(D)>0 then
    Stream.ReadBuffer(D[1],Length(D));
  lPos:=1;
  Repeat
    lEnd:=Pos(CRLF,D,lPos);
    if lEnd=0 then
      Break;
    Line:=Copy(D,lPos,lEnd-lPos);
    lPos:=lEnd+2;
    if Line='' then
      Break;
    {$ifdef CGIDEBUG}SendDebug('Process data line: '+line);{$ENDIF}
    lWordPos:=1;
    S:=GetMimeHeaderWord(Line,lWordPos);
    While (S<>'') do
      begin
      ProcessHeader(lowercase(S),GetMimeHeaderWord(Line,lWordPos));
      S:=GetMimeHeaderWord(Line,lWordPos);
      end;
  until False;
  // The data from lPos on ends with a CR/LF. Strip the CR/LF
  Len:=Length(D)-lPos+1;
  If (len>2) then
    begin
    FDataSize := Len-2;
    SetLength(B,FDataSize);
    Move(D[lPos],B[0],FDataSize);
    RawData:=B;
    end
  else
    Data:='';
  {$ifdef CGIDEBUG}SendMethodExit('THTTPMimeItem.Process');{$ENDIF}
end;

procedure THTTPMimeItem.ProcessStreaming(const State: TContentStreamingState; const Buf; const Size: Integer);

  procedure AddData(const Buf; Size: SizeInt);
  var
    i: SizeInt;
  begin
    if Size > 0 then
      begin
      if GetIsFile then
        begin
        // Stream directly to file
        if not Assigned(FStream) then
          begin
          FStream := CreateTempUploadFile((Collection as TMimeItems).Files, Name, FileName, -1, FLocalFilename);
          FDataSize := 0;
          end;

        FStream.Write(Buf, Size);
        Inc(FDataSize, Size);
        end
      else
        begin
        i := FRawCount+Size;
        if i>Length(FRawData) then
          SetLength(FRawData, 2*i);
        Move(Buf, FRawData[FRawCount], Size);
        FRawCount := i;
        end;
      end;
  end;

var
  i, lPos, lEnd, lWordPos: SizeInt;
  Line, S: string;
begin
  if not FHeadersProcessed then
    begin
    if Size>0 then
      begin
      i := Length(FBuffer);
      SetLength(FBuffer, i + Size);
      Move(Buf, FBuffer[i+1], Size);
      if Copy(FBuffer, 1, 2) = #13#10 then
        i := 3
      else if i>3 then
        i := Pos(#13#10#13#10, FBuffer, i-2)+4
      else
        i := Pos(#13#10#13#10, FBuffer)+4;
      if i <> 4 then
        begin
        // The full headers are in the buffer now.
        lPos:=1;
        Repeat
          lEnd:=Pos(#13#10,FBuffer,lPos);
          if lEnd=0 then
            Break;
          Line:=Copy(FBuffer,lPos,lEnd-lPos);
          lPos:=lEnd+2;
          if Line='' then
            Break;
          {$ifdef CGIDEBUG}SendDebug('Process data line: '+line);{$ENDIF}
          lWordPos:=1;
          S:=GetMimeHeaderWord(Line,lWordPos);
          While (S<>'') do
            begin
            ProcessHeader(lowercase(S),GetMimeHeaderWord(Line,lWordPos));
            S:=GetMimeHeaderWord(Line,lWordPos);
            end;
        until False;
        FHeadersProcessed := True;

        if lPos<=Length(FBuffer) then
          AddData(FBuffer[lPos], Length(FBuffer)-lPos+1);
        FBuffer:='';
        end;
      end;
    end
  else
    AddData(Buf, Size);

  if State=cssEnd then
    begin
    if GetIsFile then
      FreeAndNil(FStream)
    else
      SetLength(FRawData, FRawCount);
    end;
end;

destructor THTTPMimeItem.Destroy;
begin
  FStream.Free;
  inherited Destroy;
end;

{ ---------------------------------------------------------------------
  THTTPHeader
  ---------------------------------------------------------------------}

function THTTPHeader.GetFieldCount: Integer;


Var
  h : THeader;

begin
  Result:=0;
  For H in THeader do
    If HeaderIsSet(H) then
      Inc(Result);
  Inc(Result,Ord(FVariables[hvXRequestedWith]<>''));
  Inc(Result,Ord(FVariables[hvSetCookie]<>''));
  Inc(Result,Ord(FVariables[hvCookie]<>''));
end;

function THTTPHeader.GetContentLength: Int64;
begin
  Result:=StrToInt64Def(GetHeader(hhContentLength),0);
end;

procedure THTTPHeader.SetContentLength(Value: Int64);
begin
  SetHeader(hhContentLength,IntToStr(Value));
end;


function THTTPHeader.GetFieldOrigin(AIndex: Integer; out H: THeader; out
  V: THTTPVAriableType): Boolean;


begin
  V:=hvUnknown;
  H:=Succ(hhUnknown);
  While (H<=High(THeader)) and (AIndex>=0) do
    begin
    If (GetHeader(H)<>'') then
      Dec(AIndex);
    H:=Succ(H);
    end;
  Result:=(AIndex<0);
  if Result then
    begin
    H:=Pred(H);
    Exit;
    end;
  h:=hhUnknown;
  if (AIndex>=0) then
    begin
    H:=hhUnknown;
    V:=hvXRequestedWith;
    if (FVariables[V]<>'') then
      Dec(AIndex);
    end;
  if (AIndex>=0) then
    begin
    V:=hvSetCookie;
    if (FVariables[V]<>'') then
      Dec(AIndex);
    end;
  if (AIndex>=0) then
    begin
    V:=hvCookie;
    if (FVariables[V]<>'') then
      Dec(AIndex);
    end;
  Result:=(AIndex<0);
  if not Result then V:=hvUnknown
end;

function THTTPHeader.GetServerPort: Word;
begin
  Result:=StrToIntDef(GetHTTPVariable(hvServerPort),0);
end;

procedure THTTPHeader.SetHTTPVariable(AIndex: Integer; const AValue: String);
begin
  if (AIndex>=0) and (Aindex<=Ord(High(THTTPVariableType))) then
    SetHTTPVariable(THTTPVariableType(AIndex),AValue);
end;

procedure THTTPHeader.SetHTTPVariable(AVariable: THTTPVariableType; const AValue: String);
begin
//  Touch(GetEnumName(TypeInfo(THTTPVariableType),Ord(AVariable))+'='+AValue);
  if FVariables[AVariable]=AValue then
    exit;
  if aVariable=hvContent then
    SetContentFromString(aValue)
  else
    FVariables[AVariable]:=AValue;
  if (AVariable=hvCookie) and (AValue<>'') then
    ParseCookies;
end;

procedure THTTPHeader.SetServerPort(AValue: Word);

begin
  SetHTTPVariable(hvServerPort,IntToStr(AValue));
end;

function THTTPHeader.GetSetFieldValue(Index: Integer): String;

Var
  H : THeader;
  V : THTTPVariableType;

begin
  if GetFieldOrigin(Index,H,V) then
    begin
    if H<>hhUnknown then
      Result:=GetHeader(H)
    else if V<>hVUnknown then
      Result:=GetHTTPVariable(V);
    end;
end;

function THTTPHeader.GetHeaderValue(AIndex: Integer): String;
begin
  if (AIndex>=0) and (AIndex<=Ord(High(THeader))) then
    Result:=GetHeader(THeader(AIndex))
  else
    Result:='';
end;

procedure THTTPHeader.SetHeaderValue(AIndex: Integer; const AValue: String);
begin
  if (AIndex>=0) and (AIndex<=Ord(High(THeader))) then
    SetHeader(THeader(AIndex),AValue);
end;

function THTTPHeader.GetHTTPVariable(AVariable: THTTPVariableType): String;

begin
  if aVariable=hvContent then
    begin
    if FContentDirty then
      begin
      {$IF SIZEOF(CHAR)=1}
      FVariables[AVariable]:=TEncoding.Default.GetAnsiString(FContentBytes)
      {$ELSE}
      FVariables[AVariable]:=TEncoding.Default.GetString(FContentBytes);
      {$ENDIF}
      end;
    end;
  Result:=FVariables[AVariable];
end;

type
  TParseState =
    (psStart, psContentType, psSearchParam, psParam, psSearchParamEqual, psSearchParamValue, psParamValueQuoted, psParamValue);

class function THTTPHeader.ParseContentType(const AContentType: String;
  Parameters: TStrings): String;
var
  len: Integer;
  ind: Integer;
  state: TParseState;
  start: Integer;
  paramname: string;
  paramvalue: string;
begin
  // See rfc1341, Content-Type
  Result := '';
  len := Length(AContentType);
  if len=0 then
    Exit;

  ind := 1;
  state := psStart;
  while ind <= len do
    begin
    case state of
      psStart:
        begin
        if not (AContentType[ind] in [' ']) then
          begin
          state := psContentType;
          start := ind;
          end;
        end;
      psContentType:
        begin
        if (AContentType[ind] in [' ', ';']) then
          begin
            Result := Copy(AContentType, start, ind-start);
          if not Assigned(Parameters) then
            Exit;
          state := psSearchParam;
          end;
        if (ind = len) then
          begin
          Result := Copy(AContentType, start, ind-start+1);
          end;
        end;
      psSearchParam:
        begin
        if not (AContentType[ind] in [' ', ';']) then
          begin
          state := psParam;
          start := ind;
          end;
        end;
      psParam:
        begin
        if (AContentType[ind] in [' ', '=']) then
          begin
            paramname := Copy(AContentType, start, ind-start);
          if AContentType[ind] = '=' then
            state := psSearchParamValue
          else
            state := psSearchParamEqual
          end;
        end;
      psSearchParamEqual:
        begin
        if (AContentType[ind] = '=') then
          state := psSearchParamValue;
        end;
      psSearchParamValue:
        begin
        if (AContentType[ind] = '"') then
          begin
          state := psParamValueQuoted;
          start := ind +1;
          end
        else if (AContentType[ind] <> ' ') then
          begin
          state := psParamValue;
          start := ind;
          end;
        end;
      psParamValue:
        begin
        if (AContentType[ind] in [' ', ';']) then
          begin
          paramvalue := Copy(AContentType, start, ind-start);
          Parameters.Values[paramname] := paramvalue;

          state := psSearchParam;
          end
        else if (ind = len) then
          begin
          paramvalue := Copy(AContentType, start, ind-start+1);
          Parameters.Values[paramname] := paramvalue;
          end
        end;
      psParamValueQuoted:
        begin
        if AContentType[ind] = '"' then
          begin
          paramvalue := Copy(AContentType, start, ind-start);
          Parameters.Values[paramname] := paramvalue;

          state := psSearchParam;
          end
        else if (ind = len) then
          begin
          paramvalue := Copy(AContentType, start, ind-start+1);
          Parameters.Values[paramname] := paramvalue;
          end
        end;
    end;

    inc(ind);
    end;
end;

function THTTPHeader.GetHTTPVariable(AIndex: Integer): String;
begin
  if (AIndex>=0) and (AIndex<=Ord(High(THTTPVariableType))) then
    Result:=GetHTTPVariable(THTTPVariableType(AIndex))
  else
    Result:='';
end;

class function THTTPHeader.IndexToHTTPHeader(AIndex: Integer): THeader;

Const
  IDX : Array[THeader] of Integer =
      (-1,
       1,2,3,4,
       -1,-1,-1,5,-1,
       6,7,8,
       9,-1,-1,-1,
       10,12,-1,13,-1,
       14,34,-1,15,26,
       -1,-1,16,17,-1,
       18,-1,-1,-1,19,
       20,21,-1,-1,
       -1,-1,23,-1,
       -1,-1,24);

begin
  Result:=High(THeader);
  While (Result>hhUnknown) and (IDX[Result]<>AIndex) do
    Result:=Pred(Result);
end;

class function THTTPHeader.IndexToHTTPVariable(AIndex: Integer
  ): THTTPVariableType;

Const
  IDX : Array[THTTPVariableType] of Integer =
      (-1,
       0,31,11,22,36,
       25,26,27,28,29,
       30,32,33,35);

begin
  Result:=High(THTTPVariableType);
  While (Result>hvUnknown) and (IDX[Result]<>AIndex) do
    Result:=Pred(Result);
end;

function THTTPHeader.GetSetField(AIndex: Integer): String;

Var
  H : THeader;
  V : THTTPVariableType;

begin
  if GetFieldOrigin(AIndex,H,V) then
    if H<>hhUnknown then
      Result:=HTTPHeaderNames[H]+': '+GetHeader(H)
    else if V<>hVUnknown then
      Result:=GetVariableHeaderName(V)+': '+GetHTTPVariable(V);
end;

function THTTPHeader.GetCustomHeaders: TStringList;
begin
  If FCustomHeaders=Nil then
    FCustomHeaders:=TStringList.Create;
  Result:=FCustomHeaders;
end;

function THTTPHeader.GetSetFieldName(AIndex: Integer): String;

Var
  H : THeader;
  V : THTTPVariableType;

begin
  if GetFieldOrigin(AIndex,H,V) then
    if H<>hhUnknown then
      Result:=HTTPHeaderNames[H]
    else
      Result:=GetVariableHeaderName(V);
end;

procedure THTTPHeader.SetContentBytes(AValue: TBytes);
begin
  if FContentBytes=AValue then Exit;
  FContentBytes:=AValue;
  FContentDirty:=True;
end;


function THTTPHeader.GetFieldValue(Index: Integer): String;

Var
  H : THeader;
  V : THTTPVariableType;

begin
  Result:='';
  H:=IndexToHTTPHeader(Index);
  if (H<>hhUnknown) then
    Result:=GetHeader(H)
  else
    begin
    V:=IndexToHTTPVariable(Index);
    if V<>hvUnknown then
      Result:=GetHTTPVariable(V)
    end;
end;

procedure THTTPHeader.SetCookieFields(const AValue: TStrings);
begin
  FCookieFields.Assign(AValue);
end;


procedure THTTPHeader.SetFieldValue(Index: Integer; const Value: String);


Var
  H : THeader;
  V : THTTPVariableType;

begin
  H:=IndexToHTTPHeader(Index);
  if (H<>hhUnknown) then
    SetHeader(H,Value)
  else
    begin
    V:=IndexToHTTPVariable(Index);
    if V<>hvUnknown then
      SetHTTPVariable(V,Value)
    end;
(* if (Index>=1) and (Index<=NoHTTPFields) then
    begin
    FFields[Index]:=Value;
    If (Index=11) then
    end
  else
    case Index of
      0  : FHTTPVersion:=Value;
      25 : ; // Property PathInfo : String index 25 read GetFieldValue Write SetFieldValue;
      26 : ; // Property PathTranslated : String Index 26 read GetFieldValue Write SetFieldValue;
      27 : ; // Property RemoteAddress : String Index 27 read GetFieldValue Write SetFieldValue;
      28 : ; // Property RemoteHost : String Index 28 read  GetFieldValue Write SetFieldValue;
      29 : ; // Property ScriptName : String Index 29 read  GetFieldValue Write SetFieldValue;
      30 : ; // Property ServerPort : Word Read GetServerPort; // Index 30 in TRequest
      36 : FHTTPXRequestedWith:=Value;
    end;
*)
end;

procedure THTTPHeader.ParseFirstHeaderLine(const line: String);
begin
  // Do nothing.
end;

procedure THTTPHeader.ParseCookies;

Var
  P : Integer;
  S,C : String;

begin
{$ifdef cgidebug}  SendMethodEnter('Parsecookies');{$endif}
  FCookieFields.Clear;
  S:=Cookie;
  While (S<>'') do
    begin
    P:=Pos(';',S);
    If (P=0) then
      P:=length(S)+1;
    C:=Copy(S,1,P-1);
    While (P<Length(S)) and (S[P+1]=' ') do
      Inc(P);
    System.Delete(S,1,P);
    FCookieFields.Add(HTTPDecode(C));
    end;
{$ifdef cgidebug}  SendMethodExit('Parsecookies done');{$endif}
end;

procedure THTTPHeader.SetContentFromString(aValue: AnsiString);
begin
  ContentBytes:=TEncoding.Default.GetAnsiBytes(aValue);
end;

procedure THTTPHeader.SetContentFromString(aValue: UnicodeString);
begin
  ContentBytes:=TEncoding.Default.GetBytes(aValue);
end;

constructor THTTPHeader.Create;
begin
  FCookieFields:=TStringList.Create;
  FQueryFields:=TStringList.Create;
  FContentFields:=TStringList.Create;
  FHttpVersion := '1.1';
end;

destructor THTTPHeader.Destroy;

begin
  FreeAndNil(FCustomHeaders);
  FreeAndNil(FContentFields);
  FreeAndNil(FQueryFields);
  FreeAndNil(FCookieFields);
  inherited Destroy;
end;


function THTTPHeader.HeaderIsSet(AHeader: THeader): Boolean;
begin
  Result:=(FFields[AHeader]<>'');
end;

function THTTPHeader.GetHeader(AHeader: THeader): String;
begin
  Result:=FFields[AHeader];
end;

class function THTTPHeader.CleanHeader(AValue : string) : string;
// Clean up header value: no CR/LF or NULL.

var
  P : PChar;
  I : Integer;
begin
  Result:=aValue;
  UniqueString(Result);
  P:=PChar(Result);
  For I:=1 to Length(Result) do
    begin
    if P^ in [#0,#10,#13] then
      P^:=' ';
    inc(P);
    end;
end;

procedure THTTPHeader.SetHeader(AHeader: THeader; const AValue: String);
begin
//  Touch(GetEnumName(TypeInfo(THEader),ORd(AHeader))+'='+AValue);
  FFields[AHeader]:=CleanHeader(AValue);
end;


function THTTPHeader.GetFieldByName(const AName: String): String;

var
  H : THeader;

begin
  H:=HeaderType(aName);
    If (h<>hhUnknown) then
    Result:=GetHeader(h)
  else
    Result:=GetCustomHeader(AName);
end;

class function THTTPHeader.GetVariableHeaderName(AVariable: THTTPVariableType
  ): String;
begin
  Case AVariable of
    hvSetCookie : Result:=HeaderSetCookie;
    hvCookie : Result:=HeaderCookie;
    hvXRequestedWith : Result:=HeaderXRequestedWith;
  else
    Result:='';
  end;
end;

class function THTTPHeader.GetVariableHeaderType(const aName: string
  ): THTTPVariableType;

begin
  Case IndexText(aName,[FieldCookie,FieldSetCookie,FieldXRequestedWith]) of
    0 : Result:=hvCookie;
    1 : Result:=hvSetCookie;
    2 : Result:=hvXRequestedWith;
  else
    Result:=hvUnknown;
  end;
end;

function THTTPHeader.GetCustomHeader(const Name: String): String;
begin
  if Assigned(FCustomHeaders) then
    Result:=CustomHeaders.Values[Name]
  else
    Result:='';
end;

procedure THTTPHeader.SetCustomHeader(const Name, Value: String);
var
  lValue : String;
begin
  lValue:=CleanHeader(Value);
  if GetCustomHeader(Name) = '' then
    CustomHeaders.Add(Name + '=' + lValue)
  else
    CustomHeaders.Values[Name] := lValue;
end;

function THTTPHeader.LoadFromStream(Stream: TStream; IncludeCommand: Boolean
  ): integer;

Var
  S : TStrings;

begin
  S:=TStringList.Create;
  Try
    S.LoadFromStream(Stream);
    Result:=LoadFromStrings(S,IncludeCommand);
  Finally
    S.Free;
  end;
end;

function THTTPHeader.LoadFromStrings(Strings: TStrings; IncludeCommand: Boolean
  ): integer;

Var
  P  : Integer;
  S,VN : String;

begin
  Result:=0;
  if (Strings.Count>0) then
    begin
    if IncludeCommand then
      begin
      ParseFirstHeaderLine(Strings[0]);
      Inc(Result);
      end;
    While (Result<Strings.Count) and (Strings[Result]<>'') do
      begin
      S:=Strings[Result];
      P:=Pos(':',S);
      if (P<>0) then
        begin
        VN:=Copy(S,1,P-1);
        Delete(S,1,P);
        P:=GetFieldNameIndex(VN);
        If (P<>0) then                     // Changed -1 in 0
          SetFieldValue(P,trim(S))         // Added TRIM
        else                               // Added else
          SetCustomHeader(VN, trim(S));
        end;
      Inc(Result);
      end;
    end;
end;

procedure THTTPHeader.SetFieldByName(const AName, AValue: String);

var
  H : THeader;
  V : THTTPVariableType;

begin
  H:=HeaderType(aName);
  If (h<>hhUnknown) then
    SetHeader(H,aValue)
  else
    begin
    V:=GetVariableHeaderType(aName);
    if V<>hvUnknown then
      SetHTTPVariable(V,aValue)
    else
      SetCustomHeader(AName,AValue);
    end;
end;

{ ---------------------------------------------------------------------
  TMimeItems
  ---------------------------------------------------------------------}

function TMimeItems.GetP(AIndex : Integer): TMimeItem;
begin
  Result:=TMimeItem(Items[Aindex]);
end;


procedure TMimeItems.CreateUploadFiles(Files: TUploadedFiles; Vars : TStrings);

Var
  I : Integer;
  P : TMimeItem;
  Name,Value : String;

begin
  For I:=Count-1 downto 0 do
    begin
    if (Files.Count>=TUploadedFiles.MaxUploadFiles) then
      PayloadTooLarge('Too many files uploaded');
    P:=GetP(i);
    If (P.Name='') then
      P.Name:='DummyFileItem'+IntToStr(i);
    if (TUploadedFiles.MaxUploadFileSize>0) and (P.DataSize>TUploadedFiles.MaxUploadFileSize) then
      PayLoadTooLarge('File size exceeds maximum file size');
    // Only use filename part, avoids sending malicious filenames.
    P.FileName:=ExtractFileName(SetDirSeparators(P.FileName));
    //Raise Exception.CreateFmt('Invalid multipart encoding: %s',[FI.Data]);
{$ifdef CGIDEBUG}
    With P Do
      begin
      SendSeparator;
      SendDebug  ('PMP item Name        : '+Name);
      SendDebug  ('PMP item Disposition : '+Disposition);
      SendDebug  ('PMP item FileName    : '+FileName);
      SendBoolean('PMP item IsFile      : ',IsFile);
      SendDebug  ('PMP item ContentType : '+ContentType);
      SendDebug  ('PMP item Description : '+Description);
      SendInteger('PMP item DLen        : ',Datasize);
      SendDebug  ('PMP item Data        : '+Data);
      end;
{$endif CGIDEBUG}
    Name:=P.Name;
    If Not P.IsFile Then
      Value:=P.Data
    else
      begin
      Value:=P.FileName;
      if SupportsStreamingProcessing then
        P.CreateUploadedFileStreaming(Files)
      else
        P.CreateUploadedFile(Files);
      end;
    Vars.Add(Name+'='+Value)
    end;
end;

function TMimeItem.GetIsFile: Boolean;
begin
  Result:=(FileName<>'');
end;

function TMimeItem.ProcessHeader(const AHeader, AValue: String): Boolean;

begin
  Result:=True;
  Case AHeader of
   'content-disposition' : Disposition:=Avalue;
   'name': Name:=Avalue;
   'filename' : FileName:=AValue;
   'content-description' :  description:=AValue;
   'content-type' : ContentType:=AValue;
  else
    Result:=False;
  end;
end;

procedure TMimeItem.SaveToFile(const AFileName: String);

Var
  F : TFileStream;

begin
  F:=TFileStream.Create(AFileName,fmCreate);
  Try
    SaveToStream(F);
  finally
    F.Free;
  end;
end;

procedure TMimeItem.SaveToStream(aStream: TStream);

begin
{$IFDEF VER3_2}
  aStream.WriteBuffer(FRawData[0],DataSize);
{$ELSE}
  aStream.WriteBuffer(FRawData,0,DataSize);
{$ENDIF}
end;

destructor TMimeItem.Destroy;

begin
  if (FLocalFilename<>'') and not FUploadAdded then
    DeleteFile(FLocalFilename);
  inherited Destroy;
end;

function TMimeItem.CreateUploadedFile(Files: TUploadedFiles): TUploadedFile;

Var
  J : Int64;
  LFN : String;
  F : TFileStream;

begin
  J:=DataSize;
  if (J=0){zero lenght file} or
     ((J=2)and ((FRawData[0]=13) and (FRawData[1]=10))){empty files come as a simple empty line} then
    LFN:='' //No tmp file will be created for empty files
  else
    begin
    F:=CreateTempUploadFile(Files,Name,FileName,J,LFN);
    FLocalFilename := LFN;
    try
      SaveToStream(F);
    finally
      F.Free;
    end;
    end;
  Result := CreateFile(Files);
end;

function TMimeItem.CreateFile(Files: TUploadedFiles): TUploadedFile;
begin
  Result:=Nil;
  if (FLocalFileName<>'') then
   begin
   Result:=Files.Add as TUploadedFile;
   FUploadAdded:=True;
   with Result do
     begin
     FieldName:=Self.Name;
     FileName:=Self.FileName;
     ContentType:=Self.ContentType;
     Disposition:=Self.Disposition;
     Size:=Self.Datasize;
     LocalFileName:=self.FLocalFileName;
     Description:=Self.Description;
     end;
   end;
end;

function TMimeItem.GetData: String;
begin
{$IF SIZEOF(CHAR)=2}
  Result:=TEncoding.Default.GetString(FRawData);
{$ELSE}
  Result:=TEncoding.Default.GetAnsiString(FRawData);
{$ENDIF}
end;

procedure TMimeItem.SetData(AValue: String);
begin
{$IF SIZEOF(CHAR)=2}
  FRawData:=TEncoding.Default.GetBytes(AValue);
{$ELSE}
  FRawData:=TEncoding.Default.GetAnsiBytes(AValue);
{$ENDIF}
end;

function TMimeItem.CreateUploadedFileStreaming(Files: TUploadedFiles): TUploadedFile;
begin
  if FLocalFilename='' then
    // Even though this class supports streaming processing of data, does not
    // mean it is being used that way. In those cases the non-streaming file-
    // creation has to take place: (For example, CGI does not use the
    // streaming capabilities (may 2021))
    Result:=CreateUploadedFile(Files)
  else
    Result:=CreateFile(Files);
end;


{
  This needs MASSIVE improvements for large files.
  Best would be to do this directly from the input stream
  and save the files at once if needed. (e.g. when a
  certain size is reached.)
}

procedure TMimeItems.FormSplit(var Cnt : RawByteString; const boundary: RawByteString);

Const
  DashDash : RawByteString = '--';
  CRLF : RawByteString = #13#10;

// Splits the form into items
var
  Sep : rawbytestring;
  SLen, lStart, lLast, lNext, lPartLen : SizeInt;
  FI : TMimeItem;
  S : TBytesStream;
  B : TBytes;


begin
  B:=[];
  {$ifdef CGIDEBUG}SendMethodEnter('TMimeItems.FormSplit');{$ENDIF}
  FBoundary := boundary;
  Sep:=DashDash+boundary+CRLF;
  Slen:=length(Sep);
  // The parts are between the first marker and the last marker
  lStart:=Pos(Sep,Cnt);
  if lStart=0 then
    Exit;
  Inc(lStart,SLen);
  lLast:=Pos(DashDash+Boundary+DashDash,Cnt)-1;
  While lStart<=lLast do
    begin
    lNext:=Pos(Sep,Cnt,lStart);
    if (lNext=0) or (lNext+SLen-1>lLast) then
      lPartLen:=lLast-lStart+1
    else
      lPartLen:=lNext-lStart;
    SetLength(B,lPartLen);
    if lPartLen>0 then
      System.Move(Cnt[lStart],B[0],lPartLen);
    S:=TBytesStream.Create(B);
    try
      FI:=AddPart;
      FI.Process(S)
    finally
      S.Free;
    end;
    lStart:=lStart+lPartLen+SLen;
    end;
  Cnt:='';
  {$ifdef CGIDEBUG}SendMethodExit('TMimeItems.FormSplit');{$ENDIF}
end;

function TMimeItems.AddPart: TMimeItem;

begin
  if (MaxParts>0) and (Count>=MaxParts) then
    PayloadTooLarge(SErrTooManyMimeParts);
  Result:=Add as TMimeItem;
end;

Function TMimeItems.First: TMimeItem;
begin
  If Count = 0 then
    Result := Nil
  else
    Result := Parts[0];
end;

Function TMimeItems.Last: TMimeItem;
begin
  If Count = 0 then
    Result := nil
  else
    Result := Parts[Count - 1];
end;

class function TMimeItems.SupportsStreamingProcessing: Boolean;
begin
  Result := False;
end;

procedure TMimeItems.SetBoundary(const AValue: string);
begin
  FBoundary := AValue;
end;

procedure TMimeItems.ProcessStreamingMultiPart(const State: TContentStreamingState; const Buf; const Size: Integer);
begin
  raise Exception.Create('Streaming processing of data not supported');
end;

{ -------------------------------------------------------------------
  TRequest
  -------------------------------------------------------------------}

constructor TRequest.Create;
begin
  inherited create;
  FHandleGetOnPost:=True;
  FFiles:=CreateUploadedFiles;
  FFiles.FRequest:=Self;
  FKeepUploadedFiles:=DefaultKeepUploadedFiles;
  FLocalPathPrefix:='-';
  AllocateRequestID;
end;

function TRequest.CreateUploadedFiles: TUploadedFiles;

Var
  CC : TUploadedFilesClass;
  CI : TUploadedFileClass;

begin
  CC:=UploadedFilesClass;
  CI:=UploadedFileClass;
  if (CC=Nil) then
    CC:=TUploadedFiles;
  if (CI=Nil) then
    CI:=TUploadedFile;
  Result:=CC.Create(CI);
end;

function TRequest.CreateMimeItems: TMimeItems;

Var
  CC : TMimeItemsClass;
  CI : TMimeItemClass;

begin
  CC:=MimeItemsClass;
  CI:=MimeItemClass;
  if (CC=Nil) then
    CC:=TMimeItems;
  if (CI=Nil) then
    CI:=TMimeItem;
  Result:=CC.Create(CI);
  Result.Files := Files;
end;

destructor TRequest.destroy;
begin
  FreeAndNil(FRouteParams);
  if Assigned(FFiles) and not FKeepUploadedFiles then
    DeleteTempUploadedFiles;
  FreeAndNil(FFiles);
  FreeAndNil(FMimeItems);
  inherited destroy;
end;

function TRequest.GetNextPathInfo: String;

Var
  P : String;
  i : Integer;

begin
  P:=PathInfo;
{$ifdef CGIDEBUG}SendDebug(Format('Pathinfo: "%s" "%s"',[P,FReturnedPathInfo]));{$ENDIF}
  if (P <> '') and (P[length(P)] = '/') then
    Delete(P, length(P), 1); // last char is '/'
  If (P<>'') and (P[1]='/') then
    Delete(P,1,1);
  Delete(P,1,Length(IncludeHTTPPathDelimiter(FReturnedPathInfo)));
 {$ifdef CGIDEBUG}SendDebug(Format('Pathinfo: "%s" "%s"',[P,FReturnedPathInfo]));{$ENDIF}
  I:=Pos('/',P);
  If (I=0) then
    I:=Length(P)+1;
  Result:=Copy(P,1,I-1);
  FReturnedPathInfo:=IncludeHTTPPathDelimiter(FReturnedPathInfo)+Result;
 {$ifdef CGIDEBUG}SendDebug(Format('Pathinfo: "%s" "%s" : %s',[P,FReturnedPathInfo,Result]));{$ENDIF}
end;

function TRequest.ToString: rtlstring;
begin
  Result:='['+RequestID+'] : '+URL;
end;

procedure TRequest.ParseFirstHeaderLine(const line: String);
var
  i: Integer;
begin
  FCommandLine := line;
  i := Pos(' ', line);
  FCommand := UpperCase(Copy(line, 1, i - 1));
  Method:=FCommand;
  URI := Copy(line, i + 1, Length(line));

  // Extract HTTP version
  i := Pos(' ', URI);
  if i > 0 then
  begin
    FHttpVersion := Copy(URI, i + 1, Length(URI));
    URI := Copy(URI, 1, i - 1);
    FHttpVersion := Copy(FHttpVersion, Pos('/', FHttpVersion) + 1, Length(FHttpVersion)); // Changed HttpVersion in HttpVersion
    HTTPVersion:= FHttpVersion;
  end;

  // Extract query string
  i := Pos('?', URI);
  if i > 0 then
  begin
    Query:= Copy(URI, i + 1, Length(URI));
    URI := Copy(URI, 1, i - 1);
  end;
end;

function TRequest.GetLocalPathPrefix: string;
var
  pi: String;
  i: Cardinal;
begin
  if FLocalPathPrefix='-' then
    begin
    pi := PathInfo;
    FLocalPathPrefix := '';
    i := 0;
    repeat
    i := PosEx('/',PI,i+1);
    if i > 0 then
      FLocalPathPrefix := FLocalPathPrefix + '../';
    until i=0;
    end;
  result := FLocalPathPrefix;
end;


function TRequest.GetFirstHeaderLine: String;
begin
  Result := Command + ' ' + URI;
  if Length(HttpVersion) > 0 then
    Result := Result + ' HTTP/' + HttpVersion;
end;

function TRequest.GetRP(const AParam : String): String;
begin
  if Assigned(FRouteParams) then
    Result:=FRouteParams.Values[AParam]
  else
    Result:='';
end;

procedure TRequest.SetRP(const AParam : String; const AValue: String);
begin
  if (AValue<>GetRP(AParam)) And ((AValue<>'')<>Assigned(FRouteParams)) then
    FRouteParams:=TStringList.Create;
  if (AValue<>'') and Assigned(FRouteParams) then
    FRouteParams.Values[AParam]:=AValue;
end;

procedure TRequest.AllocateRequestID;
begin
  if Assigned(IDAllocator) then
    IDAllocator(FRequestID);
  if FRequestID='' then
{$IFDEF CPU64}
    FRequestID:=IntToStr(InterlockedIncrement64(_RequestCount));
{$ELSE}
    FRequestID:=IntToStr(InterlockedIncrement(_RequestCount));
{$ENDIF}
end;

function TRequest.AllowReadContent: Boolean;
begin
  Result:=True;
end;

procedure TRequest.HandleUnknownEncoding(const AContentType: String;
  Stream: TStream);
begin
  If Assigned(FOnUnknownEncoding) then
    FOnUnknownEncoding(Self,AContentType,Stream);
end;

procedure TRequest.ReadContent;
begin
  // Implement in descendents
end;

procedure TRequest.ProcessQueryString(const FQueryString: String; SL: TStrings);


var
  queryItem : String;
  delimiter : Char;
  aString : String;
  aSepStr : String;
  aPos    : Integer;
  aLenStr : Integer;
  aLenSep : Integer;

  function hexConverter(h1, h2 : Char) : Char;

  var
    B : Byte;

  begin
    B:=(Pos(upcase(h1),hexTable)-1)*16;
    B:=B+Pos(upcase(h2),hexTable)-1;
    Result:=chr(B);
  end;


  procedure InitToken(aStr, aSep : String);

  begin
    aString := aStr;
    aSepStr := aSep;
    aPos    := 1;
    aLenStr := Length(aString);
    aLenSep := Length(aSepStr);
  end;

  function NextToken(out aToken : String; out aSepChar : Char) : Boolean;

  var
    i : Integer;
    j : Integer;
    BoT : Integer;
    EoT : Integer;
    isSep : Boolean;

  begin
    if aPos > aLenStr then Exit(false);
    Result := true;
    BoT:=aPos;
    EoT:=aPos;
    for i:=aPos to aLenStr do
      begin
      IsSep := false;
      for j := 1 to aLenSep do
        begin
        if aString[i] = aSepStr[j] then
          begin
          IsSep := true;
          Break;
          end;
        end;
      if IsSep then
        begin
        EoT  := i;
        aPos := i + 1;
        aSepChar := aString[i];
        Break;
        end
      else
        begin
        if i = aLenStr then
          begin
          EoT  := i+1;
          aPos := i+1;
          Break;
          end;
        end;
      end;
    aToken := Copy(aString, BoT, EoT - BoT);
  end;


begin
{$ifdef CGIDEBUG}SendMethodEnter('ProcessQueryString');{$endif CGIDEBUG}
  InitToken(FQueryString, '&');
  while NextToken(QueryItem, delimiter) do
    begin
    if (QueryItem<>'') then
      begin
      QueryItem:=HTTPDecode(QueryItem);
      SL.Add(QueryItem);
      end;
    end;
{$ifdef CGIDEBUG}SendMethodExit('ProcessQueryString');{$endif CGIDEBUG}
end;

function TRequest.RequestUploadDir: String;

begin
  Result:=DefaultRequestUploadDir;
end;

function TRequest.GetTempUploadFileName(const AName, AFileName: String;
  ASize: Int64): String;

Var
  D : String;

begin
  D:=RequestUploadDir;
  if (D='') then
    D:=GetTempDir; // Note that this may require a TEMP environment variable to be set by the webserver.
  Result:=RandomTempFileName(D, 'CGI');
end;

procedure TRequest.DeleteTempUploadedFiles;
begin
  if Assigned(FFiles) then
    FFiles.DeleteTempUploadedFiles;
end;

procedure TRequest.InitHeaderRequestVars;

var
  R : String;

begin
{$ifdef CGIDEBUG}
  SendMethodEnter('TRequest.InitHeaderRequestVars');
{$endif}
  R:=Method;
  if (R='') then
    Raise EHTTP.CreateHelp(SErrNoRequestMethod,400);
  // Always process QUERYSTRING.
  InitGetVars;
{$ifdef CGIDEBUG}
  SendMethodExit('TRequest.InitHeaderRequestVars');
{$endif}
end;

procedure TRequest.InitContentRequestVars;

var
  R : String;

begin
{$ifdef CGIDEBUG}
  SendMethodEnter('TRequest.InitContentRequestVars');
{$endif}
  R:=Method;
  // POST and PUT, force post var treatment.
  // To catch other methods we do not treat specially, we'll do the same if contentlength>0
  if (CompareText(R,'POST')=0) or (CompareText(R,'PUT')=0) or (ContentLength>0) then
    InitPostVars;
{$ifdef CGIDEBUG}
  SendMethodExit('TRequest.InitContentRequestVars');
{$endif}
end;


procedure TRequest.InitRequestVars;

begin
  InitHeaderRequestVars;
  InitContentRequestVars;
end;

procedure TRequest.InitPostVars;

Var
  M  : TBytesStream;
  Cl : Integer;
  CT : String;

begin
{$ifdef CGIDEBUG}
  SendMethodEnter('InitPostVars');
{$endif}
  CL:=ContentLength;
  if (CL<>0) and (Length(ContentBytes)>0) then
    begin
    M:=TBytesStream.Create(ContentBytes);
    Try
      CT:=ContentType;
      FStreamingContentType := DerriveStreamingContentType;
      case FStreamingContentType of
        sctMultipart:       ProcessMultiPart(M, CT, ContentFields);
        sctFormUrlEncoded:  ProcessUrlEncoded(M, ContentFields);
      else
        HandleUnknownEncoding(CT,M)
      end;
    finally
      M.Free;
    end;
    end;
{$ifdef CGIDEBUG}
  SendMethodExit('InitPostVars');
{$endif}
end;

procedure TRequest.InitGetVars;
Var
  FQueryString : String;

begin
{$ifdef CGIDEBUG}
  SendMethodEnter('InitGetVars');
{$endif}
  FQueryString:=QueryString;
  If (FQueryString<>'') then
    ProcessQueryString(FQueryString, QueryFields);
{$ifdef CGIDEBUG}
  SendMethodExit('InitGetVars');
{$endif}
end;

procedure TRequest.InitContent(const AContent: String);
begin
  SetContentFromString(aContent);
end;


procedure TRequest.ProcessMultiPart(Stream: TStream; const Boundary: String;
  SL: TStrings);

Var
  L : TMimeItems;
  B : String;
  S : RawByteString;
  ST: TStringList;

begin
  S:='';
{$ifdef CGIDEBUG} SendMethodEnter('ProcessMultiPart');{$endif CGIDEBUG}
  ST := TStringList.Create;
  try
    ParseContentType(Boundary, ST);
    B := ST.Values['boundary'];
  finally
    ST.Free;
  end;
  L:=CreateMimeItems;
  Try
    SetLength(S,Stream.Size);
    If Length(S)>0 then
      begin
      Stream.Read(S[1],Length(S));
      Stream.Position:=0;
      end;
    L.FormSplit(S,B);
    L.CreateUploadFiles(Files,SL);
  Finally
    L.Free;
  end;
{$ifdef CGIDEBUG}  SendMethodExit('ProcessMultiPart');{$endif CGIDEBUG}
end;

procedure TRequest.ProcessURLEncoded(Stream: TStream; SL: TStrings);

var
  S : String;

begin
  S:='';
{$ifdef CGIDEBUG} SendMethodEnter('ProcessURLEncoded');{$endif CGIDEBUG}
  SetLength(S,Stream.Size div SizeOf(Char)); // Skip added Null.
  Stream.ReadBuffer(S[1],Stream.Size);
{$ifdef CGIDEBUG}SendDebugFmt('Query string : %s',[s]);{$endif CGIDEBUG}
  ProcessQueryString(S,SL);
{$ifdef CGIDEBUG} SendMethodEnter('ProcessURLEncoded');{$endif CGIDEBUG}
end;

procedure TRequest.ProcessStreamingContent(const State: TContentStreamingState; const Buf; const Size: SizeInt);
var
  HeaderCL: Int64;
begin
  if State=cssStart then
    begin
    FStreamingBodySize:=0;
    if (MaxBodySize>0) and HeaderIsSet(hhContentLength)
       and TryStrToInt64(GetHeader(hhContentLength),HeaderCL) and (HeaderCL>MaxBodySize) then
      PayloadTooLarge('Payload size exceeds maximum size');
    end;
  if (MaxBodySize>0) and (Size>MaxBodySize-FStreamingBodySize) then
    PayloadTooLarge('Payload size exceeds maximum size');
  if Size>0 then
    Inc(FStreamingBodySize,Size);
  if state = cssStart then
    FStreamingContentType := DerriveStreamingContentType;
  case FStreamingContentType of
    sctMultipart:       ProcessStreamingMultiPart(State, Buf, Size);
    sctFormUrlEncoded:  ProcessStreamingUrlEncoded(State, Buf, Size);
  else
    HandleStreamingUnknownEncoding(State, Buf, Size)
  end;
  HandleStreamEncoding(State, Buf, Size);
end;

function TRequest.DerriveStreamingContentType(): TStreamingContentType;
var
  CT: string;
begin
  CT:=Uppercase(ParseContentType(ContentType, nil));
  if CT='MULTIPART/FORM-DATA' then
    Result := sctMultipart
  else if CT='APPLICATION/X-WWW-FORM-URLENCODED' then
    Result := sctFormUrlEncoded
  else
    Result := sctUnknown
end;

procedure TRequest.ProcessStreamingMultiPart(const State: TContentStreamingState; const Buf; const Size: SizeInt);
Var
  ST: TStrings;
  S: RawByteString;
begin
{$ifdef CGIDEBUG} SendMethodEnter('ProcessStreamingMultiPart');{$endif CGIDEBUG}
  if State=cssStart then
    begin
    ST := TStringList.Create;
    try
      ParseContentType(ContentType, ST);
      FMimeItems := CreateMimeItems;
      FMimeItems.Boundary := ST.Values['boundary'];
    finally
      ST.Free;
    end;
    end;

  if FKeepFullContents or not FMimeItems.SupportsStreamingProcessing then
    ProcessStreamingSetContent(State, Buf, Size);

  if FMimeItems.SupportsStreamingProcessing then
    FMimeItems.ProcessStreamingMultiPart(State, Buf, Size);

  if State=cssEnd then
    begin
    FMimeItems.CreateUploadFiles(Files, ContentFields);
    if not FMimeItems.SupportsStreamingProcessing then
      begin
      S := TEncoding.Default.GetAnsiString(ContentBytes);
      FMimeItems.FormSplit(S, FMimeItems.Boundary);
      FMimeItems.CreateUploadFiles(Files, ContentFields);
      end
    else if not FKeepFullContents then
      begin
      SetContentFromString(FMimeItems.Preamble);
      end;
    FreeAndNil(FMimeItems);
    FContentRead := True;
    end;
end;

procedure TRequest.ProcessStreamingURLEncoded(const State: TContentStreamingState; const Buf; const Size: SizeInt);
begin
  // This implementation simply collects the contents, and then parses this
  // content.
  // ToDo: replace this with some code that really parses the content
  // block-by-block.
  ProcessStreamingSetContent(State, Buf, Size);
  if state=cssEnd then
    begin
    ProcessQueryString(Content, ContentFields);
    if not KeepFullContents then
      ContentBytes:=[];
    end;
end;

procedure TRequest.HandleStreamingUnknownEncoding(const State: TContentStreamingState; const Buf; const Size: SizeInt);
var
  S: TStream;
begin
  ProcessStreamingSetContent(State, Buf, Size);
  if Assigned(FOnUnknownEncoding) then
    begin
    if state=cssEnd then
      begin
      try
        S := TStringStream.Create(Content);
        FOnUnknownEncoding(Self,ContentType,nil);
      finally
        S.Free;
      end;
      end;
    end;
end;

procedure TRequest.ProcessStreamingSetContent(const State: TContentStreamingState; const Buf; const Size: SizeInt);
var
  CL, NewLen, NewCap: SizeInt;
  HeaderCL: Int64;
begin
  {$ifdef CGIDEBUG} SendMethodEnter('ProcessStreamingSetContent');{$endif CGIDEBUG}
  if State=cssStart then
    begin
    FStreamingContentRead:=0;
    FStreamingContent:=[];
    // First time this code is called. Search for a content-length
    // header and use it as hint for the content-length.
    if HeaderIsSet(hhContentLength) and TryStrToInt64(GetHeader(hhContentLength), HeaderCL)
       and (HeaderCL>0) and (HeaderCL<=MaxInt) then
      SetLength(FStreamingContent, HeaderCL);
    end;
  if Size > 0 then
    begin
    if Size > High(SizeInt) - FStreamingContentRead then
      PayloadTooLarge('Payload size exceeds maximum size');
    CL := FStreamingContentRead;
    NewLen := CL + Size;
    if Length(FStreamingContent) < NewLen then
      begin
      if Length(FStreamingContent) > High(SizeInt) div 2 then
        NewCap := High(SizeInt)
      else
        NewCap := Length(FStreamingContent) * 2;
      if NewCap < NewLen then
        NewCap := NewLen;
      if (MaxBodySize>0) and (NewCap > MaxBodySize) and (NewLen <= MaxBodySize) then
        NewCap := MaxBodySize;
      SetLength(FStreamingContent, NewCap);
      end;
    Move(Buf, FStreamingContent[CL], Size);
    FStreamingContentRead := NewLen;
    end;
  if State=cssEnd then
    begin
    SetLength(FStreamingContent, FStreamingContentRead);
    ContentBytes := FStreamingContent;
    FStreamingContent := [];
    end;
end;

procedure TRequest.HandleStreamEncoding(const State: TContentStreamingState; const Buf; const Size: Integer);
begin
  if Assigned(FOnStreamEncodingEvent) then
    FOnStreamEncodingEvent(Self, State, Buf, Size);
end;

{ THTTPServerEvent }

function THTTPServerEvent.ToString: AnsiString;

  procedure AddToResult(const aName : string; aValue : string; aForce : boolean = false);
  begin
    if (aValue='') and not aForce then exit;
    if Pos(#10,aValue)<>0 then
      raise EInOutArgumentException.Create('Cannot send strings with embedded newline');
    if Result<>'' then
      Result:=Result+#10;
    Result:=Result+aName+': '+aValue;
  end;

var
  lData : string;
begin
  Result:='';
  AddToResult('id',ID);
  AddToResult('event',Event);
  for lData in Data do
    AddToResult('data',lData,True);
  if Retry<>0 then
    AddToResult('retry',IntToStr(Retry));
  AddToResult('',Comment);
  Result:=Result+#10#10;
end;

{ ---------------------------------------------------------------------
  TUploadedFiles
  ---------------------------------------------------------------------}

function TUploadedFiles.GetFile(Index : Integer): TUploadedFile;
begin
  Result:=TUPloadedFile(Items[Index]);
end;

procedure TUploadedFiles.SetFile(Index : Integer; const AValue: TUploadedFile);
begin
  Items[Index]:=AValue;
end;

function TUploadedFiles.GetTempUploadFileName(const AName, AFileName: String;
  ASize: Int64): String;
begin
  If Assigned(FRequest) then
    Result:=FRequest.GetTempUploadFileName(AName,AFileName,ASize)
  else
    Result:=RandomTempFileName(GetTempDir,'CGI');
end;

function TUploadedFiles.IndexOfFile(const AName: String): Integer;

begin
  Result:=Count-1;
  While (Result>=0) and (CompareText(Files[Result].FieldName,AName)<>0) do
    Dec(Result);
end;

function TUploadedFiles.FileByName(const AName: String): TUploadedFile;


begin
  Result:=FindFile(AName);
  If (Result=Nil) then
    Raise HTTPError.CreateFmt(SErrNoSuchUploadedFile,[AName]);
end;

Function TUploadedFiles.FindFile(const AName: String): TUploadedFile;

Var
  I : Integer;

begin
  I:=IndexOfFile(AName);
  If (I=-1) then
    Result:=Nil
  else
    Result:=Files[I];
end;

Procedure TUPloadedFiles.DeleteTempUploadedFiles;

var
  i: Integer;

begin
  //delete all temporary uploaded files created for this request if there are any
  for i := Count-1 downto 0 do
    Files[i].DeleteTempUploadedFile;
end;

Function TUploadedFiles.First: TUploadedFile;
begin
  If Count = 0 then
    Result := Nil
  else
    Result := Files[0];
end;

Function TUploadedFiles.Last: TUploadedFile;
begin
  If Count = 0 then
    Result := nil
  else
    Result := Files[Count - 1];
end;


{ ---------------------------------------------------------------------
  TUploadedFile
  ---------------------------------------------------------------------}

procedure TUploadedFile.DeleteTempUploadedFile;

begin
  if (FStream is TFileStream) then
    FreeStream;
  if (LocalFileName<>'') and FileExists(LocalFileName) then
    DeleteFile(LocalFileName);
end;


function TUploadedFile.GetStream: TStream;

begin
  If (FStream=Nil) then
    begin
    If (FLocalFileName='') then
      Raise HTTPError.Create(SErrInternalUploadedFileError);
    FStream:=TFileStream.Create(FLocalFileName,fmOpenRead or fmShareDenyWrite);
    end;
  Result:=FStream;
end;

Procedure TUploadedFile.FreeStream;

begin
  FreeAndNil(FStream);
end;

destructor TUploadedFile.Destroy;
begin
  FreeStream;
  Inherited;
end;

{ ---------------------------------------------------------------------
  TResponse
  ---------------------------------------------------------------------}

constructor TResponse.Create(ARequest : TRequest);
begin
  inherited Create;
  FRequest:=ARequest;
  SetStatus(200);
  ContentType:='text/html';
  FContents:=TStringList.Create;
  TStringList(FContents).OnChange:=@ContentsChanged;
  FCookies:=TCookies.Create(TCookie);
  FCustomHeaders:=TStringList.Create; // Destroyed in parent
end;

destructor TResponse.destroy;
begin
  if FreeContentStream then
    FreeAndNil(FContentStream);
  FreeAndNil(FCookies);
  FreeAndNil(FContents);
  inherited destroy;
end;


procedure TResponse.SendContent;
begin
  if ContentSent then
    Raise HTTPError.Create(SErrContentAlreadySent);
  if Not HeadersSent then
    SendHeaders;
  DoSendContent;
  FContentSent:=True;
end;

procedure TResponse.SendHeaders;

Var
  FHeaders  : TStringList;

begin
  if HeadersSent then
    Raise HTTPError.Create(SErrHeadersAlreadySent);
  FHeaders:=TStringList.Create;
  CollectHeaders(FHeaders);
  With Fheaders do
  If (Count>0) and (Strings[Count-1]<>'') then
    Add('');
  Try
    DoSendHeaders(FHeaders);
    FHeadersSent:=True;
  Finally
    FHeaders.Free;
  end;
end;

procedure TResponse.SendResponse;
begin
  SendContent;
end;

procedure TResponse.StartServerEvents;
begin
  Raise ENotSupportedException.Create(SErrServerEventsNotSupported);
end;

procedure TResponse.SendServerEvent(const aEvent: THTTPServerEvent);
begin
  Raise ENotSupportedException.Create(SErrServerEventsNotSupported);
end;

procedure TResponse.EndServerEvents;
begin
  Raise ENotSupportedException.Create(SErrServerEventsNotSupported);
end;


procedure TResponse.SendRedirect(const TargetURL: String);
begin
  Location := CleanHeader(TargetURL);
  if FHttpVersion = '1.1' then
    begin
    Code := 307;// HTTP/1.1 307 HTTP_TEMPORARY_REDIRECT -> 'Temporary Redirect'
    CodeText := 'Temporary Redirect';
    end
  else
    begin
    Code := 302;// HTTP/1.0 302 HTTP_MOVED_TEMPORARILY -> 'Found'
    CodeText := 'Moved Temporarily';
    end;
end;

function TResponse.ToString: RTLstring;
begin
  if assigned(Request) then
    Result:=Request.ToString
  else
    Result:='Unknown request';
  Result:=Result+': '+IntToStr(Code)+' '+CodeText;
end;

procedure TResponse.SetStatus(aStatus: Cardinal; aSend: Boolean = False);
begin
  Code:=aStatus;
  CodeText:=GetHTTPStatusText(aStatus);
  if aSend then
    SendContent;
end;

procedure TResponse.SetFirstHeaderLine(const line: String);
var
  i: Integer;
  s: String;
begin
  i := Pos('/', line);
  s := Copy(line, i + 1, Length(line));
  i := Pos(' ', s);
  FHttpVersion := Copy(s, 1, i - 1);
  s := Copy(s, i + 1, Length(s));
  i := Pos(' ', s);
  if i > 0 then begin
    FCodeText := Copy(s, i + 1, Length(s));
    s := Copy(s, 1, i - 1);
  end;
  FCode := StrToInt(s);
end;

procedure TResponse.SetContents(AValue: TStrings);
begin
  if Assigned(FContentStream) then
    if FreeContentStream then
      FreeAndNil(FContentStream)
    else
      FContentStream:=Nil;
  FContents.Assign(AValue);
end;

function TResponse.GetContent: RawByteString;
begin
  Result:=Contents.Text;
end;

procedure TResponse.SetContent(const AValue: RawByteString);
begin
  if Assigned(FContentStream) then
    if FreeContentStream then
      FreeAndNil(FContentStream)
    else
      FContentStream:=Nil;
  FContents.Text:=AValue;
end;

procedure TResponse.SetContentStream(const AValue: TStream);
begin
  If (FContentStream<>AValue) then
    begin
    if (FContentStream<>Nil) and FreeContentStream then
      FreeAndNil(FContentStream);
    FContentStream:=AValue;
    If (FContentStream<>Nil) then
      ContentLength:=FContentStream.Size
    else
      ContentLength:=0;
    end;
end;

function TResponse.GetFirstHeaderLine: String;
begin
  Result := Format('HTTP/%s %d %s', [HttpVersion, Code, CodeText]);
end;

procedure TResponse.ContentsChanged(Sender: TObject);

Var
  I,L,LE : Integer;

begin
  L:=0;
  LE:=Length(LineEnding);
  For I:=0 to FContents.Count-1 do
    L:=L+Length(FContents[i])+LE;
  ContentLength:=L;
end;

// Check that aName is a non-empty RFC 9110 token.
function IsValidHeaderName(const aName: String): Boolean;

var
  C : Char;

begin
  Result:=aName<>'';
  for C in aName do
    if not (C in ['!','#','$','%','&','''','*','+','-','.','^','_','`','|','~','0'..'9','A'..'Z','a'..'z']) then
      Exit(False);
end;


procedure TResponse.CollectHeaders(Headers: TStrings);

Var
  I : Integer;
  H : THeader;
  N,V : String;

begin
  Headers.add(Format('Status: %d %s',[Code,CleanHeader(CodeText)]));
{$ifdef cgidebug}
  SendMethodEnter('Collectheaders');
  If Not Assigned(FCookies) then
    SendDebug('No cookies')
  else
    SendInteger('Nr of cookies',FCookies.Count);
{$endif}
  For I:=0 to FCookies.Count-1 do
    Headers.Add(HeaderSetCookie+': '+FCookies[i].AsString);
  For H in THeader do
    if (hdResponse in HTTPHeaderDirections[H]) and HeaderIsSet(H) then
      Headers.Add(HTTPHeaderNames[H]+': '+CleanHeader(GetHeader(H)));
  if Assigned(FCustomHeaders) then
    For I:=0 to FCustomHeaders.Count - 1 do
      begin
      FCustomHeaders.GetNameValue(I,N,V);
      if (V<>'') and IsValidHeaderName(N) then
        Headers.Add(N+': '+CleanHeader(V));
      end;
  Headers.Add('');
{$ifdef cgidebug} SendMethodExit('Collectheaders');{$endif}
end;

procedure TResponse.CheckServerEvents;
const
  CT =  'text/event-stream';
begin
  if (Contents.Count>0) or Assigned(ContentStream) then
    raise EHTTP.Create(SErrCannotStartServerEventsHaveContents);
  if Code<>200 then
    begin
    if HeadersSent then
      Raise EHTTP.Create(SErrCannotStartServerEventsWrongStatus);
    Code:=200;
    CodeText:='OK';
    end;
  if (ContentType<>CT) then
    begin
    if HeadersSent then
      Raise EHTTP.Create(SErrCannotStartServerEventsWrongContentType);
    ContentType:=CT;
    end;
  if (ContentLength<>0) then
    begin
    if HeadersSent then
      Raise EHTTP.Create(SErrCannotStartServerEventsWrongContentLength);
    ContentLength:=0;
    end;
  if (Connection<>'') and (Connection<>'close') then
    begin
    if HeadersSent then
      Raise EHTTP.Create(SErrCannotStartServerEventsWrongConnection);
    Connection:='close';
    end;
  if not HeadersSent then
    SendHeaders;
  FEventsStarted:=True;
end;


{ ---------------------------------------------------------------------
  TCookie
  ---------------------------------------------------------------------}

procedure TCookie.SetDomain(AValue: string);
begin
  if FDomain=AValue then Exit;
  CheckValue('Domain',aValue);
  FDomain:=AValue;
end;

procedure TCookie.SetName(AValue: string);
begin
  if FName=AValue then Exit;
  CheckValue('Name',aValue);
  FName:=AValue;
end;

procedure TCookie.SetPath(AValue: string);
begin
  if FPath=AValue then Exit;
  CheckValue('Path',aValue);
  FPath:=AValue;
end;

procedure TCookie.SetValue(AValue: string);
begin
  if FValue=AValue then Exit;
  FValue:=AValue;
end;

class procedure TCookie.CheckValue(const aProperty,aValue: String);

var
  i : Integer;
begin
  for I:=1 to Length(aValue) do
    if aValue[i] in [#10,#13,';'] then
      Raise EHTTP.CreateFmt('Invalid character in cookie %s at pos %d: %s',[aProperty,i,aValue[i]]);
end;

function TCookie.GetAsString: string;

  Procedure AddToResult(const S : String);

  begin
    Result:=Result+';'+S;
  end;

Const
  SSameSiteValues : Array[TSameSite] of string
                  = ('','None','Strict','Lax');

Var
  Y,M,D : Word;

begin
{$ifdef cgidebug}SendMethodEnter('TCookie.GetAsString');{$endif}
  try
    Result:=Format('%s=%s',[HTTPEncode(FName),HTTPEncode(FValue)]);
    if (Length(FDomain)>0) then
      AddToResult(Format(SCookieDomain,[FDomain]));
    if (Length(FPath)>0) then
      AddToResult(Format(SCookiePath,[FPath]));
    if (FExpires>-1) then
      begin
      DecodeDate(Expires,Y,M,D);
      AddToResult(Format(FormatDateTime(SCookieExpire,Expires),
                         [HTTPDays[DayOfWeek(Expires)],HTTPMonths[M]]));
      end;
    if FHttpOnly then
      AddToResult(SCookieHttpOnly);
    if FSecure then
      AddToResult(SCookieSecure);
    if FSameSite<>ssEmpty then
      AddToResult(SCookieSameSite+'='+SSameSiteValues[FSameSite]);
  except
{$ifdef cgidebug}
    On E : Exception do
      SendDebug('Exception in cookie AsString: '+E.Message)
{$endif}
  end;
{$ifdef cgidebug}SendMethodExit('TCookie.GetAsString');{$endif}
end;

constructor TCookie.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FExpires:=-1;
end;

procedure TCookie.Assign(Source: TPersistent);
begin
  if Source is TCookie then
    with TCookie(Source) do
      begin
      Self.FName:=Name;
      Self.FValue:=Value;
      Self.FDomain:=Domain;
      Self.FPath:=Path;
      Self.FExpires:=Expires;
      Self.FHttpOnly:=HttpOnly;
      Self.FSecure:=Secure;
      Self.FPartitioned:=Partitioned;
      Self.FMaxAge:=MaxAge;
      Self.FSameSite:=SameSite;
      end
  else
    inherited Assign(Source);
end;

procedure TCookie.Expire;
begin
  FExpires := EncodeDate(1970, 1, 1);
end;

{ ---------------------------------------------------------------------
  TCookies
  ---------------------------------------------------------------------}

function TCookies.GetCookie(Index: Integer): TCookie;
begin
{$ifdef cgidebug}SendMethodExit('TCookies.GetCookie');{$endif}
  Result:=TCookie(inherited Items[Index]);
{$ifdef cgidebug}SendMethodExit('TCookies.GetCookie');{$endif}
end;

procedure TCookies.SetCookie(Index: Integer; Value: TCookie);
begin
  Items[Index]:=Value
end;

function TCookies.Add: TCookie;
begin
  Result:=TCookie(Inherited Add);
end;

function TCookies.AddFromString(S: String): TCookie;
var
  P, Q: Integer;
  CookieLine, AttributeLine, AttributeName, AttributeValue: String;
begin
  Result := Add;

  // Remove 'Set-Cookie:'
  P := Pos(':',S);
  System.Delete(S, 1, P);

  // Get cookie name by getting either the position of attribute start/separator (;) or the end of string
  P := Pos(';',S);
  if P = 0 then
    P := Length(S) + 1;
  CookieLine := Trim(Copy(S, 1, P - 1));
  System.Delete(S, 1, P);

  // Split the cookie name and value
  Q := Pos('=', CookieLine);
  if Q = 0 then
    Q := Length(CookieLine) + 1;
  Result.Name := Trim(Copy(CookieLine, 1, Q - 1));
  if Q > 0 then
    Result.Value := Trim(Copy(CookieLine, Q + 1, Length(CookieLine) - Q));

  // Get cookie attributes, if any
  while P > 0 do begin
    Q := Pos(';',S);
    if Q = 0 then begin
      P := 0;
      Q := Length(S) + 1;
    end;
    AttributeLine := Trim(Copy(S, 1, Q - 1));
    System.Delete(S, 1, Q);

    // Split the attribute name and value, assign to each corresponding field
    Q := Pos('=', AttributeLine);
    if Q = 0 then
      Q := Length(AttributeLine) + 1;
    AttributeName := LowerCase(Trim(Copy(AttributeLine, 1, Q - 1)));
    AttributeValue := '';
    if Q > 0 then
      AttributeValue := Trim(Copy(AttributeLine, Q + 1, Length(AttributeLine) - Q));

    case AttributeName of
      'domain'  : Result.Domain   := AttributeValue;
      'path'    : Result.Path     := AttributeValue;
      'expires' : Result.Expires  := ParseHTTPDateTime(AttributeValue);
      // These have no value, their presence is enough
      'partitioned' : Result.Partitioned := True;
      'secure'  : Result.Secure   := True;
      'httponly': Result.HttpOnly := True; // no value
      'samesite': case LowerCase(AttributeValue) of
        ''      : Result.SameSite := ssEmpty;
        'none'  : Result.SameSite := ssNone;
        'strict': Result.SameSite := ssStrict;
        'lax'   : Result.SameSite := ssLax;
      end;
    end;
  end;
end;

function TCookies.CookieByName(const AName: String): TCookie;
begin
  Result:=FindCookie(AName);
  If (Result=Nil) then
    Raise HTTPError.CreateFmt(SErrUnknownCookie,[AName]);
end;

function TCookies.FindCookie(const AName: String): TCookie;
Var
  I : Integer;

begin
  I:=IndexOfCookie(AName);
  If (I=-1) then
    Result:=Nil
  else
    Result:=GetCookie(I);
end;

function TCookies.IndexOfCookie(const AName: String): Integer;

begin
  Result:=Count-1;
  While (Result>=0) and (CompareText(GetCookie(Result).Name,AName)<>0) do
    Dec(Result);
end;

{ ---------------------------------------------------------------------
  TCustomSession
  ---------------------------------------------------------------------}

procedure TCustomSession.SetSessionState(aValue: TSessionStates);

begin
  if FStates=aValue then exit;
  If Assigned(OnSessionStateChange) then
    OnSessionStateChange(Self);
  FStates:=AValue;
end;

procedure TCustomSession.AddToSessionState(aValue: TSessionState);

Var
  S: TSessionStates;

begin
  S:=SessionState;
  Include(S,AValue);
  SetSessionState(S);
end;

procedure TCustomSession.RemoveFromSessionState(aValue: TSessionState);
Var
  S: TSessionStates;

begin
  S:=SessionState;
  Exclude(S,AValue);
  SetSessionState(S);
end;

procedure TCustomSession.SetSessionCookie(const AValue: String);
begin
  FSessionCookie:=AValue;
end;

procedure TCustomSession.SetSessionCookiePath(const AValue: String);
begin
  FSessionCookiePath:=AValue;
end;

function TCustomSession.IsValidSessionID(const S: String): Boolean;
var
  C: Char;
begin
  Result := (Length(S) = 36);
  if Result then
    for C in S do
      if not (C in ['0'..'9','a'..'f','A'..'F','-']) then
        Exit(False);
end;

function TCustomSession.GetSessionID: String;

Var
  G : TGUID;

begin
  CreateGUID(G);
  Result:=GuiDToString(G);
  Result:=Copy(Result,2,36);
end;

constructor TCustomSession.Create(AOwner: TComponent);
begin
  FTimeOut:=DefaultTimeOut;
  inherited Create(AOwner);
  FStates:=[];
  SameSitePolicy:=ssLax;
end;

procedure TCustomSession.InitResponse(AResponse: TResponse);
begin
  // do nothing
end;

procedure TCustomSession.RegenerateSessionID(aResponse: TResponse);
var
  S : String;
begin
  S:=GetSessionID;
  UpdateResponse(aResponse);
end;

procedure TCustomSession.InitSession(ARequest: TRequest; OnNewSession,
  OnExpired: TNotifyEvent);
begin
  // Do nothing
end;

initialization
  MimeItemClass:=THTTPStreamingMimeItem;
  TRequest.MaxBodySize:=DefaultMaxBodySize;
  TUploadedFiles.MaxUploadFiles:=DefaultMaxUploadFiles;
  TUploadedFiles.MaxUploadFileSize:=DefaultMaxUploadFileSize;
  TMimeItems.MaxParts:=DefaultMaxMimeParts;
end.
