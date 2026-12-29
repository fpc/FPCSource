{
    $Id: header,v 1.1 2000/07/13 06:33:45 michael Exp $
    This file is part of the Free Component Library (Fcl)
    Copyright (c) 2011- by the Free Pascal development team

    Simple HTTP server component.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit FpHTTPServer;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Net.Sockets, System.Net.Sslbase, System.Net.Sslsockets, System.Net.FPSockets, System.Net.Ssockets, System.Net.Resolve, FpWeb.Http.Defs, FpWeb.Http.Protocol,
  Fcl.ThreadPool;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, sockets, sslbase, sslsockets, fpsockets, ssockets,  resolve, httpdefs, httpprotocol,
  fpthreadpool;
{$ENDIF FPC_DOTTEDUNITS}

Const
  ReadBufLen = 4096;
  DefaultMaxHeaderLineLength = 8*ReadBufLen;
  DefaultMaxHeaderCount = 256;
  DefaultMaxLiveConnectionCount = 128;
  DefaultKeepConnectionIdleTimeout = 50; // Ms
  DefaultRequestReadTimeout = 30000; // Ms. Per-read timeout while reading a request. 0 disables.
  DefaultRequestHeaderTimeout = 30000; // Ms. Time from the first byte of a request to the end of its headers. 0 disables.
  DefaultRequestBodyMinRate = 0; // Bytes per second a request body must arrive at. 0 disables.
  DefaultPolledAcceptIdleTimeout = 100; // Ms. Poll interval used for tmPolled when no AcceptIdleTimeout is set.

Type
  TFPHTTPConnection = Class;
  TFPHTTPRequestContentStream = Class;
  TFPHTTPConnectionThread = Class;
  TFPCustomHttpServer = Class;
  TRequestErrorHandler = Procedure (Sender : TObject; E : Exception) of object;
  TGetSocketHandlerEvent = Procedure (Sender : TObject; Const UseSSL : Boolean; Out AHandler : TSocketHandler) of object;
  TSocketHandlerCreatedEvent = Procedure (Sender : TObject; AHandler : TSocketHandler) of object;

  { TFPHTTPConnectionRequest }

  TFPHTTPConnectionRequest = Class(TRequest)
  private
    FConnection: TFPHTTPConnection;
    FContentStream: TFPHTTPRequestContentStream;
  protected
    Procedure InitRequestVars; override;
  public
    Destructor Destroy; override;
    // Read-only stream over the request body when OnRequestContentStream asked for one; Nil otherwise.
    Property ContentStream : TFPHTTPRequestContentStream Read FContentStream;
  published
    Property Connection : TFPHTTPConnection Read FConnection;
  end;

  { TFPHTTPConnectionResponse }

  TFPHTTPConnectionResponse = Class(TResponse)
  private
    FConnection: TFPHTTPConnection;
  Protected
    Procedure DoSendHeaders(Headers : TStrings); override;
    Procedure DoSendContent; override;
    Property Connection : TFPHTTPConnection Read FConnection;
  Public
    procedure StartServerEvents; override;
    Procedure SendServerEvent(const aEvent : THTTPServerEvent); override;
    Procedure EndServerEvents; override;
  end;


  { TFPHTTPConnection }

  TFPHTTPConnection = Class(TObject)
  private
    Class var _ConnectionCount : {$IFDEF CPU64}QWord{$ELSE}Cardinal{$ENDIF};
    procedure ParseStartLine(Request: TFPHTTPConnectionRequest;
      AStartLine: String);
  private
    FBusy: LongInt;
    FConnectionID: String;
    FEmptyDetected: Boolean;
    FLastRequestTime: QWord;
    FIsUpgraded: Boolean;
    FOnRequestError: TRequestErrorHandler;
    FOnUnexpectedError: TRequestErrorHandler;
    FServer: TFPCustomHTTPServer;
    FSocket: TSocketStream;
    FIsSocketSetup : Boolean;
    FBuffer : Ansistring;
    FKeepAlive : Boolean;
    FRequestDataReceived : Boolean; // True once a byte of the current request has been read.
    FResponseStarted : Boolean; // True once response headers of the current request were written.
    FRequestDeadline : QWord; // Tick count by which the current part of the request must be read; 0: none.
    // The time a single read may wait: RequestReadTimeout, at most the time left until FRequestDeadline; 0: no limit
    function ReadWaitTime: Integer;
    // Raises the time-out for a read that got no data within ReadWaitTime
    procedure RaiseReadTimeout;
    function GetKeepConnections: Boolean;
    function GetKeepConnectionTimeout: Integer;
    function GetKeepConnectionIdleTimeout: Integer;
    procedure InterPretHeader(ARequest: TFPHTTPConnectionRequest; const AHeader: String);
    function ReadString: String;
    Function GetLookupHostNames : Boolean;
  Protected
    // Allocate the ID for this connection.
    Procedure AllocateConnectionID;
    // Read the request content
    procedure ReadRequestContent(ARequest: TFPHTTPConnectionRequest); virtual;
    // Read exactly aCount body bytes into aBytes at aOffset; aStart is the tick count the body started at
    procedure ReadBodyBytes(var aBytes: TBytes; aOffset, aCount: SizeInt; aStart: QWord);
    // Read 1 to aCount body bytes into aBuffer, waiting for data under the read time-outs and the minimum body rate.
    //   aStart is the tick count the body started at, aDone the number of body bytes read before.
    //   Raises a 400 EHTTPServer when the peer closes the connection first.
    function ReadBodyData(var aBuffer; aCount: SizeInt; aStart: QWord; aDone: Int64): SizeInt;
    // Decode a chunked request body, discard trailer fields, and set Content-Length to the decoded size
    procedure ReadChunkedContent(ARequest: TFPHTTPConnectionRequest); virtual;
    // Check that the request body length is unambiguous.
    //   Transfer-Encoding: only "chunked" on HTTP/1.1 without Content-Length is accepted;
    //   other codings before chunked raise 501, any other combination raises 400.
    procedure CheckRequestFraming(ARequest: TFPHTTPConnectionRequest); virtual;
    // Allow descendents to handle unknown headers
    procedure UnknownHeader({%H-}ARequest: TFPHTTPConnectionRequest; const {%H-}AHeader: String); virtual;
    // Handle request error, calls OnRequestError
    procedure HandleRequestError(E : Exception); virtual;
    // Send a minimal response with the status of an EHTTP request error (4xx/5xx), then close the write side.
    //   Nothing is sent when response headers were already written or the connection was upgraded.
    procedure SendErrorResponse(E : Exception); virtual;
    // Handle unexpected error, calls OnUnexpectedError
    procedure HandleUnexpectedError(E : Exception); virtual;
    // Setup socket
    Procedure SetupSocket; virtual;
    // Mark connection as busy with request
    Procedure SetBusy;
    // Marks the connection busy; False when it already was
    Function TryClaim : Boolean;
    // Marks the connection as no longer busy
    Procedure ReleaseClaim;
    function GetBusy: Boolean;
    // Actually handle request
    procedure DoHandleRequest; virtual;
    // Called when KeepConnection is idle.
    procedure DoKeepConnectionIdle; virtual;
    // Read request headers
    Function ReadRequestHeaders : TFPHTTPConnectionRequest;
    // Check if we have keep-alive and no errors occurred
    Function AllowNewRequest : Boolean;
    // True when a request is waiting: bytes read past the last request (pipelining), or data on the socket within aTimeout ms
    Function DataPending(aTimeout : Integer) : Boolean;
    // Check if there is a new request pending, i.e. there is data.
    Function RequestPending : Boolean;
    // True if we're handling a request. Needed to be able to schedule properly.
    Property Busy : Boolean Read GetBusy;
    // If empty detected, we should not proceed
    Property EmptyDetected : Boolean Read FEmptyDetected;
    // The server supports HTTP 1.1 connection: keep-alive
    Property KeepConnections : Boolean read GetKeepConnections;
    // Idle time-out for keep-alive: after how many ms should the connection fire the OnKeepConnectionIdle event
    Property KeepConnectionIdleTimeout: Integer read GetKeepConnectionIdleTimeout;
    // Time-out for keep-alive: how many ms should the server keep the connection alive after a request has been handled.
    //   After this timeout the keep-alive connection is forcefully closed.
    Property KeepConnectionTimeout: Integer read GetKeepConnectionTimeout;
  Public
    Type
      TConnectionIDAllocator = Procedure(out aID : String) of object;
    class var IDAllocator : TConnectionIDAllocator;
  Public
    Constructor Create(AServer : TFPCustomHTTPServer; ASocket : TSocketStream);
    Destructor Destroy; override;
    // Handle 1 request: Set up socket if needed, Read request, dispatch, return response.
    Procedure HandleRequest;
    // Unique ID per new connection
    Property ConnectionID : String Read FConnectionID;
    // The socket used by this connection
    Property Socket : TSocketStream Read FSocket;
    // The server that created this connection
    Property Server : TFPCustomHTTPServer Read FServer;
    // Handler to call when an error occurs.
    Property OnRequestError : TRequestErrorHandler Read FOnRequestError Write FOnRequestError;
    // Called when an unexpected error occurs outside the request.
    Property OnUnexpectedError : TRequestErrorHandler Read FOnUnexpectedError Write FOnUnexpectedError;
    // Look up host names to map IP -> hostname ?
    Property LookupHostNames : Boolean Read GetLookupHostNames;
    // is the current connection set up for KeepAlive?
    Property KeepAlive: Boolean read FKeepAlive;
    // Is the current connection upgraded ?
    Property IsUpgraded : Boolean Read FIsUpgraded;
    { Bytes already read from the socket past the consumed request lines (the residual FBuffer).
      Used by the HTTP/2 prior-knowledge takeover/hand-off.}
    Function ResidualBytes : TBytes;
    // ALPN-negotiated application protocol from the TLS handshake. used by the HTTP/2 TLS ingress takeover/handoff.
    Function NegotiatedProtocol : String;
  end;

  { TFPHTTPRequestContentStream }

  // Read-only stream over the body of a request on its connection, with Content-Length or chunked framing.
  //   The request's read time-outs and RequestBodyMinRate apply; MaxBodySize does not.
  TFPHTTPRequestContentStream = Class(TStream)
  private
    FConnection: TFPHTTPConnection;
    FChunked: Boolean;
    FChunkEndPending: Boolean;
    FRemaining: Int64;
    FPosition: Int64;
    FLength: Int64;
    FEOF: Boolean;
    FStart: QWord;
    procedure NextChunk;
    procedure Finish;
  protected
    function GetSize: Int64; override;
  public
    Constructor Create(aConnection: TFPHTTPConnection; aRequest: TFPHTTPConnectionRequest);
    // Read at most Count body bytes; 0 once the whole body was read.
    function Read(var Buffer; Count: Longint): Longint; override;
    // Raises EStreamError: the stream is read-only.
    function Write(const Buffer; Count: Longint): Longint; override;
    // Returns the position; any other seek raises EStreamError.
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
    // Read and drop the rest of the body.
    procedure Discard;
    // True once the whole body was read.
    property EOF: Boolean read FEOF;
  end;

  { TFPHTTPConnectionThread }
  TFPHTTPConnectionThread = Class(TThread)
  private
    FConnection: TFPHTTPConnection;
    FOnDone : TNotifyEvent;
  Public
    Constructor CreateConnection(AConnection : TFPHTTPConnection; aOnConnectionDone : TNotifyEvent); virtual;
    Procedure Execute; override;
    Property Connection : TFPHTTPConnection Read FConnection;
  end;

  { TFPHttpServer }
  THTTPServerRequestHandler = Procedure (Sender: TObject;
      Var ARequest: TFPHTTPConnectionRequest;
      Var AResponse : TFPHTTPConnectionResponse) of object;
  // Set aStreamed to have the body of aRequest read through aRequest.ContentStream instead of into memory.
  TRequestContentStreamEvent = Procedure (Sender: TObject; aRequest: TFPHTTPConnectionRequest; var aStreamed: Boolean) of object;

  { TFPCustomHttpServer }
  { Connection handling model. 
    
    tmNone and tmPolled are both single-threaded and differ only in I/O: 
    
    tmNone handles one connection at a time and blocks the accept loop while reading it; 
    
    tmPolled keeps a list of connections and only handles a connection 
    once data is actually waiting (non-blocking readiness check), 
    so idle/preconnect sockets never block the accept loop. 
    
    tmThread and tmThreadPool handle connections concurrently on separate threads. 
  }
  TThreadMode = (tmNone,tmPolled,tmThread,tmThreadPool);

  { TFPHTTPServerConnectionHandler }

  TFPHTTPServerConnectionHandler = Class(TObject)
  Private
    FServer : TFPCustomHttpServer;
  Protected
    Procedure RemoveConnection(aConnection :TFPHTTPConnection); virtual; abstract;
  Public
    Constructor Create(aServer : TFPCustomHttpServer); virtual;
    Destructor Destroy; override;
    Procedure CloseSockets; virtual; abstract;
    // Frees the connections that no thread handles any more, called by the server's destructor after CloseSockets
    Procedure DropIdleConnections; virtual;
    Procedure CheckRequests; virtual; abstract;
    Function WaitForRequests(MaxAttempts : Integer = 10) : Boolean; virtual;
    Function GetActiveConnectionCount : Integer; virtual; abstract;
    Procedure HandleConnection(aConnection : TFPHTTPConnection); virtual; abstract;
    Property Server : TFPCustomHttpServer Read FServer;
  end;

  TConnectionList = Class(TThreadList)
  end;

  { TFPHTTPServerConnectionListHandler }

  TFPHTTPServerConnectionListHandler = Class(TFPHTTPServerConnectionHandler)
  Private
    FList: TConnectionList;
  Protected
    Type
      TConnectionIterator = Procedure (aConnection :TFPHTTPConnection; var aContinue : boolean) of object;
    Function CreateList : TConnectionList;
    Procedure CloseConnectionSocket(aConnection :TFPHTTPConnection; var {%H-}aContinue : boolean);
    Procedure Foreach(aIterator : TConnectionIterator);
    Procedure RemoveConnection(aConnection :TFPHTTPConnection); override;
    // Waits up to aTimeoutMS until the server's accept loop has ended
    Procedure WaitForAcceptLoop(aTimeoutMS : Integer);
    // Removes and frees the connections that are not busy
    Procedure FreeIdleConnections;
  Public
    Constructor Create(aServer : TFPCustomHTTPServer); override;
    Destructor Destroy; override;
    Procedure HandleConnection(aConnection : TFPHTTPConnection); override;
    Procedure CloseSockets; override;
    Function GetActiveConnectionCount : Integer; override;
    Property List : TConnectionList Read FList;
  end;


  { TFPSimpleConnectionHandler }

  TFPSimpleConnectionHandler = Class(TFPHTTPServerConnectionHandler)
    FConnection : TFPHTTPConnection;
  Protected
    Procedure RemoveConnection(aConnection :TFPHTTPConnection); override;
  Public
    procedure CheckRequests; override;
    Procedure HandleConnection(aConnection : TFPHTTPConnection); override;
    Function GetActiveConnectionCount : Integer; override;
    Procedure CloseSockets; override;
    Property Connection : TFPHTTPConnection Read FConnection;
  end;

  { TFPThreadedConnectionHandler }

  TFPThreadedConnectionHandler = Class(TFPHTTPServerConnectionListHandler)
  private
    procedure ConnectionDone(Sender: TObject);
  Public
    procedure CheckRequests; override;
    Procedure HandleConnection(aConnection : TFPHTTPConnection); override;
  end;

  { TFPPolledConnectionHandler }

  {
    Single-threaded handler that services connections only when they have data waiting. 
    New connections are kept in the list and handled (synchronously) on
    the accept-idle tick or as soon as data is available, so a silent/preconnect
    socket never blocks the accept loop the way tmNone does. 
  }
    
  TFPPolledConnectionHandler = Class(TFPHTTPServerConnectionListHandler)
  Protected
    // Handle aConnection if it has a request pending, else leave it for the next poll.
    procedure CheckConnection(aConnection: TFPHTTPConnection); virtual;
  Public
    procedure CheckRequests; override;
    Procedure HandleConnection(aConnection : TFPHTTPConnection); override;
    // Frees the remaining connections once the accept loop has ended
    Procedure DropIdleConnections; override;
  end;

  { TFPPooledConnectionHandler }

  TFPPooledConnectionHandler = Class(TFPHTTPServerConnectionListHandler)
  Private
    FPool : TFPCustomSimpleThreadPool;
  Protected
    Type

       { THandleRequestTask }

       THandleRequestTask = Class(TThreadPoolTask)
       private
         FConnection: TFPHTTPConnection;
         FOnDone: TNotifyEvent;
       Protected
         procedure DoExecute; override;
         // Releases the claim on the connection of a task that never runs
         procedure DoCancel; override;
       Public
         Constructor Create(aConnection : TFPHTTPConnection; aOnConnectionDone : TNotifyEvent);
         Property Connection : TFPHTTPConnection Read FConnection;
         Property OnDone : TNotifyEvent Read FOnDone;
       end;
    procedure ConnectionDone(Sender: TObject); virtual;
    procedure ScheduleRequest(aConnection: TFPHTTPConnection); virtual;
    procedure CheckRequest(aConnection: TFPHTTPConnection; var {%H-}aContinue: Boolean); virtual;
  Public
    Procedure CloseSockets; override;
    // Frees the remaining connections once the accept loop and the pool threads have ended
    Procedure DropIdleConnections; override;
    procedure CheckRequests; override;
    Constructor Create(aServer : TFPCustomHttpServer); override;
    Destructor Destroy; override;
    Procedure HandleConnection(aConnection : TFPHTTPConnection); override;
    function CreatePool : TFPCustomSimpleThreadPool;
    Property Pool : TFPCustomSimpleThreadPool Read FPool;
  end;

  // List of server connection handlers TFPHTTPServerConnectionHandler


  THandlesUpgradeEvent = procedure(aRequest : TFPHTTPConnectionRequest; var aHandlesUpgrade : Boolean) of object;
  TUpgradeConnectionEvent = procedure(aConnection : TFPHTTPConnection; aRequest : TFPHTTPConnectionRequest) of object;

  { TUpgradeHandlerItem }

  TUpgradeHandlerItem = Class(TCollectionItem)
  private
    FName: String;
    FOnHandlesUpgrade: THandlesUpgradeEvent;
    FOnUpgrade: TUpgradeConnectionEvent;
  Public
    Property Name : String Read FName Write FName;
    Property OnHandleUpgrade : THandlesUpgradeEvent Read FOnHandlesUpgrade Write FOnHandlesUpgrade;
    Property OnUpgrade : TUpgradeConnectionEvent Read FOnUpgrade Write FOnUpgrade;
  end;

  { TUpgradeHandlerList }

  TUpgradeHandlerList = Class(TCollection)
  private
    function GetHandlerItem(aIndex : Integer): TUpgradeHandlerItem;
  Public
    Function IndexOfName(const aName : String) : Integer;
    Function HandlerByName(const aName : String) : TUpgradeHandlerItem;
    Function AddHandler(const aName : String; aOnCheck : THandlesUpgradeEvent; aOnUpgrade : TUpgradeConnectionEvent) : TUpgradeHandlerItem; virtual;
    Property Handler[aIndex :Integer] : TUpgradeHandlerItem Read GetHandlerItem; default;
  end;

  { TConnectionList }

  THTTPLogEvent = Procedure (aSender : TObject; aType: TEventType; Const Msg : String) of object;
  // Events in the lifetime of a request that are logged
  THTTPLogMoment = (hlmStartSocket,hlmCloseSocket,hlmConnect,hlmNoHTTPProtocol, hlmEmptyRequest, hlmRequestStart,hlmHeaders,hlmRequestDone,hlmUpgrade,hlmDisconnect,hlmError);
  THTTPLogMoments = set of THTTPLogMoment;

  TFPCustomHttpServer = Class(TComponent)
  Private
    FAcceptIdleTimeout: Cardinal;
    FAdminMail: string;
    FAdminName: string;
    FAfterSocketHandlerCreated: TSocketHandlerCreatedEvent;
    FCertificateData: TCertificateData;
    FKeepConnections: Boolean;
    FKeepConnectionIdleTimeout: Integer;
    FKeepConnectionTimeout: Integer;
    FLogMoments: THTTPLogMoments;
    FMaxBodySize: SizeInt;
    FMaxHeaderCount: Integer;
    FMaxLineLength: Integer;
    FMaxLiveConnectionCount: Integer;
    FOnAcceptIdle: TNotifyEvent;
    FOnKeepConnectionIdle: TNotifyEvent;
    FOnAllowConnect: TConnectQuery;
    FOnGetSocketHandler: TGetSocketHandlerEvent;
    FOnLog: THTTPLogEvent;
    FOnRequest: THTTPServerRequestHandler;
    FOnRequestError: TRequestErrorHandler;
    FOnRequestContentStream: TRequestContentStreamEvent;
    FOnUnexpectedError: TRequestErrorHandler;
    FAddress: string;
    FPort: Word;
    FQueueSize: Word;
    FRequestReadTimeout: Integer;
    FRequestHeaderTimeout: Integer;
    FRequestBodyMinRate: Integer;
    FSend503OnMaxConnections: Boolean;
    FSendErrorResponses: Boolean;
    FStrictASCIIURL: Boolean;
    FServer : TInetServer;
    FLoadActivate : Boolean;
    FServerBanner: string;
    FLookupHostNames : Boolean;
    FTreadMode: TThreadMode;
    FUseSSL: Boolean;
    FConnectionHandler : TFPHTTPServerConnectionHandler;
    FUpdateHandlers : TUpgradeHandlerList;
    // HTTP/2 prior-knowledge adopt callback (cannot go through FUpdateHandlers). Set via RegisterHTTP2Handler.
    FOnAdoptHTTP2 : TUpgradeConnectionEvent;
    procedure DoCreateClientHandler(Sender: TObject; out AHandler: TSocketHandler);
    procedure DoOnAllowConnect(Sender: TObject; ASocket: TFPSocket; var Allow: Boolean);
    function GetActive: Boolean;
    function GetConnectionCount: Integer;
    function GetHasUpdateHandlers: Boolean;
    function GetHostName: string;
    function GetThreaded: Boolean;
    function GetUpdateHandlers: TUpgradeHandlerList;
    procedure SetAcceptIdleTimeout(AValue: Cardinal);
    procedure SetActive(const AValue: Boolean);
    procedure SetCertificateData(AValue: TCertificateData);
    procedure SetHostName(const AValue: string);
    procedure SetIdle(const AValue: TNotifyEvent);
    procedure SetOnAllowConnect(const AValue: TConnectQuery);
    procedure SetAddress(const AValue: string);
    procedure SetPort(const AValue: Word);
    procedure SetQueueSize(const AValue: Word);
    procedure SetThreaded(const AValue: Boolean);
    procedure SetThreadMode(AValue: TThreadMode);
    procedure SetupSocket;
    procedure SetupConnectionHandler;
  Protected
    // Should given event type be logged ?
    function CanLog(aMoment: THTTPLogMoment): Boolean; inline;
    Procedure DoLog(aType : TEventType; const Msg : String); overload;
    procedure DoLog(aMoment: THTTPLogMoment; const Msg: String); overload;
    Procedure DoLog(aMoment : THTTPLogMoment; const Fmt : String; Const Args : Array of const); overload;
    Function CheckUpgrade(aConnection : TFPHTTPConnection; aRequest : TFPHTTPConnectionRequest) : Boolean;
    // True when an HTTP/2 prior-knowledge adopt callback is registered.
    Function HasHTTP2Handler : Boolean; inline;
    // Detect the prior-knowledge preface (Method=PRI, version 2.0) and, when a
    // handler is registered, fire the adopt callback. Mirrors CheckUpgrade.
    Function CheckHTTP2PriorKnowledge(aConnection : TFPHTTPConnection; aRequest : TFPHTTPConnectionRequest) : Boolean;
    // Similar to CheckHTTP2PriorKnowledge, but triggered by the TLS-ALPN-negotiated
    // protocol rather than a `PRI` start line, and fired BEFORE any HTTP/1.1
    // parse — there is no request to pass.
    Function CheckHTTP2ALPN(aConnection : TFPHTTPConnection) : Boolean;
    // Override this to create Descendent
    Function CreateUpgradeHandlerList : TUpgradeHandlerList; virtual;
    // Override this to create descendent
    function CreateSSLSocketHandler: TSocketHandler; virtual;
    // Override this to create descendent
    Function CreateCertificateData : TCertificateData; virtual;
    // Override this to create descendent
    Function GetSocketHandler(Const UseSSL : Boolean) : TSocketHandler;  virtual;
    // Override these to create descendents of the request/response instead.
    Function CreateRequest : TFPHTTPConnectionRequest; virtual;
    Function CreateResponse(ARequest : TFPHTTPConnectionRequest) : TFPHTTPConnectionResponse; virtual;
    Procedure InitRequest({%H-}ARequest : TFPHTTPConnectionRequest); virtual;
    Procedure InitResponse({%H-}AResponse : TFPHTTPConnectionResponse); virtual;
    // True when the body of aRequest must be read through its ContentStream. Calls OnRequestContentStream.
    Function DoRequestContentStream(aRequest : TFPHTTPConnectionRequest) : Boolean; virtual;
    // Called on accept errors
    procedure DoAcceptError(Sender: TObject; {%H-}ASocket: TFPSocket; {%H-}E: Exception;  var ErrorAction: TAcceptErrorAction); virtual;
    // Called when accept is idle. Will check for new requests.
    procedure DoAcceptIdle(Sender: TObject); virtual;
    // Called when KeepConnection is idle.
    procedure DoKeepConnectionIdle(Sender: TObject); virtual;
    // Create a connection handling object.
    function CreateConnection(Data : TSocketStream) : TFPHTTPConnection; virtual;
    // Create a connection handler object depending on threadmode
    Function CreateConnectionHandler : TFPHTTPServerConnectionHandler; virtual;
    // Check if server is inactive
    Procedure CheckInactive; virtual;
    // Called by TInetServer when a new connection is accepted.
    Procedure DoConnect(Sender : TObject; Data : TSocketStream); virtual;
    // Create and configure TInetServer
    Procedure CreateServerSocket; virtual;
    // Start server socket
    procedure StartServerSocket; virtual;
    // Stop server stocket
    procedure StopServerSocket; virtual;
    // free server socket instance
    Procedure FreeServerSocket; virtual;
    // Called when a connection encounters an unexpected error. Will call OnRequestError when set.
    procedure HandleRequestError(Sender: TObject; E: Exception); virtual;
    // Called when a connection encounters an error outside the request. Will call OnUnexpectedError when set.
    procedure HandleUnexpectedError(Sender: TObject; E : Exception); virtual;
    // Inet Server
    Property Server : TInetServer Read FServer;
    // Connection Handler
    Property Connectionhandler : TFPHTTPServerConnectionHandler Read FConnectionHandler;
    // Connection count. Convenience shortcut for Connectionhandler.GetActiveConnectionCount;
    Property ConnectionCount : Integer Read GetConnectionCount;
    // Upgrade handlers. Created on demand
    Property UpdateHandlers : TUpgradeHandlerList Read GetUpdateHandlers;
    // Has update handlers
    Property HasUpdateHandlers : Boolean Read GetHasUpdateHandlers;
  Public
    Type
       TLogMomentEventTypes = Array [THTTPLogMoment] of TEventType;
    Class var
      // How to report certain events
      LogMomentEventTypes : TLogMomentEventTypes;

  public
    class constructor init;
    Constructor Create(AOwner : TComponent); override;
    Destructor Destroy; override;
    // Handle request. This calls OnRequest. It can be overridden by descendants to provide standard handling.
    procedure HandleRequest(Var ARequest: TFPHTTPConnectionRequest;
                            Var AResponse : TFPHTTPConnectionResponse); virtual;
    Function RegisterUpdateHandler(Const aName : string; const OnCheck : THandlesUpgradeEvent; const OnUpgrade : TUpgradeConnectionEvent) : TUpgradeHandlerItem;
    Procedure UnRegisterUpdateHandler(Const aName : string);
    // Register the HTTP/2 prior-knowledge adopt callback. Additive, callback-based
    // seam (mirrors RegisterUpdateHandler): the server stores the event and never
    // references any HTTP/2 type.
    Procedure RegisterHTTP2Handler(const aOnAdopt : TUpgradeConnectionEvent);
    Procedure UnRegisterHTTP2Handler;
  protected
    // Set to true to start listening.
    Property Active : Boolean Read GetActive Write SetActive Default false;
    // Address to listen on.
    Property Address : string Read FAddress Write SetAddress;
    // Port to listen on.
    Property Port : Word Read FPort Write SetPort Default 80;
    // Set to true if you want to support HTTP 1.1 connection: keep-alive - only available for threaded server
    Property KeepConnections: Boolean read FKeepConnections write FKeepConnections;
    // Idle time-out for keep-alive: after how many ms should the connection fire the OnKeepConnectionIdle event
    Property KeepConnectionIdleTimeout: Integer read FKeepConnectionIdleTimeout write FKeepConnectionIdleTimeout;
    // Time-out for keep-alive: how many ms should the server keep the connection alive after a request has been handled.
    //   After this timeout the keep-alive connection is forcefully closed.
    Property KeepConnectionTimeout: Integer read FKeepConnectionTimeout write FKeepConnectionTimeout;
    // Max connections on queue (for Listen call)
    Property QueueSize : Word Read FQueueSize Write SetQueueSize Default 5;
    // Called when deciding whether to accept a connection.
    Property OnAllowConnect : TConnectQuery Read FOnAllowConnect Write SetOnAllowConnect;
    // Use a thread to handle a connection ?
    property Threaded : Boolean read GetThreaded Write SetThreaded; deprecated 'Use ThreadMode instead';
    // ThreadMode: none, threading, threadpool.
    property ThreadMode : TThreadMode read FTreadMode Write SetThreadMode;
    // Called to handle the request. If Threaded=True, it is called in a the connection thread.
    Property OnRequest : THTTPServerRequestHandler Read FOnRequest Write FOnRequest;
    // Called when an unexpected error occurs during handling of the request. Sender is the TFPHTTPConnection.
    Property OnRequestError : TRequestErrorHandler Read FOnRequestError Write FOnRequestError;
    // Called after the headers of a request with a body. Setting aStreamed leaves the body unread:
    //   the handler reads it from aRequest.ContentStream, and the server discards what it leaves.
    Property OnRequestContentStream : TRequestContentStreamEvent Read FOnRequestContentStream Write FOnRequestContentStream;
    // Called when an unexpected error occurs outside the request. Sender is either the TFPHTTPConnection or TFPCustomHttpServer
    Property OnUnexpectedError : TRequestErrorHandler Read FOnUnexpectedError Write FOnUnexpectedError;
    // Called when there are no connections waiting.
    Property OnAcceptIdle : TNotifyEvent Read FOnAcceptIdle Write SetIdle;
    // Called when there are no requests waiting in a keep-alive connection.
    Property OnKeepConnectionIdle : TNotifyEvent Read FOnKeepConnectionIdle Write FOnKeepConnectionIdle;
    // If >0, when no new connection appeared after timeout, OnAcceptIdle is called.
    Property AcceptIdleTimeout : Cardinal Read FAcceptIdleTimeout Write SetAcceptIdleTimeout;
    // Max line length (for headers)
    Property MaxLineLength : Integer Read FMaxLineLength Write FMaxLineLength default DefaultMaxHeaderLineLength;
    // Max header count.
    Property MaxHeaderCount : Integer Read FMaxHeaderCount Write FMaxHeaderCount default DefaultMaxHeaderCount;
    // Max body size
    Property MaxBodySize : SizeInt Read FMaxBodySize Write FMaxBodySize default DefaultMaxBodySize;
    // Max number of simultaneous connections
    Property MaxLiveConnectionCount : Integer Read FMaxLiveConnectionCount Write FMaxLiveConnectionCount Default DefaultMaxLiveConnectionCount;
    // If true, when max connections is reached, send a 503. If false, connection is simply closed.
    property Send503OnMaxConnections : Boolean Read FSend503OnMaxConnections Write FSend503OnMaxConnections Default True;
    // If true, a malformed or refused request gets a response with its error status before the connection is closed.
    property SendErrorResponses : Boolean Read FSendErrorResponses Write FSendErrorResponses Default True;
    // Per-read socket time-out (ms) used while reading a request (headers and content).
    //   Set as SO_RCVTIMEO/SO_SNDTIMEO on the connection socket, so it limits a single recv/send call,
    //   not the total request time. Protects against clients that connect and then stall mid-request
    //   (e.g. slowloris, or non-HTTP clients sending a TLS handshake to a plaintext port). 0 disables.
    Property RequestReadTimeout : Integer Read FRequestReadTimeout Write FRequestReadTimeout Default DefaultRequestReadTimeout;
    // Time (ms) from the first byte of a request to the end of its headers; 408 when exceeded. 0 disables.
    Property RequestHeaderTimeout : Integer Read FRequestHeaderTimeout Write FRequestHeaderTimeout Default DefaultRequestHeaderTimeout;
    // Average rate (bytes/s) a request body must arrive at after a first RequestReadTimeout; 408 when slower. 0 disables.
    Property RequestBodyMinRate : Integer Read FRequestBodyMinRate Write FRequestBodyMinRate Default DefaultRequestBodyMinRate;
    // If True (the default), the complete request line - including the URL - must be printable US-ASCII.
    //   If False, only the method and HTTP-version tokens are validated, so a URL may contain raw
    //   (non percent-encoded) high bytes. Switch off only if you must accept such non-conforming clients.
    Property StrictASCIIURL : Boolean Read FStrictASCIIURL Write FStrictASCIIURL Default True;
  published
    //additional server information
    property AdminMail: string read FAdminMail write FAdminMail;
    property AdminName: string read FAdminName write FAdminName;
    property ServerBanner: string read FServerBanner write FServerBanner;
    Property LookupHostNames : Boolean Read FLookupHostNames Write FLookupHostNames;
    // You need to set this if you want to use SSL
    property HostName : string Read GetHostName Write SetHostName; deprecated 'Use certificatedata instead';
    // Properties to use when doing SSL handshake
    Property CertificateData  : TCertificateData Read FCertificateData Write SetCertificateData;
    // Set to true if you want to use SSL
    Property UseSSL : Boolean Read FUseSSL Write FUseSSL;
    // Set this to filter events
    Property LogMoments : THTTPLogMoments Read FLogMoments Write FLogMoments;
    // Called to create socket handler. If not set, or Nil is returned, a standard socket handler is created.
    Property OnGetSocketHandler : TGetSocketHandlerEvent Read FOnGetSocketHandler Write FOnGetSocketHandler;
    // Called after create socket handler was created, with the created socket handler.
    Property AfterSocketHandlerCreate : TSocketHandlerCreatedEvent Read FAfterSocketHandlerCreated Write FAfterSocketHandlerCreated;
    // Called to log events
    Property OnLog : THTTPLogEvent Read FOnLog Write FOnLog;
  end;

  TFPHttpServer = Class(TFPCustomHttpServer)
  Published
    Property Address;
    Property Active;
    Property Port;
    Property QueueSize;
    Property OnAllowConnect;
    property Threaded;
    property ThreadMode;
    Property OnRequest;
    Property OnRequestError;
    Property OnRequestContentStream;
    Property OnAcceptIdle;
    Property AcceptIdleTimeout;
    Property KeepConnections;
    Property KeepConnectionIdleTimeout;
    Property KeepConnectionTimeout;
    Property OnKeepConnectionIdle;
    Property OnUnexpectedError;
    Property LogMoments;
    Property OnLog;
    Property MaxLineLength;
    Property MaxHeaderCount;
    Property RequestReadTimeout;
    Property RequestHeaderTimeout;
    Property RequestBodyMinRate;
    Property StrictASCIIURL;
    Property SendErrorResponses;
  end;

  EHTTPServer = Class(EHTTP);
  // Raised when the peer stalls mid-request and the read time-out expires.
  EHTTPServerTimeout = Class(EHTTPServer);

  Function GetStatusCode (ACode: Integer) : String; deprecated 'Use GetHTTPStatusText from unit httpprotocol';

Const
  AllLogMoments = [Low(THTTPLogMoment)..High(THTTPLogMoment)];

implementation


resourcestring
  SErrSocketActive    =  'Operation not allowed while server is active';
  SErrReadingSocket   = 'Error reading data from the socket';
  SErrIncompleteBody  = 'Request body incomplete: %d of %d bytes received';
  SErrBodyConnectionClosed = 'Connection closed after %d bytes of the request body';
  SErrContentStreamReadOnly = 'The request content stream is read-only';
  SErrContentStreamSeek = 'The request content stream cannot seek';
  SErrAcceptFailed    = 'Error accepting a connection: %s: %s';
  SErrRequestReadTimeout = 'Time-out after %d ms reading request from %s (connection %s), closing connection';
  SErrRequestDeadline = 'Request from %s (connection %s) not received in time, closing connection';
  SErrMissingProtocol = 'Missing HTTP protocol version in request "%s"';
  SErrInvalidRequestLine = 'Invalid characters in request line "%s"';
  SErrInvalidMethod = 'Invalid HTTP method in request line "%s"';
  SErrInvalidControlChar = 'Invalid control character in request "%s"';
  SErrDuplicateUpgradeHandler = 'Duplicate upgrade handler';
  SUpgradingConnection = 'connection "%s" is upgraded to %s for request: %s';
  SErrAcceptingNewConnection = 'Accepting new connection (%s) from %s';
  SErrorDuringRequest = 'Exception %s during request handling: %s';
  SStartSocket = 'Creating socket on port %d';
  SClosingConnection = 'Closing connection (%s) to %s';
  SStopSocket = 'Closing socket on port %d';
  SRequestDone = 'Finished handling request %s';
  SRequestStart = 'Start handling request %s';
  SErrLogMissingProtocol = 'Missing HTTP protocol version in first line "%s" for request';
  SWarnEmptyRequest = 'Empty request detected.';
  SerrRequestHeaderTooLong = 'Request Header exceeds maximum size (%d)';
  SErrInvalidHeaderName = 'Invalid header field name in "%s"';
  SErrInvalidContentLength = 'Invalid Content-Length "%s"';
  SErrConflictingContentLength = 'Conflicting Content-Length headers: "%s" and "%s"';
  SErrTransferEncodingNotSupported = 'Transfer-Encoding "%s" in a request is not supported';
  SErrInvalidTransferEncoding = 'Invalid Transfer-Encoding "%s"';
  SErrTransferEncodingWithLength = 'Request has both Transfer-Encoding and Content-Length';
  SErrTransferEncodingVersion = 'Transfer-Encoding in a HTTP/%s request';
  SErrInvalidChunkSize = 'Invalid chunk size line "%s"';
  SErrInvalidChunkEnd = 'Chunk data not followed by CRLF';
  SErrTooManyTrailers = 'Too many trailer fields';
  SErrPayloadTooLarge = 'Payload size exceeds maximum size';
  SErrSendingErrorResponse = 'Exception sending %d error response: %s: %s';

{ TFPHTTPConnectionRequest }

Function GetStatusCode (ACode: Integer) : String;

begin
  Result := GetHTTPStatusText(ACode);
end;

Function GetHostNameByAddress(const AnAddress: String): String;
var
  Resolver: THostResolver;
begin
  Result := '';
  if AnAddress = '' then exit;
  Resolver := THostResolver.Create(nil);
  try
    if Resolver.AddressLookup(AnAddress) then
      Result := Resolver.ResolvedName
  finally
    FreeAndNil(Resolver);
  end;
end;

{ TUpgradeHandlerList }

function TUpgradeHandlerList.GetHandlerItem(aIndex : Integer): TUpgradeHandlerItem;
begin
  Result:=TUpgradeHandlerItem(Items[aIndex]);
end;

function TUpgradeHandlerList.IndexOfName(const aName: String): Integer;
begin
  Result:=Count-1;
  While (Result>=0) and Not SameText(aName,GetHandlerItem(Result).Name) do
    Dec(Result);
end;

function TUpgradeHandlerList.HandlerByName(const aName: String): TUpgradeHandlerItem;

Var
  Idx : integer;

begin
  Idx:=IndexOfName(aName);
  if (Idx=-1) then
    Result:=Nil
  else
    Result:=GetHandlerItem(Idx);
end;

function TUpgradeHandlerList.AddHandler(const aName: String;
  aOnCheck: THandlesUpgradeEvent; aOnUpgrade: TUpgradeConnectionEvent
  ): TUpgradeHandlerItem;
begin
  if IndexOfName(aName)<>-1 then
    Raise EHTTPServer.CreateFmt(SErrDuplicateUpgradeHandler,[aName]);
  Result:=Add as TUpgradeHandlerItem;
  Result.Name:=aName;
  Result.OnHandleUpgrade:=aOnCheck;
  Result.OnUpgrade:=aOnUpgrade;
end;

{ TFPPooledConnectionHandler.THandleRequestTask }

constructor TFPPooledConnectionHandler.THandleRequestTask.Create(aConnection: TFPHTTPConnection; aOnConnectionDone : TNotifyEvent);
begin
  FOnDone:=aOnConnectionDone;
  FConnection:=aConnection;
end;

procedure TFPPooledConnectionHandler.THandleRequestTask.DoCancel;
begin
  FConnection.ReleaseClaim;
  inherited DoCancel;
end;

procedure TFPPooledConnectionHandler.THandleRequestTask.DoExecute;
begin
  Try
    Connection.HandleRequest;
    if Assigned(FOnDone) then
      FOnDone(Connection);
  except
    On E : Exception do
      Connection.HandleUnexpectedError(E);
  end;
end;

{ TFPPooledConnectionHandler }

procedure TFPPooledConnectionHandler.CheckRequests;

begin
  // First schedule what is already there..
  FPool.CheckQueuedTasks;
  // Now maybe add
  Foreach(@CheckRequest);
end;

constructor TFPPooledConnectionHandler.Create(aServer: TFPCustomHttpServer);
begin
  inherited Create(aServer);
  FPool:=CreatePool;
end;

destructor TFPPooledConnectionHandler.Destroy;
begin
  FreeAndNil(FPool);
  inherited Destroy;
end;

procedure TFPPooledConnectionHandler.ScheduleRequest(aConnection: TFPHTTPConnection);

begin
  // So we don't schedule it again while it is waiting to be handled.
  if not aConnection.TryClaim then
    exit;
  FPool.AddTask(THandleRequestTask.Create(aConnection,@ConnectionDone));
end;

procedure TFPPooledConnectionHandler.CheckRequest(aConnection: TFPHTTPConnection; var aContinue: Boolean);
begin
  if not Server.Active or not aConnection.AllowNewRequest then
    exit;
  // Enforce keep-alive timeout, matching tmThread behavior
  if (aConnection.KeepConnectionTimeout > 0)
     and (GetTickCount64 > aConnection.FLastRequestTime + QWord(aConnection.KeepConnectionTimeout)) then
  begin
    RemoveConnection(aConnection);
    exit;
  end;
  // Use non-blocking check (timeout=0) to avoid blocking the accept thread
  if (Not aConnection.IsUpgraded) and aConnection.DataPending(0) then
    ScheduleRequest(aConnection);
end;

procedure TFPPooledConnectionHandler.CloseSockets;
begin
  FPool.CancelQueuedTasks;
  inherited CloseSockets;
end;

procedure TFPPooledConnectionHandler.DropIdleConnections;

const
  MaxWaitMS = 10000;

var
  lStart: QWord;

begin
  WaitForAcceptLoop(MaxWaitMS);
  if FPool is TFPSimpleThreadPool then
    begin
    lStart:=GetTickCount64;
    while (TFPSimpleThreadPool(FPool).BusyThreadCount>0) and (GetTickCount64-lStart<MaxWaitMS) do
      Sleep(10);
    end;
  FreeIdleConnections;
end;

procedure TFPPooledConnectionHandler.ConnectionDone(Sender: TObject);

var
  aConn : TFPHTTPConnection;

begin
  aConn:=Sender as TFPHTTPConnection;
  if Not aConn.AllowNewRequest then
    RemoveConnection(aConn)
  else if Server.Active and not aConn.IsUpgraded and aConn.DataPending(0) then
    ScheduleRequest(aConn);
end;

procedure TFPPooledConnectionHandler.HandleConnection(aConnection: TFPHTTPConnection);
begin
  Inherited;
  ScheduleRequest(aConnection);
end;

function TFPPooledConnectionHandler.CreatePool: TFPCustomSimpleThreadPool;

Var
  P : TFPSimpleThreadPool;

begin
  P:=TFPSimpleThreadPool.Create;
  //P.AddWaitInterval:=10;
  P.AddTimeout:=30;
  Result:=P;
end;

{ TFPHTTPServerConnectionListHandler }

function TFPHTTPServerConnectionListHandler.CreateList: TConnectionList;
begin
  Result:=TConnectionList.Create;
end;

destructor TFPHTTPServerConnectionListHandler.Destroy;
begin
  FreeAndNil(FList);
  inherited Destroy;
end;

procedure TFPHTTPServerConnectionListHandler.CloseConnectionSocket(aConnection: TFPHTTPConnection; var aContinue: boolean);
begin
  if Not aConnection.IsUpgraded then
    begin
    aConnection.FKeepAlive:=False; // to exit the keep-alive loop for hanging sockets
    // Ends a blocked read; the socket is closed when the connection is freed
    aConnection.Socket.WakeBlockedRead;
    end;
end;

procedure TFPHTTPServerConnectionListHandler.Foreach(aIterator: TConnectionIterator);
Var
  L : TList;
  aContinue : Boolean;
  I : Integer;

begin
  aContinue:=True;
  L:=FList.LockList;
  try
    For I:=L.Count-1 downto 0 do
      if aContinue then
        aIterator(TFPHTTPConnection(L[i]),aContinue);
  finally
    FList.UnlockList;
  end;
end;

procedure TFPHTTPServerConnectionListHandler.RemoveConnection(aConnection: TFPHTTPConnection);
begin
  Flist.Remove(aConnection);
  aConnection.Free;
end;

procedure TFPHTTPServerConnectionListHandler.WaitForAcceptLoop(aTimeoutMS: Integer);

var
  lStart: QWord;

begin
  lStart:=GetTickCount64;
  while Server.Active and (GetTickCount64-lStart<QWord(aTimeoutMS)) do
    Sleep(10);
end;

procedure TFPHTTPServerConnectionListHandler.FreeIdleConnections;

var
  L : TList;
  I : Integer;
  lIdle : Array of TFPHTTPConnection;
  lCount : Integer;

begin
  lIdle:=Nil;
  lCount:=0;
  L:=FList.LockList;
  try
    SetLength(lIdle,L.Count);
    For I:=L.Count-1 downto 0 do
      if TFPHTTPConnection(L[i]).TryClaim then
        begin
        lIdle[lCount]:=TFPHTTPConnection(L[i]);
        Inc(lCount);
        L.Delete(I);
        end;
  finally
    FList.UnlockList;
  end;
  For I:=0 to lCount-1 do
    lIdle[I].Free;
end;

constructor TFPHTTPServerConnectionListHandler.Create(aServer: TFPCustomHTTPServer);
begin
  inherited Create(aServer);
  FList:=CreateList;
end;

procedure TFPHTTPServerConnectionListHandler.HandleConnection(aConnection: TFPHTTPConnection);
begin
  FList.Add(aConnection);
end;

procedure TFPHTTPServerConnectionListHandler.CloseSockets;
begin
  Foreach(@CloseConnectionSocket);
end;

function TFPHTTPServerConnectionListHandler.GetActiveConnectionCount: Integer;

Var
  L : TList;
begin
  L:=FList.LockList;
  try
    Result:=L.Count;
  finally
    FList.UnlockList;
  end;
end;

{ TFPThreadedConnectionHandler }

procedure TFPThreadedConnectionHandler.ConnectionDone(Sender: TObject);
begin
  RemoveConnection(Sender as TFPHTTPConnection);
end;

procedure TFPThreadedConnectionHandler.CheckRequests;
begin
  // Do nothing
end;

procedure TFPThreadedConnectionHandler.HandleConnection(aConnection: TFPHTTPConnection);
begin
  Inherited; // Adds to list
  try
    TFPHTTPConnectionThread.CreateConnection(aConnection,@ConnectionDone);
  except
    RemoveConnection(aConnection);
    Raise;
  end;
end;


{ TFPPolledConnectionHandler }

procedure TFPPolledConnectionHandler.CheckConnection(aConnection: TFPHTTPConnection);

begin
  { Drop connections that were 
    - handed off (upgraded), 
    - finished with an empty request  (closed), 
    - or completed a request and are not kept alive. 
    AllowNewRequest is only meaningful once a request has been handled (FLastRequestTime>0): 
    for a fresh  connection it is False (keep-alive not negotiated yet), 
    so it must not be used to reap connections that have not had their first request handled. 
    }
  if aConnection.IsUpgraded or aConnection.EmptyDetected
     or ((aConnection.FLastRequestTime>0) and not aConnection.AllowNewRequest) then
    begin
    RemoveConnection(aConnection);
    Exit;
    end;
  // Reap kept-alive connections that have been idle past the keep-alive timeout.
  if (aConnection.FLastRequestTime>0) and (aConnection.KeepConnectionTimeout>0)
     and (GetTickCount64 > aConnection.FLastRequestTime + QWord(aConnection.KeepConnectionTimeout)) then
    begin
    RemoveConnection(aConnection);
    Exit;
    end;
  { Handle a request only when data is actually waiting: 
    this is what keeps idle and preconnect sockets from blocking the single thread. 
    Reading/handling is synchronous. }
  if aConnection.DataPending(0) then
    begin
    aConnection.HandleRequest;
    // Close now unless the connection was kept alive for a further request.
    if aConnection.IsUpgraded or aConnection.EmptyDetected or not aConnection.AllowNewRequest then
      RemoveConnection(aConnection);
    end;
end;


procedure TFPPolledConnectionHandler.DropIdleConnections;
begin
  WaitForAcceptLoop(10000);
  FreeIdleConnections;
end;


procedure TFPPolledConnectionHandler.CheckRequests;

Var
  L : TList;
  I : Integer;
  lConnections : Array of TFPHTTPConnection;

begin
  { Snapshot the connections under lock, then handle them outside the lock: 
    handling is synchronous and must not be done while holding the list lock.  }
  L:=List.LockList;
  try
    SetLength(lConnections,L.Count);
    For I:=0 to L.Count-1 do
      lConnections[i]:=TFPHTTPConnection(L[i]);
  finally
    List.UnlockList;
  end;
  For I:=0 to High(lConnections) do
    if Server.Active then
      CheckConnection(lConnections[i]);
end;


procedure TFPPolledConnectionHandler.HandleConnection(aConnection: TFPHTTPConnection);

begin
  Inherited; // Adds to list
  { Serve immediately if the request is already waiting (the common case); otherwise
    leave it in the list to be polled on the next accept-idle tick. }
  CheckConnection(aConnection);
end;


{ TFPSimpleConnectionHandler }

function TFPSimpleConnectionHandler.GetActiveConnectionCount: Integer;
begin
  Result:=Ord(Assigned(FConnection));
end;

procedure TFPSimpleConnectionHandler.RemoveConnection(aConnection: TFPHTTPConnection);
begin
  if aConnection=FConnection then
    FConnection:=Nil;
  aConnection.Free;
end;

procedure TFPSimpleConnectionHandler.CheckRequests;
begin
  // Do nothing
end;

procedure TFPSimpleConnectionHandler.HandleConnection(aConnection: TFPHTTPConnection);
begin
  FConnection:=AConnection;
  try
    FConnection.HandleRequest;
  finally
    RemoveConnection(aConnection);
  end;
end;

procedure TFPSimpleConnectionHandler.CloseSockets;
begin
  if Assigned(FConnection) then
    {$IFDEF FPC_DOTTEDUNITS}System.Net.{$ENDIF}Sockets.CloseSocket(FConnection.Socket.Handle);
end;


{ TFPHTTPServerConnectionHandler }

constructor TFPHTTPServerConnectionHandler.Create(aServer: TFPCustomHttpServer);
begin
  FServer:=aServer;
end;

destructor TFPHTTPServerConnectionHandler.Destroy;
begin
  FServer:=Nil;
  inherited Destroy;
end;

procedure TFPHTTPServerConnectionHandler.DropIdleConnections;
begin
  // Connections end on their own threads
end;

Function TFPHTTPServerConnectionHandler.WaitForRequests(MaxAttempts: Integer = 10) : Boolean;

Var
  aLastCount,ACount : Integer;

begin
  ACount:=0;
  aLastCount:=GetActiveConnectionCount;
  While (GetActiveConnectionCount>0) and (aCount<MaxAttempts) do
    begin
    Sleep(100);
    if (GetActiveConnectionCount=aLastCount) then
      Inc(ACount)
    else
      aLastCount:=GetActiveConnectionCount;
    end;
  Result:=aLastCount=0;
end;




procedure TFPHTTPConnectionRequest.InitRequestVars;
Var
  P : Integer;
  S : String;
begin
  S:=URL;
  P:=Pos('?',S);
  if (P<>0) then
    SetHTTPVariable(hvQuery,Copy(S,P+1,Length(S)-P));
  if Assigned(FConnection) and FConnection.LookupHostNames then
    SetHTTPVariable(hvRemoteHost,GetHostNameByAddress(RemoteAddress));
  inherited InitRequestVars;
end;


destructor TFPHTTPConnectionRequest.Destroy;

begin
  FreeAndNil(FContentStream);
  inherited Destroy;
end;

Function SocketAddrToString(ASocketAddr: TSockAddr): String;
begin
  if ASocketAddr.sa_family = AF_INET then
    Result := NetAddrToStr(ASocketAddr.sin_addr)
  else // no ipv6 support yet
    Result := '';
end;

Function EscapeLogText(const S: String; AMaxLen: Integer = 256): String;
// Escape control/non-printable bytes before request data is logged or put in an
// exception message. This keeps raw bytes from a malformed or non-HTTP request
// (e.g. a TLS handshake sent to a plaintext port) from corrupting the log and
// prevents log injection through embedded CR/LF or terminal escape sequences.
// Overly long input is truncated.
Var
  I,L : Integer;
  C : Char;
  Truncated : Boolean;
begin
  Result:='';
  L:=Length(S);
  Truncated:=(AMaxLen>0) and (L>AMaxLen);
  if Truncated then
    L:=AMaxLen;
  For I:=1 to L do
    begin
    C:=S[I];
    if (C<#32) or (C>=#127) or (C='\') then
      Result:=Result+'\x'+HexStr(Ord(C),2)
    else
      Result:=Result+C;
    end;
  if Truncated then
    Result:=Result+'...';
end;

Function HasIllegalControlChar(const S: String): Boolean;
// True if S contains a control byte that may not appear in a request line or
// header line. CR and LF are line terminators (handled by the line reader) and
// HTAB is permitted in field values; anything else below #32 is illegal and
// indicates a non-HTTP / binary request (e.g. a TLS handshake byte such as $16).
Var
  I : Integer;
  C : Char;
begin
  Result:=False;
  For I:=1 to Length(S) do
    begin
    C:=S[I];
    if (C<#32) and not (C in [#9,#10,#13]) then
      Exit(True);
    end;
end;


Function ParseChunkSize(const aLine : String) : Int64; forward;


{ TFPHTTPRequestContentStream }

constructor TFPHTTPRequestContentStream.Create(aConnection: TFPHTTPConnection; aRequest: TFPHTTPConnectionRequest);

begin
  Inherited Create;
  FConnection:=aConnection;
  FChunked:=aRequest.HeaderIsSet(hhTransferEncoding);
  FStart:=GetTickCount64;
  if FChunked then
    FLength:=-1
  else
    begin
    FLength:=aRequest.ContentLength;
    FRemaining:=FLength;
    FEOF:=FLength<=0;
    end;
end;


procedure TFPHTTPRequestContentStream.Finish;

begin
  FEOF:=True;
  FRemaining:=0;
  FConnection.FRequestDeadline:=0;
end;


procedure TFPHTTPRequestContentStream.NextChunk;

var
  lCount : Integer;

begin
  if FChunkEndPending then
    begin
    if FConnection.ReadString<>'' then
      Raise EHTTPServer.CreateHelp(SErrInvalidChunkEnd,400);
    FChunkEndPending:=False;
    end;
  FRemaining:=ParseChunkSize(FConnection.ReadString);
  if FRemaining>0 then
    Exit;
  lCount:=0;
  While FConnection.ReadString<>'' do
    begin
    Inc(lCount);
    if (FConnection.Server.MaxHeaderCount>0) and (lCount>FConnection.Server.MaxHeaderCount) then
      Raise EHTTPServer.CreateHelp(SErrTooManyTrailers,400);
    end;
  Finish;
end;


function TFPHTTPRequestContentStream.GetSize: Int64;

begin
  Result:=FLength;
end;


function TFPHTTPRequestContentStream.Read(var Buffer; Count: Longint): Longint;

var
  lCount : Int64;

begin
  Result:=0;
  if FEOF or (Count<=0) then
    Exit;
  if FChunked and (FRemaining=0) then
    begin
    NextChunk;
    if FEOF then
      Exit;
    end;
  lCount:=Count;
  if lCount>FRemaining then
    lCount:=FRemaining;
  Result:=FConnection.ReadBodyData(Buffer,lCount,FStart,FPosition);
  Inc(FPosition,Result);
  Dec(FRemaining,Result);
  if FRemaining=0 then
    if FChunked then
      FChunkEndPending:=True
    else
      Finish;
end;


function TFPHTTPRequestContentStream.Write(const Buffer; Count: Longint): Longint;

begin
  Result:=0;
  Raise EStreamError.Create(SErrContentStreamReadOnly);
end;


function TFPHTTPRequestContentStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;

begin
  if not (((Origin=soCurrent) and (Offset=0))
          or ((Origin=soBeginning) and (Offset=FPosition))) then
    Raise EStreamError.Create(SErrContentStreamSeek);
  Result:=FPosition;
end;


procedure TFPHTTPRequestContentStream.Discard;

var
  lBuf : Array[0..ReadBufLen-1] of Byte;

begin
  While Read(lBuf,SizeOf(lBuf))>0 do
    ;
end;


procedure TFPHTTPConnectionResponse.DoSendHeaders(Headers: TStrings);

Var
  S : UTF8String;
  I : Integer;
begin
  if Connection.IsUpgraded then
    exit;
  Connection.FResponseStarted:=True;
  S:=Format('HTTP/1.1 %3d %s'#13#10,[Code,GetHTTPStatusText(Code)]);
  For I:=0 to Headers.Count-1 do
    S:=S+UTF8Encode(Headers[i]+#13#10);
  // Last line in headers is empty.
  Connection.Socket.WriteBuffer(S[1],Length(S));
end;

procedure TFPHTTPConnectionResponse.DoSendContent;
begin
  if Connection.IsUpgraded or EventsStarted then
    exit;
  If Assigned(ContentStream) and (ContentStream.Size>0) then
    Connection.Socket.CopyFrom(ContentStream,0)
  else
    if Length(Content)>0 then
      Connection.Socket.WriteBuffer(Content[1],Length(Content));
end;

procedure TFPHTTPConnectionResponse.StartServerEvents;
begin
  CheckServerEvents;
end;

procedure TFPHTTPConnectionResponse.SendServerEvent(const aEvent: THTTPServerEvent);
var
  lEvent : RawByteString;
begin
  if not EventsStarted then
    Raise EHTTPServer.Create('Server side events not started');
  lEvent:=aEvent.ToString;
  SetCodePage(lEvent,CP_UTF8); // UTF8 is mandatory
  Connection.Socket.WriteBuffer(lEvent[1],Length(lEvent));
end;

procedure TFPHTTPConnectionResponse.EndServerEvents;
begin
  Connection.Socket.Close;
end;


{ TFPHTTPConnectionThread }

constructor TFPHTTPConnectionThread.CreateConnection(AConnection: TFPHTTPConnection; aOnConnectionDone : TNotifyEvent);
begin
  FOnDone:=aOnConnectionDone;
  FConnection:=AConnection;
  FreeOnTerminate:=True;
  Inherited Create(False);
end;


procedure TFPHTTPConnectionThread.Execute;

var
  WaitUntil: QWord;

  procedure SetWaitUntil;
  begin
    if Connection.KeepConnectionTimeout>0 then
      WaitUntil := GetTickCount64+Connection.KeepConnectionTimeout
    else
      WaitUntil := 0;
  end;
begin
  try
    // Always handle first request
    Connection.HandleRequest;
    SetWaitUntil;
    While not Terminated and Connection.AllowNewRequest and (WaitUntil>0) and (GetTickCount64<WaitUntil) do
      begin
      if Connection.RequestPending then
        begin
        Connection.HandleRequest;
        SetWaitUntil;
        end
      else // KeepConnectionIdleTimeout was reached without a new request -> idle
        Connection.DoKeepConnectionIdle;
      end;
  except
    on E : Exception do
      Connection.HandleUnexpectedError(E);
  end;
  If Assigned(FOnDone) then
    FOnDone(Connection);
end;

{ TFPCustomHttpServer }

function TFPCustomHttpServer.CanLog(aMoment: THTTPLogMoment): Boolean;
begin
  Result:=aMoment in FLogMoments;
end;

procedure TFPCustomHttpServer.DoLog(aType: TEventType; const Msg: String);
begin
  if Assigned(FOnLog) then
    FOnLog(Self,aType,Msg);
end;

procedure TFPCustomHttpServer.DoLog(aMoment: THTTPLogMoment; const Msg: String);
begin
  If CanLog(aMoment) then
    DoLog(LogMomentEventTypes[aMoment],Msg)
end;

procedure TFPCustomHttpServer.DoLog(aMoment: THTTPLogMoment; const Fmt: String;
  const Args: array of const);
begin
  if CanLog(aMoment) then
    DoLog(aMoment,Format(Fmt,Args));
end;

procedure TFPCustomHttpServer.HandleRequestError(Sender: TObject; E: Exception);
begin
  if CanLog(hlmError) then
     DoLog(hlmError,SErrorDuringRequest,[E.ClassName,E.Message]);
  If Assigned(FOnRequestError) then
    try
      FOnRequestError(Sender,E);
    except
      HandleUnexpectedError(Self, E);
    end
end;

procedure TFPCustomHttpServer.DoAcceptError(Sender: TObject; ASocket: TFPSocket;
  E: Exception; var ErrorAction: TAcceptErrorAction);

const
  AcceptErrorDelay = 50; // ms

begin
  If Not Active then
    begin
    ErrorAction:=AEAStop;
    Exit;
    end;
  ErrorAction:=AEAIgnore;
  if CanLog(hlmError) then
    DoLog(hlmError,SErrAcceptFailed,[E.ClassName,E.Message]);
  // Back off after a failed accept
  if (E is ESocketError) and (ESocketError(E).Code=seAcceptFailed) then
    Sleep(AcceptErrorDelay);
end;

function TFPCustomHttpServer.GetActive: Boolean;
begin
  if (csDesigning in ComponentState) then
    Result:=FLoadActivate
  else
    Result:=Assigned(FServer);
end;

function TFPCustomHttpServer.GetConnectionCount: Integer;
begin
  if Assigned(FConnectionHandler) then
    Result:=FConnectionHandler.GetActiveConnectionCount
  else
    Result:=0;
end;

function TFPCustomHttpServer.GetHasUpdateHandlers: Boolean;
begin
  Result:=FUpdateHandlers<>Nil;
end;

procedure TFPCustomHttpServer.DoCreateClientHandler(Sender: TObject; out AHandler: TSocketHandler);
begin
  AHandler:=GetSocketHandler(UseSSL);
end;

procedure TFPCustomHttpServer.DoOnAllowConnect(Sender: TObject; ASocket: TFPSocket; var Allow: Boolean);
const
  CRLF = #13#10;

  Error503 =
  'HTTP/1.1 503 Service Unavailable'+CRLF+
  'Content-Type: text/plain'+CRLF+
  'Retry-After: 30'+CRLF+
  'Connection: close'+CRLF+CRLF+
  'Server is temporarily overloaded. Please try again shortly.';


begin
  if (MaxLiveConnectionCount>0) and (GetConnectionCount>=MaxLiveConnectionCount) then
    begin
    if Send503OnMaxConnections then
      fpSend(aSocket.FD,@Error503[1],Length(Error503),0);
    // This will close the connection
    allow:=False;
    end
  else
    Allow:=True;
end;

procedure TFPCustomHttpServer.DoAcceptIdle(Sender: TObject);
begin
  if Assigned(OnAcceptIdle) then
    OnAcceptIdle(Sender);
  try
    // Allow the connection handler to check for requests
    FConnectionHandler.CheckRequests;
  except
    On E : Exception do
      HandleUnexpectedError(Self, E);
  end;
end;

procedure TFPCustomHttpServer.DoKeepConnectionIdle(Sender: TObject);
begin
  if Assigned(OnKeepConnectionIdle) then
    OnKeepConnectionIdle(Sender);
end;

function TFPCustomHttpServer.GetHostName: string;
begin
  Result:=FCertificateData.HostName;
end;

function TFPCustomHttpServer.GetThreaded: Boolean;
begin
  Result:=ThreadMode=tmThread;
end;

function TFPCustomHttpServer.GetUpdateHandlers: TUpgradeHandlerList;
begin
  If FUpdateHandlers=Nil then
    FUpdateHandlers:=CreateUpgradeHandlerList;
  Result:=FUpdateHandlers;
end;

procedure TFPCustomHttpServer.SetAcceptIdleTimeout(AValue: Cardinal);
begin
  if FAcceptIdleTimeout=AValue then Exit;
  FAcceptIdleTimeout:=AValue;
  If Assigned(FServer) then
    FServer.AcceptIdleTimeOut:=AValue;
end;

procedure TFPCustomHttpServer.StopServerSocket;

var
  lServer: TInetServer;

begin
  if CanLog(hlmCloseSocket) then
    DoLog(hlmCloseSocket,SStopSocket,[Port]);
  lServer:=FServer;
  if Assigned(lServer) then
    lServer.StopAccepting(AcceptIdleTimeout=0);
end;

procedure TFPCustomHttpServer.SetActive(const AValue: Boolean);
begin
  If AValue=GetActive then exit;
  FLoadActivate:=AValue;
  if not (csDesigning in Componentstate) then
    if AValue then
      begin
      if (FConnectionHandler=Nil) then
        SetupConnectionHandler;
      CreateServerSocket;
      SetupSocket;
      try
        StartServerSocket;
      finally
        FreeServerSocket;
      end;
      end
    else
      StopServerSocket;
end;

procedure TFPCustomHttpServer.SetCertificateData(AValue: TCertificateData);
begin
  if FCertificateData=AValue then Exit;
  FCertificateData:=AValue;
end;

procedure TFPCustomHttpServer.SetHostName(const AValue: string);
begin
  FCertificateData.HostName:=aValue;
end;

procedure TFPCustomHttpServer.SetIdle(const AValue: TNotifyEvent);
begin
  FOnAcceptIdle:=AValue;
  if Assigned(FServer) then
    FServer.OnIdle:=AValue;
end;

procedure TFPCustomHttpServer.SetOnAllowConnect(const AValue: TConnectQuery);
begin
  if FOnAllowConnect=AValue then exit;
  CheckInactive;
  FOnAllowConnect:=AValue;
end;

procedure TFPCustomHttpServer.SetAddress(const AValue: string);
begin
  if FAddress=AValue then exit;
  CheckInactive;
  FAddress:=AValue;
end;

procedure TFPCustomHttpServer.SetPort(const AValue: Word);
begin
  if FPort=AValue then exit;
  CheckInactive;
  FPort:=AValue;
end;

procedure TFPCustomHttpServer.SetQueueSize(const AValue: Word);
begin
  if FQueueSize=AValue then exit;
  CheckInactive;
  FQueueSize:=AValue;
end;

procedure TFPCustomHttpServer.SetThreaded(const AValue: Boolean);

Const
  Modes : Array[Boolean] of TThreadMode = (tmNone,tmThread);
begin
  if GetThreaded=AValue then exit;
  ThreadMode:=Modes[aValue];
end;

procedure TFPCustomHttpServer.SetThreadMode(AValue: TThreadMode);
begin
  if FTreadMode=AValue then Exit;
  CheckInactive;
  FTreadMode:=AValue;
  SetupConnectionHandler;
end;

function TFPCustomHttpServer.CreateRequest: TFPHTTPConnectionRequest;
begin
  Result:=TFPHTTPConnectionRequest.Create;
end;

function TFPCustomHttpServer.CreateResponse(ARequest : TFPHTTPConnectionRequest): TFPHTTPConnectionResponse;
begin
  Result:=TFPHTTPConnectionResponse.Create(ARequest);
end;

procedure TFPCustomHttpServer.InitRequest(ARequest: TFPHTTPConnectionRequest);
begin

end;

procedure TFPCustomHttpServer.InitResponse(AResponse: TFPHTTPConnectionResponse
  );
begin

end;


function TFPCustomHttpServer.DoRequestContentStream(aRequest: TFPHTTPConnectionRequest): Boolean;

begin
  Result:=False;
  if Assigned(FOnRequestContentStream) then
    FOnRequestContentStream(Self,aRequest,Result);
end;

function TFPCustomHttpServer.CreateConnection(Data: TSocketStream): TFPHTTPConnection;
begin
  Result:=TFPHTTPConnection.Create(Self,Data);
end;

function TFPCustomHttpServer.CreateConnectionHandler: TFPHTTPServerConnectionHandler;
begin
  case ThreadMode of
    tmNone : Result:=TFPSimpleConnectionHandler.Create(Self);
    tmPolled : Result:=TFPPolledConnectionHandler.Create(Self);
    tmThread : Result:=TFPThreadedConnectionHandler.Create(Self);
    tmThreadPool : Result:=TFPPooledConnectionHandler.Create(Self);
  end;
end;

procedure TFPCustomHttpServer.CheckInactive;
begin
  If GetActive then
    Raise EHTTPServer.Create(SErrSocketActive);
end;

procedure TFPCustomHttpServer.DoConnect(Sender: TObject; Data: TSocketStream);

Var
  Con : TFPHTTPConnection;

begin
  Con:=CreateConnection(Data);
  Con.FServer:=Self;
  Con.OnRequestError:=@HandleRequestError;
  Con.OnUnexpectedError:=@HandleUnexpectedError;
  If CanLog(hlmConnect) then
    DoLog(hlmConnect,SErrAcceptingNewConnection,[Con.ConnectionID,  NetAddrToStr(Data.RemoteAddress.sin_addr)]);
  FConnectionHandler.HandleConnection(Con);
end;

procedure TFPCustomHttpServer.SetupSocket;

begin
  FServer.QueueSize:=Self.QueueSize;
  FServer.ReuseAddress:=true;
end;

procedure TFPCustomHttpServer.SetupConnectionHandler;
begin
  if Assigned(FConnectionHandler) then
    FreeAndNil(FConnectionHandler);
  FConnectionHandler:=CreateConnectionHandler();
end;


function TFPCustomHttpServer.CheckUpgrade(aConnection: TFPHTTPConnection; aRequest: TFPHTTPConnectionRequest): Boolean;

Var
  I : Integer;
  Handler : TUpgradeHandlerItem;

begin
  Result:=HasUpdateHandlers;
  If Result then
    begin
    Result:=False;
    If Pos('upgrade',LowerCase(aRequest.GetHeader(hhConnection)))=0 then
      Exit;
    If (aRequest.GetHeader(hhUpgrade)='') then
      Exit;
    I:=0;
    While (I<UpdateHandlers.Count) and not Result do
      begin
      Handler:=UpdateHandlers[i];
      Handler.OnHandleUpgrade(aRequest,Result);
      Inc(I);
      end;
   If Result then
     begin
     if CanLog(hlmUpgrade) then
       DoLog(hlmUpgrade,SUpgradingConnection,[aConnection.ConnectionID,aRequest.GetHeader(hhUpgrade),aRequest.ToString]);
     Handler.OnUpgrade(aConnection,aRequest);
     end;
   end;
end;

function TFPCustomHttpServer.HasHTTP2Handler: Boolean;
begin
  Result:=Assigned(FOnAdoptHTTP2);
end;

function TFPCustomHttpServer.CheckHTTP2PriorKnowledge(aConnection: TFPHTTPConnection; aRequest: TFPHTTPConnectionRequest): Boolean;
begin
  Result:=HasHTTP2Handler;
  If not Result then
    Exit;
  // The canonical prior-knowledge signal: start line 'PRI * HTTP/2.0'.
  Result:=SameText(aRequest.Method,'PRI') and (aRequest.ProtocolVersion='2.0');
  If Result then
    FOnAdoptHTTP2(aConnection,aRequest);
end;

function TFPCustomHttpServer.CheckHTTP2ALPN(aConnection: TFPHTTPConnection): Boolean;
begin
  Result:=HasHTTP2Handler;                    // no handler => unchanged (NFR1)
  if not Result then
    Exit;
  { The TLS handshake (completed during socket accept, before this thread ran) already decided the protocol.
    When it is 'h2', the wire bytes are an HTTP/2 connection preface.
    Any other value (including empty string) falls through to the unchanged HTTP/1.1 path (FR16/NFR1). }
  Result:=(aConnection.NegotiatedProtocol = 'h2');
  if Result then
    FOnAdoptHTTP2(aConnection,Nil);           // nil request: no HTTP/1.1 was parsed
end;

function TFPCustomHttpServer.CreateUpgradeHandlerList: TUpgradeHandlerList;
begin
  Result:=TUpgradeHandlerList.Create(TUpgradeHandlerItem);
end;

procedure TFPCustomHttpServer.HandleUnexpectedError(Sender: TObject; E: Exception);
begin
  if CanLog(hlmError) then
    DoLog(hlmError,SErrorDuringRequest,[E.ClassName,E.Message]);
  If Assigned(FOnUnexpectedError) then
    FOnUnexpectedError(Sender,E);
end;

class constructor TFPCustomHttpServer.init;

Const
  aDefaults : TLogMomentEventTypes =
     (etInfo,etInfo,etInfo,etDebug,etWarning,etInfo,etInfo,etInfo,etInfo,etInfo,etError) ;

begin
  LogMomentEventTypes:=aDefaults;
end;


procedure TFPCustomHttpServer.CreateServerSocket;

begin
  if FAddress='' then
    FServer:=TInetServer.Create(FPort)
  else
    FServer:=TInetServer.Create(FAddress,FPort);
  FServer.OnCreateClientSocketHandler:=@DoCreateClientHandler;
  FServer.MaxConnections:=-1;
  FServer.OnConnectSocketQuery:=@DoOnAllowConnect;
  FServer.OnConnect:=@DOConnect;
  FServer.OnAcceptSocketError:=@DoAcceptError;
  FServer.OnIdle:=@DoAcceptIdle;
  { tmPolled and tmThreadPool rely on the accept-idle tick to poll connections for pending data.
    Without a timeout, accept() would block indefinitely and connections would never
    be polled, so fall back to a sensible default poll interval. }
  if (ThreadMode in [tmPolled,tmThreadPool]) and (AcceptIdleTimeout=0) then
    FServer.AcceptIdleTimeOut:=DefaultPolledAcceptIdleTimeout
  else
    FServer.AcceptIdleTimeOut:=AcceptIdleTimeout;
end;

procedure TFPCustomHttpServer.StartServerSocket;
begin
  if CanLog(hlmStartSocket) then
    DoLog(hlmStartSocket,SStartSocket,[Port]);
  FServer.Bind;
  FServer.Listen;
  FServer.StartAccepting;
end;

procedure TFPCustomHttpServer.FreeServerSocket;
begin
  FreeAndNil(FServer);
end;

procedure TFPCustomHttpServer.HandleRequest(var ARequest: TFPHTTPConnectionRequest;
  var AResponse: TFPHTTPConnectionResponse);
begin
  If Assigned(FOnRequest) then
    FonRequest(Self,ARequest,AResponse);
end;

constructor TFPCustomHttpServer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FPort:=80;
  FQueueSize:=5;
  FServerBanner := 'FreePascal';
  FCertificateData:=CreateCertificateData;
  FKeepConnections:=False;
  FKeepConnectionIdleTimeout:=DefaultKeepConnectionIdleTimeout;
  MaxLineLength:=DefaultMaxHeaderLineLength;
  MaxHeaderCount:=DefaultMaxHeaderCount;
  FMaxBodySize:=DefaultMaxBodySize;
  FMaxLiveConnectionCount:=DefaultMaxLiveConnectionCount;
  FSend503OnMaxConnections:=True;
  FSendErrorResponses:=True;
  FRequestReadTimeout:=DefaultRequestReadTimeout;
  FRequestHeaderTimeout:=DefaultRequestHeaderTimeout;
  FRequestBodyMinRate:=DefaultRequestBodyMinRate;
  FStrictASCIIURL:=True;
end;


function TFPCustomHttpServer.CreateCertificateData: TCertificateData;
begin
  Result:=TCertificateData.Create;
end;

function TFPCustomHttpServer.CreateSSLSocketHandler : TSocketHandler;

Var
  S : TSSLSocketHandler;
  CK : TCertAndKey;

begin
  S:=TSSLSocketHandler.GetDefaultHandler;
  try
    // We must create the certificate once in our global copy of CertificateData !
    if CertificateData.NeedCertificateData then
      begin
      S.CertGenerator.HostName:=CertificateData.Hostname;
      CK:=S.CertGenerator.CreateCertificateAndKey;
      CertificateData.Certificate.Value:=CK.Certificate;
      CertificateData.PrivateKey.Value:=CK.PrivateKey;
      end;
    S.CertificateData:=Self.CertificateData;
    Result:=S;
  except
    S.free;
    Raise;
  end;
end;

function TFPCustomHttpServer.GetSocketHandler(const UseSSL: Boolean): TSocketHandler;

begin
  Result:=Nil;
  if Assigned(FonGetSocketHandler) then
    FOnGetSocketHandler(Self,UseSSL,Result);
  if (Result=Nil) then
    If UseSSL then
      Result:=CreateSSLSocketHandler
    else
      Result:=TSocketHandler.Create;
  if Assigned(FAfterSocketHandlerCreated) then
    FAfterSocketHandlerCreated(Self,Result);
end;

destructor TFPCustomHttpServer.Destroy;

begin
  Active:=False;
  if (GetConnectionCount>0) then
  begin
    FConnectionHandler.WaitForRequests;
    // first wait for open requests to finish and get closed automatically
    // Force close
    FConnectionHandler.CloseSockets;
    FConnectionHandler.DropIdleConnections;
    // all requests must be destroyed - wait infinitely
    FConnectionHandler.WaitForRequests(High(Integer));
  end;
  FreeAndNil(FConnectionHandler);
  FreeAndNil(FUpdateHandlers);
  FreeAndNil(FCertificateData);
  inherited Destroy;
end;

function TFPCustomHttpServer.RegisterUpdateHandler(const aName: string;
  const OnCheck: THandlesUpgradeEvent; const OnUpgrade: TUpgradeConnectionEvent
  ): TUpgradeHandlerItem;
begin
  Result:=UpdateHandlers.AddHandler(aName,OnCheck,OnUpgrade);
end;

procedure TFPCustomHttpServer.UnRegisterUpdateHandler(const aName: string);

Var
  Idx : Integer;

begin
  With UpdateHandlers do
    begin
    Idx:=IndexOfName(aName);
    if Idx<>-1 then
      Delete(Idx);
    end;
end;

procedure TFPCustomHttpServer.RegisterHTTP2Handler(const aOnAdopt: TUpgradeConnectionEvent);
begin
  FOnAdoptHTTP2:=aOnAdopt;
end;

procedure TFPCustomHttpServer.UnRegisterHTTP2Handler;
begin
  FOnAdoptHTTP2:=Nil;
end;

{ TFPHTTPConnection }

function TFPHTTPConnection.ResidualBytes: TBytes;
begin
  SetLength(Result,Length(FBuffer));
  if Length(FBuffer)>0 then
    Move(FBuffer[1],Result[0],Length(FBuffer));   // FBuffer is 1-based, TBytes 0-based
end;

function TFPHTTPConnection.NegotiatedProtocol: string;
var
  H : TSocketHandler;
begin
  Result := '';
  if not Assigned(FSocket) then
    Exit;
  H := FSocket.Handler;                         // TSocketStream.Handler (ssockets.pp)
  if H is TSSLSocketHandler then                // cleartext handler => '' (NFR1)
    Result := TSSLSocketHandler(H).GetSelectedALPNProtocol;  // virtual (Story 4.4); OpenSSL override returns negotiated
end;

function TFPHTTPConnection.ReadString : String;

  Procedure FillBuffer;

  Var
    R, lWait : Integer;

  begin
    // Do not block indefinitely while reading a request. If a read time-out is
    // configured and no data arrives within it, either the peer never started a
    // request (an idle/preconnect socket) or it stalled mid-request (slowloris).
    // CanRead uses select(), so it is portable and tells us "no data within timeout"
    // without depending on platform errno values. The two cases are handled below.
    lWait:=ReadWaitTime;
    if (lWait>0) and not FSocket.CanRead(lWait) then
      begin
      // Distinguish an idle connection from a stalled request. If not a single byte
      // of the current request has arrived, the peer opened the connection but sent
      // nothing - typically a browser speculative/preconnect socket. That is normal:
      // return with an empty buffer so ReadString yields '' and the caller closes the
      // connection quietly via the empty-request path. Only a peer that stops *during*
      // a request (slowloris) is a genuine timeout worth raising and logging.
      if not FRequestDataReceived then
        begin
        FBuffer:='';
        Exit;
        end;
      RaiseReadTimeout;
      end;
    SetLength(FBuffer,ReadBufLen);
    r:=FSocket.Read(FBuffer[1],ReadBufLen);
    If r<0 then
      Raise EHTTPServer.Create(SErrReadingSocket);
    if (r<ReadBuflen) then
      SetLength(FBuffer,r);
    if (r>0) and not FRequestDataReceived then
      begin
      FRequestDataReceived:=True;
      if Assigned(Server) and (Server.RequestHeaderTimeout>0) then
        FRequestDeadline:=GetTickCount64+QWord(Server.RequestHeaderTimeout);
      end;
  end;

Var
  CheckLF,Done : Boolean;
  P,L : integer;
  Chunk : String;
  Err : EHTTP;
begin
  Result:='';
  Done:=False;
  CheckLF:=False;
  Repeat
    if Length(FBuffer)=0 then
      FillBuffer;
    if Length(FBuffer)=0 then
      Done:=True
    else if CheckLF then
      begin
      If (FBuffer[1]<>#10) then
        Result:=Result+#13
      else
        begin
        Delete(FBuffer,1,1);
        Done:=True;
        end;
      CheckLF:=False;
      end;
    if not Done then
      begin
      P:=Pos(#13#10,FBuffer);
      If P=0 then
        begin
        L:=Length(FBuffer);
        CheckLF:=FBuffer[L]=#13;
        if CheckLF then
          Chunk:=Copy(FBuffer,1,L-1)
        else
          Chunk:=FBuffer;
        FBuffer:='';
        end
      else
        begin
        Chunk:=Copy(FBuffer,1,P-1);
        Delete(FBuffer,1,P+1);
        Done:=True;
        end;
      // Reject binary / non-HTTP input as soon as it is seen, instead of waiting
      // for a line terminator (or the read time-out) that will never arrive.
      if HasIllegalControlChar(Chunk) then
        Raise EHTTPServer.CreateFmtHelp(SErrInvalidControlChar,[EscapeLogText(Result+Chunk)],400);
      Result:=Result+Chunk;
      end;
    if (Server.MaxLineLength>0) and (Length(Result)>Server.MaxLineLength) then
      begin
      Err:=EHTTP.CreateFmt(SerrRequestHeaderTooLong, [Server.MaxLineLength]);
      Err.StatusCode:=431 ;
      Err.StatusText:='REQUEST HEADER FIELDS TOO LARGE';
      Raise Err;
      end;
  until Done;
end;

procedure TFPHTTPConnection.UnknownHeader(ARequest: TFPHTTPConnectionRequest;
  const AHeader: String);
begin
  // Do nothing
end;

procedure TFPHTTPConnection.HandleRequestError(E: Exception);
begin
  If Assigned(FOnRequestError) then
    try
      FOnRequestError(Self,E);
    except
      On E : exception do
        HandleUnexpectedError(E);
    end
  else if Assigned(Server) and Server.CanLog(hlmError) then
    Server.DoLog(hlmError,SErrorDuringRequest,[E.ClassName,E.Message]);
end;

procedure TFPHTTPConnection.SendErrorResponse(E: Exception);

Var
  lCode,lRead,lTotal : Integer;
  lText,lBody,lResponse : String;
  lEnd : QWord;
  lBuf : Array[0..ReadBufLen-1] of Byte;

begin
  if not (E is EHTTP) or FResponseStarted or IsUpgraded or not Assigned(FSocket) then
    Exit;
  if Assigned(Server) and not Server.SendErrorResponses then
    Exit;
  lCode:=EHTTP(E).StatusCode;
  if (lCode<400) or (lCode>599) then
    Exit;
  FResponseStarted:=True;
  lText:=GetHTTPStatusText(lCode);
  lBody:=IntToStr(lCode)+' '+lText;
  lResponse:='HTTP/1.1 '+lBody+#13#10
            +'Content-Type: text/plain'#13#10
            +'Content-Length: '+IntToStr(Length(lBody))+#13#10
            +'Connection: close'#13#10
            +#13#10
            +lBody;
  try
    FSocket.WriteBuffer(lResponse[1],Length(lResponse));
    fpShutdown(FSocket.Handle,SHUT_WR);
    // Discard remaining request data, at most 64 KB or 1 second, until the client closes
    lTotal:=0;
    lEnd:=GetTickCount64+1000;
    While (lTotal<65536) and (GetTickCount64<lEnd) and FSocket.CanRead(100) do
      begin
      lRead:=FSocket.Read(lBuf,SizeOf(lBuf));
      if lRead<=0 then
        Break;
      Inc(lTotal,lRead);
      end;
  except
    On E2 : Exception do
      if Assigned(Server) and Server.CanLog(hlmError) then
        Server.DoLog(hlmError,SErrSendingErrorResponse,[lCode,E2.ClassName,E2.Message]);
  end;
end;


procedure TFPHTTPConnection.HandleUnexpectedError(E: Exception);
begin
  If Assigned(FOnUnexpectedError) then
    FOnUnexpectedError(Self,E)
  else if Assigned(Server) and Server.CanLog(hlmError) then
     Server.DoLog(hlmError,SErrorDuringRequest,[E.ClassName,E.Message]);
end;

function TFPHTTPConnection.ReadWaitTime: Integer;

var
  lNow : QWord;

begin
  Result:=0;
  if Assigned(Server) then
    Result:=Server.RequestReadTimeout;
  if FRequestDeadline=0 then
    Exit;
  lNow:=GetTickCount64;
  if lNow>=FRequestDeadline then
    RaiseReadTimeout;
  if (Result=0) or (FRequestDeadline-lNow<QWord(Result)) then
    Result:=FRequestDeadline-lNow;
end;


procedure TFPHTTPConnection.RaiseReadTimeout;

begin
  if (FRequestDeadline<>0) and (GetTickCount64>=FRequestDeadline) then
    Raise EHTTPServerTimeout.CreateFmtHelp(SErrRequestDeadline,
            [NetAddrToStr(FSocket.RemoteAddress.sin_addr),ConnectionID],408);
  Raise EHTTPServerTimeout.CreateFmtHelp(SErrRequestReadTimeout,
          [Server.RequestReadTimeout,NetAddrToStr(FSocket.RemoteAddress.sin_addr),ConnectionID],408);
end;


procedure TFPHTTPConnection.SetupSocket;
begin
{$if defined(FreeBSD) or defined(Linux) or defined(Haiku)}
  FSocket.ReadFlags:=MSG_NOSIGNAL;
  FSocket.WriteFlags:=MSG_NOSIGNAL;
{$endif}
  // Reap connections that stall mid-request so they cannot hold a slot indefinitely.
  if Assigned(FServer) and (FServer.RequestReadTimeout>0) then
    FSocket.IOTimeout:=FServer.RequestReadTimeout;
  FIsSocketSetup:=True;
end;

procedure TFPHTTPConnection.SetBusy;
begin
  FBusy:=1;
end;


function TFPHTTPConnection.TryClaim: Boolean;

begin
  Result:=InterlockedCompareExchange(FBusy,1,0)=0;
end;


procedure TFPHTTPConnection.ReleaseClaim;

begin
  InterlockedExchange(FBusy,0);
end;


function TFPHTTPConnection.GetBusy: Boolean;

begin
  Result:=FBusy<>0;
end;

procedure TFPHTTPConnection.InterPretHeader(ARequest: TFPHTTPConnectionRequest;
  const AHeader: String);

  // Content-Length is 1 to 18 decimal digits: no sign, no hex prefix, no Int64 overflow
  Function IsValidLength(const aValue : String) : Boolean;

  Var
    J : Integer;

  begin
    Result:=(aValue<>'') and (Length(aValue)<=18);
    if Result then
      For J:=1 to Length(aValue) do
        if not (aValue[J] in ['0'..'9']) then
          Exit(False);
  end;

Var
  P : Integer;
  N,V : String;

begin
  V:=AHeader;
  P:=Pos(':',V);
  if (P=0) then
    begin
    UnknownHeader(ARequest,Aheader);
    Exit;
    end;
  N:=Copy(V,1,P-1);
  // RFC 9112 5.1: whitespace between field name and colon (or obs-fold) is a 400
  if (N='') or (N[1] in [' ',#9]) or (N[Length(N)] in [' ',#9]) then
    Raise EHTTPServer.CreateFmtHelp(SErrInvalidHeaderName,[EscapeLogText(AHeader)],400);
  Delete(V,1,P);
  V:=Trim(V);
  if SameText(N,HTTPHeaderNames[hhContentLength]) then
    begin
    if not IsValidLength(V) then
      Raise EHTTPServer.CreateFmtHelp(SErrInvalidContentLength,[EscapeLogText(V)],400);
    if ARequest.HeaderIsSet(hhContentLength) and (ARequest.GetHeader(hhContentLength)<>V) then
      Raise EHTTPServer.CreateFmtHelp(SErrConflictingContentLength,
              [EscapeLogText(ARequest.GetHeader(hhContentLength)),EscapeLogText(V)],400);
    end
  else if SameText(N,HTTPHeaderNames[hhTransferEncoding]) then
    begin
    if V='' then
      Raise EHTTPServer.CreateFmtHelp(SErrInvalidTransferEncoding,[''],400);
    // Repeated Transfer-Encoding fields form one comma-separated list
    if ARequest.HeaderIsSet(hhTransferEncoding) then
      V:=ARequest.GetHeader(hhTransferEncoding)+', '+V;
    end;
  ARequest.SetFieldByName(N,V);
end;


procedure TFPHTTPConnection.CheckRequestFraming(ARequest: TFPHTTPConnectionRequest);

Var
  lValue,lLast,lFirst : String;
  P : Integer;

begin
  if not ARequest.HeaderIsSet(hhTransferEncoding) then
    Exit;
  lValue:=ARequest.GetHeader(hhTransferEncoding);
  if ARequest.HttpVersion<>'1.1' then
    Raise EHTTPServer.CreateFmtHelp(SErrTransferEncodingVersion,[EscapeLogText(ARequest.HttpVersion)],400);
  if ARequest.HeaderIsSet(hhContentLength) then
    Raise EHTTPServer.CreateHelp(SErrTransferEncodingWithLength,400);
  P:=Length(lValue);
  While (P>0) and (lValue[P]<>',') do
    Dec(P);
  lLast:=Trim(Copy(lValue,P+1,Length(lValue)-P));
  lFirst:=Trim(Copy(lValue,1,P-1));
  if not SameText(lLast,'chunked') then
    Raise EHTTPServer.CreateFmtHelp(SErrInvalidTransferEncoding,[EscapeLogText(lValue)],400);
  if lFirst<>'' then
    Raise EHTTPServer.CreateFmtHelp(SErrTransferEncodingNotSupported,[EscapeLogText(lValue)],501);
end;


procedure TFPHTTPConnection.ParseStartLine(Request : TFPHTTPConnectionRequest;
  AStartLine : String);

  Function GetNextWord(Var S : String) : string;

  Var
    P : Integer;

  begin
    P:=Pos(' ',S);
    If (P=0) then
      P:=Length(S)+1;
    Result:=Copy(S,1,P-1);
    Delete(S,1,P);
  end;

  // The request line must be printable US-ASCII (space allowed, no control or high bytes).
  Function IsPrintableAscii(const aLine : String) : Boolean;

  Var
    J : Integer;

  begin
    Result:=True;
    For J:=1 to Length(aLine) do
      if (aLine[J]<#32) or (aLine[J]>#126) then
        Exit(False);
  end;

  // The method is a non-empty token of ASCII letters (covers all standard and WebDAV methods).
  Function IsValidMethod(const aMethod : String) : Boolean;

  Var
    J : Integer;

  begin
    Result:=aMethod<>'';
    if Result then
      For J:=1 to Length(aMethod) do
        if not (aMethod[J] in ['A'..'Z','a'..'z']) then
          Exit(False);
  end;

Var
  S,OrigLine : String;
  I : Integer;
  Strict : Boolean;

begin
  if aStartLine='' then
    exit;
  OrigLine:=aStartLine;
  Strict:=(not Assigned(Server)) or Server.StrictASCIIURL;
  // Reject non-HTTP / binary requests up front, before any field is assigned or logged.
  // In strict mode the whole request line (URL included) must be printable US-ASCII.
  if Strict and not IsPrintableAscii(aStartLine) then
    Raise EHTTPServer.CreateFmtHelp(SErrInvalidRequestLine,[EscapeLogText(OrigLine)],400);
  Request.Method:=GetNextWord(AStartLine);
  // The method is always validated, even in non-strict mode.
  if not IsValidMethod(Request.Method) then
    Raise EHTTPServer.CreateFmtHelp(SErrInvalidMethod,[EscapeLogText(OrigLine)],400);
  Request.URL:=GetNextWord(AStartLine);
  S:=Request.URL;
  I:=Pos('?',S);
  if (I>0) then
    S:=Copy(S,1,I-1);
  If (Length(S)>1) and (S[1]<>'/') then
    S:='/'+S
  else if S='/' then
    S:='';
  Request.PathInfo:=S;
  S:=GetNextWord(AStartLine);
  // In non-strict mode the URL was not checked, so validate the HTTP-version token here.
  if (not Strict) and (S<>'') and not IsPrintableAscii(S) then
    Raise EHTTPServer.CreateFmtHelp(SErrInvalidRequestLine,[EscapeLogText(OrigLine)],400);
  If Assigned(Server) and Server.CanLog(hlmRequestStart) then
    Server.DoLog(hlmRequestStart,SRequestStart,[EscapeLogText(Request.ToString)]);
  If (S<>'') and (Pos('HTTP/',S)<>1) then
    begin
    If Assigned(Server) and Server.CanLog(hlmNoHTTPProtocol) then
      Server.DoLog(hlmNoHTTPProtocol,SErrLogMissingProtocol,[EscapeLogText(aStartLine),EscapeLogText(Request.ToString)]);
    Raise EHTTPServer.CreateFmtHelp(SErrMissingProtocol,[EscapeLogText(AStartLine)],400);
    end;
  Delete(S,1,5);
  Request.ProtocolVersion:=trim(S); 
end;

procedure TFPHTTPConnection.ReadRequestContent(
  ARequest: TFPHTTPConnectionRequest);

Var
  L : SizeInt;
  S : TBytes;

begin
  if ARequest.HeaderIsSet(hhTransferEncoding) then
    begin
    ReadChunkedContent(ARequest);
    Exit;
    end;
  S:=[];
  L:=ARequest.ContentLength;
  if (Server.MaxBodySize>0) and (L>Server.MaxBodySize) then
    PayloadTooLarge(SErrPayloadTooLarge);
  If (L>0) then
    begin
    SetLength(S,L);
    ReadBodyBytes(S,0,L,GetTickCount64);
    FRequestDeadline:=0;
    end;
  ARequest.ContentBytes:=S;
end;


procedure TFPHTTPConnection.ReadBodyBytes(var aBytes: TBytes; aOffset, aCount: SizeInt; aStart: QWord);

Var
  lDone,lRead : SizeInt;
  lWait,lGrace,lRate : Integer;
  Err : EHTTPServer;

begin
  lDone:=Length(FBuffer);
  if lDone>aCount then
    lDone:=aCount;
  if lDone>0 then
    begin
    Move(FBuffer[1],aBytes[aOffset],lDone);
    Delete(FBuffer,1,lDone);
    end;
  lGrace:=0;
  lRate:=0;
  if Assigned(Server) then
    begin
    lRate:=Server.RequestBodyMinRate;
    lGrace:=Server.RequestReadTimeout;
    end;
  if lGrace<=0 then
    lGrace:=DefaultRequestReadTimeout;
  lRead:=1;
  While (lDone<aCount) and (lRead>0) do
    begin
    // Deadline for the minimum body rate, counted over the whole body
    if lRate>0 then
      FRequestDeadline:=aStart+QWord(lGrace)+QWord(Int64(aOffset+lDone)*1000 div lRate);
    lWait:=ReadWaitTime;
    if (lWait>0) and not FSocket.CanRead(lWait) then
      RaiseReadTimeout;
    lRead:=FSocket.Read(aBytes[aOffset+lDone],aCount-lDone);
    If lRead<0 then
      Raise EHTTPServer.Create(SErrReadingSocket);
    Inc(lDone,lRead);
    end;
  if lDone<aCount then
    begin
    Err:=EHTTPServer.CreateFmt(SErrIncompleteBody,[aOffset+lDone,aOffset+aCount]);
    Err.StatusCode:=400;
    Err.StatusText:='BAD REQUEST';
    Raise Err;
    end;
end;


// chunk-size [ BWS ";" chunk-ext ]: 1 or more hex digits, at most 15 significant ones
Function ParseChunkSize(const aLine : String) : Int64;

Var
  S : String;
  P,J : Integer;

begin
  S:=aLine;
  P:=Pos(';',S);
  if P>0 then
    SetLength(S,P-1);
  While (S<>'') and (S[Length(S)] in [' ',#9]) do
    SetLength(S,Length(S)-1);
  P:=1;
  While (P<Length(S)) and (S[P]='0') do
    Inc(P);
  if (S='') or (Length(S)-P+1>15) then
    Raise EHTTPServer.CreateFmtHelp(SErrInvalidChunkSize,[EscapeLogText(aLine)],400);
  Result:=0;
  For J:=P to Length(S) do
    case S[J] of
      '0'..'9' : Result:=Result*16+Ord(S[J])-Ord('0');
      'A'..'F' : Result:=Result*16+Ord(S[J])-Ord('A')+10;
      'a'..'f' : Result:=Result*16+Ord(S[J])-Ord('a')+10;
    else
      Raise EHTTPServer.CreateFmtHelp(SErrInvalidChunkSize,[EscapeLogText(aLine)],400);
    end;
end;


function TFPHTTPConnection.ReadBodyData(var aBuffer; aCount: SizeInt; aStart: QWord; aDone: Int64): SizeInt;

Var
  lWait,lGrace,lRate : Integer;

begin
  Result:=Length(FBuffer);
  if Result>0 then
    begin
    if Result>aCount then
      Result:=aCount;
    Move(FBuffer[1],aBuffer,Result);
    Delete(FBuffer,1,Result);
    Exit;
    end;
  lGrace:=0;
  lRate:=0;
  if Assigned(Server) then
    begin
    lRate:=Server.RequestBodyMinRate;
    lGrace:=Server.RequestReadTimeout;
    end;
  if lGrace<=0 then
    lGrace:=DefaultRequestReadTimeout;
  if lRate>0 then
    FRequestDeadline:=aStart+QWord(lGrace)+QWord(aDone*1000 div lRate);
  lWait:=ReadWaitTime;
  if (lWait>0) and not FSocket.CanRead(lWait) then
    RaiseReadTimeout;
  Result:=FSocket.Read(aBuffer,aCount);
  If Result<0 then
    Raise EHTTPServer.Create(SErrReadingSocket);
  if Result=0 then
    Raise EHTTPServer.CreateFmtHelp(SErrBodyConnectionClosed,[aDone],400);
end;


procedure TFPHTTPConnection.ReadChunkedContent(ARequest: TFPHTTPConnectionRequest);

Var
  lBody : TBytes;
  lSize : Int64;
  lTotal : SizeInt;
  lStart : QWord;
  lCount : Integer;

begin
  lBody:=[];
  lTotal:=0;
  lStart:=GetTickCount64;
  Repeat
    lSize:=ParseChunkSize(ReadString);
    if lSize>0 then
      begin
      if (lSize>High(SizeInt)-lTotal)
         or ((Server.MaxBodySize>0) and (lTotal+lSize>Server.MaxBodySize)) then
        PayloadTooLarge(SErrPayloadTooLarge);
      SetLength(lBody,lTotal+lSize);
      ReadBodyBytes(lBody,lTotal,lSize,lStart);
      Inc(lTotal,lSize);
      if ReadString<>'' then
        Raise EHTTPServer.CreateHelp(SErrInvalidChunkEnd,400);
      end;
  Until lSize=0;
  lCount:=0;
  While ReadString<>'' do
    begin
    Inc(lCount);
    if (Server.MaxHeaderCount>0) and (lCount>Server.MaxHeaderCount) then
      Raise EHTTPServer.CreateHelp(SErrTooManyTrailers,400);
    end;
  FRequestDeadline:=0;
  ARequest.SetHeader(hhTransferEncoding,'');
  ARequest.ContentLength:=lTotal;
  ARequest.ContentBytes:=lBody;
end;

function TFPHTTPConnection.ReadRequestHeaders: TFPHTTPConnectionRequest;

Const
  MaxLeadingEmptyLines = 4;

Var
  StartLine,S : String;
  Err : EHTTP;
  Count : integer;
  lHadData : Boolean;

begin
  Result:=Nil;
  // A fresh request starts here: no byte received yet. This lets FillBuffer treat a
  // first-byte read time-out as an idle connection rather than a slowloris stall.
  FRequestDataReceived:=False;
  FRequestDeadline:=0;
  // Empty lines before the request line are skipped (RFC 9112 2.2)
  Count:=0;
  repeat
    lHadData:=FBuffer<>'';
    StartLine:=ReadString;
    Inc(Count);
  until (StartLine<>'') or not (lHadData or FRequestDataReceived) or (Count>MaxLeadingEmptyLines);
  if StartLine='' then
    exit;
  Result:=Server.CreateRequest;
  try
    Server.InitRequest(Result);
    Result.FConnection:=Self;
    ParseStartLine(Result,StartLine);
    Count:=0;
    Repeat
      S:=ReadString;
      if (S<>'') then
        InterPretHeader(Result,S);
      inc(Count);
      if (Server.MaxHeaderCount>0) and (Count>Server.MaxHeaderCount) then
        begin
        Err:=EHTTP.Create('Too many headers');
        Err.StatusCode:=400;
        Err.StatusText:='BAD REQUEST';
        Raise Err;
        end;
    Until (S='');
    CheckRequestFraming(Result);
    FRequestDeadline:=0;
    Result.RemoteAddress :=  NetAddrToStr(FSocket.RemoteAddress.sin_addr);
    Result.ServerPort := FServer.Port;
  except
    FreeAndNil(Result);
    Raise;
  end;
end;

function TFPHTTPConnection.AllowNewRequest: Boolean;
begin
  Result:=not (Busy or IsUpgraded or EmptyDetected);
  Result:=Result and KeepConnections and KeepAlive and (Socket.LastError=0) ;
end;

function TFPHTTPConnection.DataPending(aTimeout: Integer): Boolean;
begin
  Result:=(FBuffer<>'') or Socket.CanRead(aTimeout);
end;

function TFPHTTPConnection.RequestPending: Boolean;
begin
  Result:=(Not IsUpgraded) and DataPending(KeepConnectionIdleTimeout);
end;

constructor TFPHTTPConnection.Create(AServer: TFPCustomHTTPServer;
  ASocket: TSocketStream);
begin
  FIsUpgraded:=False;
  FIsSocketSetup:=False;
  FSocket:=ASocket;
  FServer:=AServer;
  AllocateConnectionID;
end;

destructor TFPHTTPConnection.Destroy;

begin
  If Assigned(FServer) and FServer.CanLog(hlmDisConnect) then
    FServer.DoLog(hlmDisconnect,SClosingConnection,[Self.ConnectionID, NetAddrToStr(FSocket.RemoteAddress.sin_addr)]);
  FreeAndNil(FSocket);
  Inherited;
end;

function TFPHTTPConnection.GetLookupHostNames: Boolean;

begin
  if Assigned(FServer) then
    Result:=FServer.LookupHostNames
  else
    Result:=False;
end;

procedure TFPHTTPConnection.AllocateConnectionID;

begin
  if Assigned(IDAllocator) then
    IDAllocator(FConnectionID);
  if FConnectionID='' then
{$IFDEF CPU64}
    FConnectionID:=IntToStr(InterlockedIncrement64(_ConnectionCount));
{$ELSE}
    FConnectionID:=IntToStr(InterlockedIncrement(_ConnectionCount));
{$ENDIF}
end;

procedure TFPHTTPConnection.DoHandleRequest;

Var
  Req : TFPHTTPConnectionRequest;
  Resp : TFPHTTPConnectionResponse;

begin
  if IsUpgraded then
    exit;
  { HTTP/2 over TLS (ALPN, Story 4.6): when the TLS handshake negotiated 'h2',
    the bytes on the wire are an HTTP/2 connection preface, NOT an HTTP/1.1
    request — adopt the socket BEFORE any HTTP/1.1 parse }
  if Server.CheckHTTP2ALPN(Self) then
    begin
    FSocket:=Nil; 
    FIsUpgraded:=True;
    Exit;
    end;
  FResponseStarted:=False;
  // Read headers.
  Resp:=Nil;
  Req:=ReadRequestHeaders;
  If Req=Nil then
    begin
    If Assigned(Server) and Server.CanLog(hlmEmptyRequest) then
      Server.DoLog(hlmEmptyRequest,SWarnEmptyRequest);
    FKeepAlive:=False;
    FEmptyDetected:=True;
    exit;
    end;
  try
    If Assigned(Server) and Server.CanLog(hlmHeaders) then
      Server.DoLog(hlmHeaders,Req.ToString);
    //set port
    Req.ServerPort := Server.Port;
    // Read content, if any
    If (Req.ContentLength>0) or Req.HeaderIsSet(hhTransferEncoding) then
      begin
      if Server.DoRequestContentStream(Req) then
        Req.FContentStream:=TFPHTTPRequestContentStream.Create(Self,Req)
      else
        ReadRequestContent(Req);
      end;
    Req.InitRequestVars;
    If Server.CheckHTTP2PriorKnowledge(Self,Req) then
      begin
      FSocket:=Nil;  // ownership handed to the H2 layer (similar to websocket)
      FIsUpgraded:=True; // Make sure we don't have a  HTTP/1.1 response / keep-alive / close
      Exit;
      end;
    If Server.CheckUpgrade(Self,Req) then
      begin
      FSocket:=Nil; // Must have been taken over by upgrader
      FIsUpgraded:=True;
      Exit;
      end;
    if KeepConnections then
      begin
      // Read out keep-alive
      FKeepAlive:=Req.HttpVersion='1.1'; // keep-alive is default on HTTP 1.1
      if SameText(Req.GetHeader(hhConnection),'close') then
        FKeepAlive:=False
      else if SameText(Req.GetHeader(hhConnection),'keep-alive') then
        FKeepAlive:=True;
      end;
    // Create Response
    Resp:= Server.CreateResponse(Req);
    Server.InitResponse(Resp);
    // We set the header here now. User can override it when needed.
    if FKeepAlive and (Req.HttpVersion='1.0') and not Resp.HeaderIsSet(hhConnection) then
      Resp.SetHeader(hhConnection,'keep-alive');
    Resp.FConnection:=Self;
    // And dispatch
    if Server.Active then
      Server.HandleRequest(Req,Resp);
    if Assigned(Req) and Assigned(Req.ContentStream) then
      Req.ContentStream.Discard;
    if Assigned(Resp) and (not Resp.ContentSent) then
      Resp.SendContent;
    If Assigned(Server) and Server.CanLog(hlmRequestDone) then
      begin
      if Assigned(Resp) then
        Server.DoLog(hlmRequestDone,SRequestDone,[Resp.ToString])
      else
        Server.DoLog(hlmRequestDone,SRequestDone,['Response was freed']);
      end;
  Finally
    FreeAndNil(Resp);
    FreeAndNil(Req);
  end;
end;

procedure TFPHTTPConnection.DoKeepConnectionIdle;
begin
  if Assigned(FServer) then
    FServer.DoKeepConnectionIdle(Self);
end;

function TFPHTTPConnection.GetKeepConnections: Boolean;
begin
  if Assigned(FServer) then
    Result := FServer.KeepConnections
  else
    Result := False;
end;

function TFPHTTPConnection.GetKeepConnectionIdleTimeout: Integer;
begin
  if Assigned(FServer) then
    Result := FServer.KeepConnectionIdleTimeout
  else
    Result := 0;
  if Result=0 then
    Result := KeepConnectionTimeout; // when there is KeepConnectionTimeout set, limit KeepConnectionIdleTimeout with its value
end;

function TFPHTTPConnection.GetKeepConnectionTimeout: Integer;

begin
  if Assigned(FServer) then
    Result := FServer.KeepConnectionTimeout
  else
    Result := 0;
end;

procedure TFPHTTPConnection.HandleRequest;

begin
  FBusy:=1;
  Try
    if not FIsSocketSetup then
      SetupSocket;
    DoHandleRequest;
  Except
    On E : Exception do
      begin
      FKeepAlive:=False; // don't keep alive connections that failed
      HandleRequestError(E);
      SendErrorResponse(E);
      end;
  end;
  FLastRequestTime:=GetTickCount64;
  ReleaseClaim;
end;


end.

