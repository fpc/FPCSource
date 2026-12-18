{ Web client answering from a script of queued responses and recording the requests it receives. }
unit scriptedwebclient;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpwebclient;

Type
  EScriptedTransport = Class(Exception);

  { TScriptedWebClient }

  TScriptedWebClient = Class(TAbstractWebClient)
  private
    FStatuses: array of Integer;
    FBodies: TStringList;
    FHeaders: TStringList;
    FNext: Integer;
    FRequests: TStringList;
    FRequestBodies: TStringList;
    FRequestHeaders: TStringList;
  Protected
    {$IF FPC_FULLVERSION >= 30301}
    Function DoCreateRequest(aIsAsync : Boolean; const aRequestID : String): TWebClientRequest; override;
    {$ELSE}
    Function DoCreateRequest: TWebClientRequest; override;
    {$ENDIF}
    Function DoHTTPMethod(Const aMethod, aURL : String; aRequest : TWebClientRequest) : TWebClientResponse; override;
  Public
    Constructor Create(aOwner : TComponent); override;
    Destructor Destroy; override;
    // Queues an answer; status 0 makes the request fail with EScriptedTransport. aHeaders are "Name: value" lines.
    Procedure Enqueue(aStatus : Integer; const aBody : String; const aHeaders : array of String);
    // Number of queued answers not used yet.
    Function Pending : Integer;
    // "METHOD URL" of every request received.
    Property Requests : TStringList Read FRequests;
    // Body of every request received.
    Property RequestBodies : TStringList Read FRequestBodies;
    // Headers of every request received, one CRLF-separated text per request.
    Property RequestHeaders : TStringList Read FRequestHeaders;
  end;

implementation

Type

  { TScriptedResponse }

  TScriptedResponse = Class(TWebClientResponse)
  private
    FStatus: Integer;
  Protected
    Function GetStatusCode : Integer; override;
  end;


function TScriptedResponse.GetStatusCode: Integer;

begin
  Result:=FStatus;
end;


{ TScriptedWebClient }

constructor TScriptedWebClient.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FBodies:=TStringList.Create;
  FHeaders:=TStringList.Create;
  FRequests:=TStringList.Create;
  FRequestBodies:=TStringList.Create;
  FRequestHeaders:=TStringList.Create;
end;


destructor TScriptedWebClient.Destroy;

begin
  FRequestHeaders.Free;
  FRequestBodies.Free;
  FRequests.Free;
  FHeaders.Free;
  FBodies.Free;
  inherited Destroy;
end;


procedure TScriptedWebClient.Enqueue(aStatus: Integer; const aBody: String; const aHeaders: array of String);

var
  lIndex: Integer;
  lText: String;
begin
  SetLength(FStatuses,Length(FStatuses)+1);
  FStatuses[High(FStatuses)]:=aStatus;
  FBodies.Add(aBody);
  lText:='';
  for lIndex:=0 to High(aHeaders) do
    lText:=lText+aHeaders[lIndex]+#13#10;
  FHeaders.Add(lText);
end;


function TScriptedWebClient.Pending: Integer;

begin
  Result:=Length(FStatuses)-FNext;
end;


{$IF FPC_FULLVERSION >= 30301}
function TScriptedWebClient.DoCreateRequest(aIsAsync: Boolean; const aRequestID: String): TWebClientRequest;

begin
  Result:=TWebClientRequest.Create(aIsAsync,aRequestID);
end;
{$ELSE}
function TScriptedWebClient.DoCreateRequest: TWebClientRequest;

begin
  Result:=TWebClientRequest.Create;
end;
{$ENDIF}


function TScriptedWebClient.DoHTTPMethod(const aMethod, aURL: String; aRequest: TWebClientRequest): TWebClientResponse;

var
  lBody: String;
  lResponse: TScriptedResponse;
begin
  FRequests.Add(aMethod+' '+aURL);
  FRequestHeaders.Add(aRequest.Headers.Text);
  lBody:='';
  if aRequest.Content.Size>0 then
    begin
    SetLength(lBody,aRequest.Content.Size);
    aRequest.Content.Position:=0;
    aRequest.Content.ReadBuffer(lBody[1],Length(lBody));
    end;
  FRequestBodies.Add(lBody);
  if FNext>High(FStatuses) then
    Raise EScriptedTransport.CreateFmt('No scripted answer for %s %s',[aMethod,aURL]);
  Inc(FNext);
  if FStatuses[FNext-1]=0 then
    Raise EScriptedTransport.Create('Connection refused');
  lResponse:=TScriptedResponse.Create(aRequest);
  lResponse.FStatus:=FStatuses[FNext-1];
  lResponse.Headers.Text:=FHeaders[FNext-1];
  lBody:=FBodies[FNext-1];
  if lBody<>'' then
    lResponse.Content.WriteBuffer(lBody[1],Length(lBody));
  Result:=lResponse;
end;

end.
