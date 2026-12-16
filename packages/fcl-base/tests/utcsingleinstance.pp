unit utcSingleInstance;

{ TAdvancedSingleInstance.ServerCheckMessages handles all pending client requests in one call }

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, punit, advancedipc, singleinstance, advancedsingleinstance;

procedure RegisterTests;

implementation

const
  // Message types of the AdvancedSingleInstance protocol
  cMsgCheck = -1;
  cMsgCheckResponse = -2;
  cMsgParams = -3;
  cMsgCustom = 7;

type

  { TRequestRecorder }

  TRequestRecorder = class
  public
    Params: String;
    ParamsCount: Integer;
    CustomCount: Integer;
    CustomType: Integer;
    procedure DoParams(Sender: TBaseSingleInstance; aParams: TStringList);
    procedure DoCustom(Sender: TBaseSingleInstance; MsgID: Integer; MsgType: Integer; MsgData: TStream);
  end;


procedure TRequestRecorder.DoParams(Sender: TBaseSingleInstance; aParams: TStringList);

begin
  Inc(ParamsCount);
  Params:=aParams.DelimitedText;
end;


procedure TRequestRecorder.DoCustom(Sender: TBaseSingleInstance; MsgID: Integer; MsgType: Integer; MsgData: TStream);

begin
  Inc(CustomCount);
  CustomType:=MsgType;
end;


// A single instance with an ID of its own, started as server
function StartServer(aRecorder: TRequestRecorder): TAdvancedSingleInstance;

begin
  Result:=TAdvancedSingleInstance.Create(nil);
  Result.ID:='SI_utcsingleinstance_'+IntToStr(GetProcessID);
  Result.OnServerReceivedParams:=@aRecorder.DoParams;
  Result.OnServerReceivedCustomRequest:=@aRecorder.DoCustom;
  Result.Start;
end;


function TSingleInstance_AllPendingRequests: TTestString;

var
  lRecorder: TRequestRecorder;
  lServer: TAdvancedSingleInstance;
  lClient: TIPCClient;
  lParams, lResponse: TStringStream;
  lCheckID: Integer;
  lMsgType: TMessageType;

begin
  Result:='';
  lRecorder:=TRequestRecorder.Create;
  lServer:=StartServer(lRecorder);
  lClient:=TIPCClient.Create(nil);
  lParams:=TStringStream.Create('first,second');
  lResponse:=TStringStream.Create('');
  try
    AssertTrue('The instance is the server',lServer.IsServer);
    lClient.ServerID:=lServer.ID;
    lCheckID:=lClient.PostRequest(cMsgCheck,nil);
    lClient.PostRequest(cMsgParams,lParams);
    lClient.PostRequest(cMsgCustom,nil);
    lServer.ServerCheckMessages;
    AssertEquals('The parameters are received in the same call',1,lRecorder.ParamsCount);
    AssertEquals('The parameters arrive unchanged','first,second',lRecorder.Params);
    AssertEquals('The custom request is received in the same call',1,lRecorder.CustomCount);
    AssertEquals('The custom request has its type',cMsgCustom,lRecorder.CustomType);
    AssertTrue('The check request is answered in the same call',lClient.PeekResponse(lCheckID,lResponse,lMsgType));
    AssertEquals('The answer is a check response',cMsgCheckResponse,lMsgType);
    lServer.ServerCheckMessages;
    AssertEquals('A second call finds no more parameters',1,lRecorder.ParamsCount);
  finally
    lResponse.Free;
    lParams.Free;
    lClient.Free;
    lServer.Free;
    lRecorder.Free;
  end;
end;


function TSingleInstance_NoPendingRequests: TTestString;

var
  lRecorder: TRequestRecorder;
  lServer: TAdvancedSingleInstance;

begin
  Result:='';
  lRecorder:=TRequestRecorder.Create;
  lServer:=StartServer(lRecorder);
  try
    lServer.ServerCheckMessages;
    AssertEquals('No parameters without requests',0,lRecorder.ParamsCount);
    AssertEquals('No custom request without requests',0,lRecorder.CustomCount);
  finally
    lServer.Free;
    lRecorder.Free;
  end;
end;


procedure RegisterTests;

begin
  AddSuite('TAdvancedSingleInstanceTests');
  AddTest('AllPendingRequests',@TSingleInstance_AllPendingRequests,'TAdvancedSingleInstanceTests');
  AddTest('NoPendingRequests',@TSingleInstance_NoPendingRequests,'TAdvancedSingleInstanceTests');
end;

end.
