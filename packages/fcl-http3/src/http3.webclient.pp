{
  This file is part of the Free Component Library.
  HTTP/3 implementation of TAbstractWebClient: TFPHTTPWebClient creating TFPHTTP3Client objects.
  See the file COPYING.FPC, included in this distribution, for details about the copyright.
}
unit Http3.WebClient;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, FpWeb.Http.Client, FpWeb.Client.Http, Http3.Client;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, fphttpclient, fphttpwebclient, Http3.Client;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Web client sending https requests over HTTP/3; all its requests share one connection pool.
  TFPHTTP3WebClient = class(TFPHTTPWebClient)
  private
    FPool: TH3ClientPool;
    FDiscovery: TH3Discovery;
    FEnableEarlyData: Boolean;
  protected
    function CreateHTTPClient: TFPHTTPClient; override;
  public
    constructor Create(AOwner: TComponent); override;
    // Closes the connections of the pool.
    destructor Destroy; override;
    // Connections and caches shared by the requests.
    property Pool: TH3ClientPool read FPool;
  published
    // When requests use HTTP/3.
    property Discovery: TH3Discovery read FDiscovery write FDiscovery default h3dAuto;
    // Sends GET, HEAD and OPTIONS requests as 0-RTT data on resumed connections.
    property EnableEarlyData: Boolean read FEnableEarlyData write FEnableEarlyData default False;
  end;

implementation

constructor TFPHTTP3WebClient.Create(AOwner: TComponent);

begin
  inherited Create(AOwner);
  FPool:=TH3ClientPool.Create;
  FDiscovery:=h3dAuto;
end;


destructor TFPHTTP3WebClient.Destroy;

begin
  inherited Destroy;
  FPool.Free;
end;


function TFPHTTP3WebClient.CreateHTTPClient: TFPHTTPClient;

var
  lClient: TFPHTTP3Client;

begin
  lClient:=TFPHTTP3Client.Create(Self);
  lClient.Pool:=FPool;
  lClient.Discovery:=FDiscovery;
  lClient.EnableEarlyData:=FEnableEarlyData;
  Result:=lClient;
end;


end.
