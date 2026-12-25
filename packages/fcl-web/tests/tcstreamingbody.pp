{ Tests the body size limits and the collected content of TRequest streaming,
  and TMimeItems.FormSplit on malformed bodies. }
unit tcstreamingbody;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, httpprotocol, httpdefs;

type

  { TStreamRequest }

  TStreamRequest = class(TRequest)
  public
    // Feeds aBody as cssStart, cssData chunks of aChunkSize bytes and cssEnd
    procedure Stream(const aBody: RawByteString; aChunkSize: Integer);
  end;

  { TSplitItems }

  TSplitItems = class(TMimeItems)
  public
    // Calls FormSplit on aBody
    procedure Split(const aBody: RawByteString; const aBoundary: RawByteString);
  end;

  { TTestStreamingBody }

  TTestStreamingBody = class(TTestCase)
  private
    FSaveMaxBodySize: SizeInt;
    FRequest: TStreamRequest;
    procedure AssertTooLarge(const aMsg: String; const aBody: RawByteString; aChunkSize: Integer);
    function MultipartBody(aSize: Integer): RawByteString;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestContentCollected;
    procedure TestContentLengthHintLarger;
    procedure TestContentLengthHintSmaller;
    procedure TestBodyAtMaximum;
    procedure TestChunkAboveMaximum;
    procedure TestContentLengthAboveMaximum;
    procedure TestCumulativeAboveMaximum;
    procedure TestUrlEncodedAboveMaximum;
    procedure TestMultipartAboveMaximum;
    procedure TestMultipartKeepContentsAboveMaximum;
    procedure TestFormSplitNoOpeningBoundary;
    procedure TestFormSplitValid;
  end;

implementation

const
  cBoundary = 'XyZ12';
  CRLF = #13#10;

{ TStreamRequest }

procedure TStreamRequest.Stream(const aBody: RawByteString; aChunkSize: Integer);

var
  lDummy: Byte;
  lPos, lSize: Integer;

begin
  lDummy:=0;
  ProcessStreamingContent(cssStart,lDummy,0);
  lPos:=1;
  while lPos<=Length(aBody) do
    begin
    lSize:=Length(aBody)-lPos+1;
    if lSize>aChunkSize then
      lSize:=aChunkSize;
    ProcessStreamingContent(cssData,aBody[lPos],lSize);
    Inc(lPos,lSize);
    end;
  ProcessStreamingContent(cssEnd,lDummy,0);
end;


{ TSplitItems }

procedure TSplitItems.Split(const aBody: RawByteString; const aBoundary: RawByteString);

var
  lBody: RawByteString;

begin
  lBody:=aBody;
  FormSplit(lBody,aBoundary);
end;


{ TTestStreamingBody }

procedure TTestStreamingBody.SetUp;

begin
  FSaveMaxBodySize:=TRequest.MaxBodySize;
  FRequest:=TStreamRequest.Create;
  FRequest.Method:='POST';
  FRequest.ContentType:='application/octet-stream';
end;


procedure TTestStreamingBody.TearDown;

begin
  TRequest.MaxBodySize:=FSaveMaxBodySize;
  FreeAndNil(FRequest);
end;


procedure TTestStreamingBody.AssertTooLarge(const aMsg: String; const aBody: RawByteString; aChunkSize: Integer);

var
  lCode: Integer;

begin
  lCode:=0;
  try
    FRequest.Stream(aBody,aChunkSize);
  except
    on E: EHTTP do
      lCode:=E.StatusCode;
  end;
  AssertEquals(aMsg,413,lCode);
end;


function TTestStreamingBody.MultipartBody(aSize: Integer): RawByteString;

begin
  Result:='--'+cBoundary+CRLF
    +'Content-Disposition: form-data; name="field"'+CRLF+CRLF
    +StringOfChar('a',aSize)+CRLF
    +'--'+cBoundary+'--'+CRLF;
end;


procedure TTestStreamingBody.TestContentCollected;

var
  lBody: RawByteString;
  i: Integer;

begin
  SetLength(lBody,100000);
  for i:=1 to Length(lBody) do
    lBody[i]:=AnsiChar(i mod 251);
  FRequest.Stream(lBody,777);
  AssertEquals('Collected length',Length(lBody),Length(FRequest.ContentBytes));
  AssertTrue('Collected content',CompareMem(@lBody[1],@FRequest.ContentBytes[0],Length(lBody)));
end;


procedure TTestStreamingBody.TestContentLengthHintLarger;

begin
  FRequest.SetHeader(hhContentLength,'5000');
  FRequest.Stream('abcdef',4);
  AssertEquals('Content is what was received','abcdef',FRequest.Content);
end;


procedure TTestStreamingBody.TestContentLengthHintSmaller;

begin
  FRequest.SetHeader(hhContentLength,'2');
  FRequest.Stream('abcdef',4);
  AssertEquals('Content is what was received','abcdef',FRequest.Content);
end;


procedure TTestStreamingBody.TestBodyAtMaximum;

begin
  TRequest.MaxBodySize:=1000;
  FRequest.SetHeader(hhContentLength,'1000');
  FRequest.Stream(StringOfChar('x',1000),300);
  AssertEquals('Body of exactly MaxBodySize accepted',1000,Length(FRequest.ContentBytes));
end;


procedure TTestStreamingBody.TestChunkAboveMaximum;

begin
  TRequest.MaxBodySize:=1000;
  AssertTooLarge('Single chunk above MaxBodySize',StringOfChar('x',2000),2000);
end;


procedure TTestStreamingBody.TestContentLengthAboveMaximum;

var
  lCode: Integer;
  lDummy: Byte;

begin
  TRequest.MaxBodySize:=1000;
  FRequest.SetHeader(hhContentLength,'50000000');
  lCode:=0;
  lDummy:=0;
  try
    FRequest.ProcessStreamingContent(cssStart,lDummy,0);
  except
    on E: EHTTP do
      lCode:=E.StatusCode;
  end;
  AssertEquals('Content-Length above MaxBodySize rejected at start',413,lCode);
end;


procedure TTestStreamingBody.TestCumulativeAboveMaximum;

begin
  TRequest.MaxBodySize:=1000;
  AssertTooLarge('Chunks below MaxBodySize adding up to more',StringOfChar('x',9990),999);
end;


procedure TTestStreamingBody.TestUrlEncodedAboveMaximum;

begin
  TRequest.MaxBodySize:=1000;
  FRequest.ContentType:='application/x-www-form-urlencoded';
  AssertTooLarge('Url-encoded chunks adding up to more than MaxBodySize','a='+StringOfChar('x',5000),999);
end;


procedure TTestStreamingBody.TestMultipartAboveMaximum;

begin
  TRequest.MaxBodySize:=1000;
  FRequest.ContentType:='multipart/form-data; boundary='+cBoundary;
  AssertTooLarge('Streamed multipart chunks adding up to more than MaxBodySize',MultipartBody(5000),999);
end;


procedure TTestStreamingBody.TestMultipartKeepContentsAboveMaximum;

begin
  TRequest.MaxBodySize:=1000;
  FRequest.KeepFullContents:=True;
  FRequest.ContentType:='multipart/form-data; boundary='+cBoundary;
  AssertTooLarge('Kept multipart chunks adding up to more than MaxBodySize',MultipartBody(5000),999);
end;


procedure TTestStreamingBody.TestFormSplitNoOpeningBoundary;

var
  lItems: TSplitItems;

begin
  lItems:=TSplitItems.Create(MimeItemClass);
  try
    lItems.Split('Content-Disposition: form-data; name="aaaaaaaaaa"'+CRLF+CRLF+'value'+CRLF+'--'+cBoundary+'--'+CRLF,cBoundary);
    AssertEquals('No parts without an opening boundary',0,lItems.Count);
  finally
    lItems.Free;
  end;
end;


procedure TTestStreamingBody.TestFormSplitValid;

var
  lItems: TSplitItems;

begin
  lItems:=TSplitItems.Create(MimeItemClass);
  try
    lItems.Split(MultipartBody(10),cBoundary);
    AssertEquals('One part',1,lItems.Count);
    AssertEquals('Part name','field',lItems[0].Name);
    AssertEquals('Part data',StringOfChar('a',10),lItems[0].Data);
  finally
    lItems.Free;
  end;
end;


initialization
  RegisterTest(TTestStreamingBody);
end.
