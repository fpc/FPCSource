{ Tests the generated directory listing of TFPCustomFileModule: links and escaping of the request path. }
unit tcfilemodulelisting;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, httpdefs, fpwebfile;

type

  { TListingTestResponse }

  // Response that sends nothing.
  TListingTestResponse = class(TResponse)
  protected
    procedure DoSendHeaders(aHeaders: TStrings); override;
    procedure DoSendContent; override;
  end;

  { TTestFileModuleListing }

  TTestFileModuleListing = class(TTestCase)
  private
    FRoot: String;
    FSaveAllow: Boolean;
    FCode: Integer;
    procedure WriteFile(const aFileName: String);
    function List(const aPathInfo: String; const aURI: String = ''): String;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestListing;
    procedure TestNamesEncoded;
    procedure TestQuoteInPathEscaped;
    procedure TestQuoteInDirectoryNameEscaped;
    procedure TestAmpersandInPathEscaped;
    procedure TestEncodedPathUnchanged;
    procedure TestBaseWithoutLeadingSlash;
    procedure TestListingDisabled;
    procedure TestLocationRootListing;
    procedure TestLocationRootListingDisabled;
  end;

implementation

const
  cLocation = 'tcfmlist';
  cPayload = 'x"><svg onload=alert(1)>';

{ TListingTestResponse }

procedure TListingTestResponse.DoSendHeaders(aHeaders: TStrings);

begin
end;


procedure TListingTestResponse.DoSendContent;

begin
end;


{ TTestFileModuleListing }

// Create aFileName with a short text.
procedure TTestFileModuleListing.WriteFile(const aFileName: String);

var
  lList: TStringList;

begin
  lList:=TStringList.Create;
  try
    lList.Add('test');
    lList.SaveToFile(aFileName);
  finally
    lList.Free;
  end;
end;


// Request aPathInfo (or aURI when aPathInfo is empty) from the location; return the content, set FCode.
function TTestFileModuleListing.List(const aPathInfo: String; const aURI: String = ''): String;

var
  lModule: TFPCustomFileModule;
  lRequest: TRequest;
  lResponse: TListingTestResponse;

begin
  lModule:=TFPCustomFileModule.CreateNew(nil,0);
  lRequest:=TRequest.Create;
  lResponse:=TListingTestResponse.Create(lRequest);
  try
    lRequest.Method:='GET';
    lRequest.PathInfo:=aPathInfo;
    lRequest.URI:=aURI;
    lModule.BaseURL:=cLocation+'/';
    lModule.HandleRequest(lRequest,lResponse);
    FCode:=lResponse.Code;
    Result:=lResponse.Content;
  finally
    lResponse.Free;
    lRequest.Free;
    lModule.Free;
  end;
end;


procedure TTestFileModuleListing.SetUp;

begin
  FSaveAllow:=TFPCustomFileModule.AllowDirectoryListing;
  TFPCustomFileModule.AllowDirectoryListing:=True;
  FRoot:=ExtractFilePath(ExpandFileName(ParamStr(0)))+'tcfmlist'+PathDelim;
  ForceDirectories(FRoot+'sub'+PathDelim+'child');
  ForceDirectories(FRoot+cPayload);
  WriteFile(FRoot+'sub'+PathDelim+'hello.txt');
  WriteFile(FRoot+'sub'+PathDelim+'a b&c.txt');
  WriteFile(FRoot+cPayload+PathDelim+'inner.txt');
  RegisterFileLocation(cLocation,FRoot);
end;


procedure TTestFileModuleListing.TearDown;

begin
  TFPCustomFileModule.AllowDirectoryListing:=FSaveAllow;
  UnRegisterFileLocation(cLocation);
  DeleteFile(FRoot+'sub'+PathDelim+'hello.txt');
  DeleteFile(FRoot+'sub'+PathDelim+'a b&c.txt');
  DeleteFile(FRoot+cPayload+PathDelim+'inner.txt');
  RemoveDir(FRoot+'sub'+PathDelim+'child');
  RemoveDir(FRoot+'sub');
  RemoveDir(FRoot+cPayload);
  RemoveDir(FRoot);
end;


procedure TTestFileModuleListing.TestListing;

var
  lHTML: String;

begin
  lHTML:=List('/'+cLocation+'/sub/');
  AssertEquals('Status',200,FCode);
  AssertTrue('Parent link',Pos('<a href="../">../</a>',lHTML)>0);
  AssertTrue('Directory link',Pos('<a href="/'+cLocation+'/sub/child/">child/</a>',lHTML)>0);
  AssertTrue('File link',Pos('<a href="/'+cLocation+'/sub/hello.txt">hello.txt</a>',lHTML)>0);
end;


procedure TTestFileModuleListing.TestNamesEncoded;

var
  lHTML: String;

begin
  lHTML:=List('/'+cLocation+'/sub/');
  AssertTrue('Name percent-encoded in the link and HTML-escaped in the text',
    Pos('<a href="/'+cLocation+'/sub/a%20b%26c.txt">a b&amp;c.txt</a>',lHTML)>0);
end;


procedure TTestFileModuleListing.TestQuoteInPathEscaped;

var
  lHTML: String;

begin
  lHTML:=List('/'+cLocation+'/'+cPayload+'/../sub/');
  AssertEquals('Status',200,FCode);
  AssertEquals('No markup from the request path',0,Pos('<svg',lHTML));
  AssertTrue('Request path HTML-escaped in the link',
    Pos('<a href="/'+cLocation+'/x&quot;&gt;&lt;svg onload=alert(1)&gt;/../sub/hello.txt">',lHTML)>0);
end;


procedure TTestFileModuleListing.TestQuoteInDirectoryNameEscaped;

var
  lHTML: String;

begin
  lHTML:=List('/'+cLocation+'/'+cPayload+'/');
  AssertEquals('Status',200,FCode);
  AssertEquals('No markup from the directory name',0,Pos('<svg',lHTML));
  AssertTrue('Directory name HTML-escaped in the link',
    Pos('<a href="/'+cLocation+'/x&quot;&gt;&lt;svg onload=alert(1)&gt;/inner.txt">',lHTML)>0);
end;


procedure TTestFileModuleListing.TestAmpersandInPathEscaped;

var
  lHTML: String;

begin
  lHTML:=List('/'+cLocation+'/&quot;/../sub/');
  AssertEquals('Status',200,FCode);
  AssertTrue('Ampersand in the request path escaped in the link',
    Pos('<a href="/'+cLocation+'/&amp;quot;/../sub/hello.txt">',lHTML)>0);
end;


procedure TTestFileModuleListing.TestEncodedPathUnchanged;

var
  lHTML: String;

begin
  lHTML:=List('/'+cLocation+'/s%75b/');
  AssertEquals('Status',200,FCode);
  AssertTrue('Percent-encoded request path kept in the link',
    Pos('<a href="/'+cLocation+'/s%75b/hello.txt">',lHTML)>0);
end;


procedure TTestFileModuleListing.TestBaseWithoutLeadingSlash;

var
  lHTML: String;

begin
  lHTML:=List('',cLocation+'/sub/');
  AssertEquals('Status',200,FCode);
  AssertTrue('Link starts at the root',Pos('<a href="/'+cLocation+'/sub/hello.txt">',lHTML)>0);
end;


procedure TTestFileModuleListing.TestListingDisabled;

begin
  TFPCustomFileModule.AllowDirectoryListing:=False;
  List('/'+cLocation+'/sub/');
  AssertEquals('No listing when disabled',404,FCode);
end;


procedure TTestFileModuleListing.TestLocationRootListing;

var
  lHTML: String;

begin
  lHTML:=List('/'+cLocation+'/');
  AssertEquals('The location root is listed',200,FCode);
  AssertTrue('Directory link in the root listing',Pos('<a href="/'+cLocation+'/sub/">sub/</a>',lHTML)>0);
end;


procedure TTestFileModuleListing.TestLocationRootListingDisabled;

begin
  TFPCustomFileModule.AllowDirectoryListing:=False;
  List('/'+cLocation+'/');
  AssertEquals('The location root is refused when listing is disabled',400,FCode);
end;


initialization
  RegisterTest(TTestFileModuleListing);
end.
