{ Tests of URI encoding, parsing, file name conversion and RFC 3986 relative URI resolution in URIParser }
unit utcURIParser;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, punit, URIParser;

// Registers the URIParser suite
procedure RegisterTests;

implementation

type
  TURIPair = record
    Ref, Expected: String;
  end;

const
  cBase = 'http://a/b/c/d;p?q';

  cNormal: array[0..22] of TURIPair = (
    (Ref: 'g:h'; Expected: 'g:h'),
    (Ref: 'g'; Expected: 'http://a/b/c/g'),
    (Ref: './g'; Expected: 'http://a/b/c/g'),
    (Ref: 'g/'; Expected: 'http://a/b/c/g/'),
    (Ref: '/g'; Expected: 'http://a/g'),
    (Ref: '//g'; Expected: 'http://g'),
    (Ref: '?y'; Expected: 'http://a/b/c/d;p?y'),
    (Ref: 'g?y'; Expected: 'http://a/b/c/g?y'),
    (Ref: '#s'; Expected: 'http://a/b/c/d;p?q#s'),
    (Ref: 'g#s'; Expected: 'http://a/b/c/g#s'),
    (Ref: 'g?y#s'; Expected: 'http://a/b/c/g?y#s'),
    (Ref: ';x'; Expected: 'http://a/b/c/;x'),
    (Ref: 'g;x'; Expected: 'http://a/b/c/g;x'),
    (Ref: 'g;x?y#s'; Expected: 'http://a/b/c/g;x?y#s'),
    (Ref: ''; Expected: 'http://a/b/c/d;p?q'),
    (Ref: '.'; Expected: 'http://a/b/c/'),
    (Ref: './'; Expected: 'http://a/b/c/'),
    (Ref: '..'; Expected: 'http://a/b/'),
    (Ref: '../'; Expected: 'http://a/b/'),
    (Ref: '../g'; Expected: 'http://a/b/g'),
    (Ref: '../..'; Expected: 'http://a/'),
    (Ref: '../../'; Expected: 'http://a/'),
    (Ref: '../../g'; Expected: 'http://a/g')
  );

  cAboveRoot: array[0..1] of TURIPair = (
    (Ref: '../../../g'; Expected: 'http://a/g'),
    (Ref: '../../../../g'; Expected: 'http://a/g')
  );

  cIncompleteDots: array[0..5] of TURIPair = (
    (Ref: '/./g'; Expected: 'http://a/g'),
    (Ref: '/../g'; Expected: 'http://a/g'),
    (Ref: 'g.'; Expected: 'http://a/b/c/g.'),
    (Ref: '.g'; Expected: 'http://a/b/c/.g'),
    (Ref: 'g..'; Expected: 'http://a/b/c/g..'),
    (Ref: '..g'; Expected: 'http://a/b/c/..g')
  );

  cNonsensical: array[0..5] of TURIPair = (
    (Ref: './../g'; Expected: 'http://a/b/g'),
    (Ref: './g/.'; Expected: 'http://a/b/c/g/'),
    (Ref: 'g/./h'; Expected: 'http://a/b/c/g/h'),
    (Ref: 'g/../h'; Expected: 'http://a/b/c/h'),
    (Ref: 'g;x=1/./y'; Expected: 'http://a/b/c/g;x=1/y'),
    (Ref: 'g;x=1/../y'; Expected: 'http://a/b/c/y')
  );

  cDotsInQuery: array[0..3] of TURIPair = (
    (Ref: 'g?y/./x'; Expected: 'http://a/b/c/g?y/./x'),
    (Ref: 'g?y/../x'; Expected: 'http://a/b/c/g?y/../x'),
    (Ref: 'g#s/./x'; Expected: 'http://a/b/c/g#s/./x'),
    (Ref: 'g#s/../x'; Expected: 'http://a/b/c/g#s/../x')
  );


{ Resolves each reference of aPairs against cBase and compares with its expected URI }
procedure CheckResolve(const aPairs: array of TURIPair);

var
  i: Integer;
  lResult: String;

begin
  for i:=Low(aPairs) to High(aPairs) do
    begin
    lResult:='';
    ResolveRelativeURI(cBase,aPairs[i].Ref,lResult);
    if not AssertEquals('Resolve "'+aPairs[i].Ref+'"',aPairs[i].Expected,lResult) then
      Exit;
    end;
end;


function TestEncode: TTestString;

var
  lURI: TURI;

begin
  Result:='';
  lURI:=Default(TURI);
  lURI.Protocol:='http';
  lURI.Username:='user';
  lURI.Password:='pass';
  lURI.Host:='localhost';
  lURI.Port:=8080;
  lURI.Path:='/test/dir';
  lURI.Document:='some index.html';
  lURI.Params:='param1=value1&param2=value2';
  lURI.Bookmark:='bookmark';
  lURI.HasAuthority:=True;
  AssertEquals('Encoded URI','http://user:pass@localhost:8080/test/dir/some%20index.html?param1=value1&param2=value2#bookmark',EncodeURI(lURI));
end;


function TestParse: TTestString;

var
  lURI: TURI;

begin
  Result:='';
  lURI:=ParseURI('http://www.lazarus.freepascal.org/main.php');
  AssertEquals('Protocol','http',lURI.Protocol);
  AssertEquals('Username','',lURI.Username);
  AssertEquals('Password','',lURI.Password);
  AssertEquals('Host','www.lazarus.freepascal.org',lURI.Host);
  AssertEquals('Port',0,lURI.Port);
  AssertEquals('Path','/',lURI.Path);
  AssertEquals('Document','main.php',lURI.Document);
  AssertEquals('Params','',lURI.Params);
  AssertEquals('Bookmark','',lURI.Bookmark);
end;


function TestFilenameToURI: TTestString;

const
  D = DirectorySeparator;

begin
  Result:='';
  AssertEquals('Rooted path','file:///a/b/c/d/e.txt',FilenameToURI(D+'a'+D+'b'+D+'c'+D+'d'+D+'e.txt'));
  AssertEquals('Relative path','file:a/b/c.txt',FilenameToURI('a'+D+'b'+D+'c.txt'));
  AssertEquals('Drive letter path','file:///C:/x/y/z.txt',FilenameToURI('C:'+D+'x'+D+'y'+D+'z.txt'));
  AssertEquals('Encoded space','file:///a/my%20file.txt',FilenameToURI(D+'a'+D+'my file.txt'));
  AssertEquals('Space without encoding','file:///a/my file.txt',FilenameToURI(D+'a'+D+'my file.txt',False));
end;


function TestURIToFilename: TTestString;

const
  D = DirectorySeparator;

var
  lName: String;

begin
  Result:='';
  lName:='';
  AssertTrue('Rooted URI converts',URIToFilename('file:///a/b/c/d/e.txt',lName));
  AssertEquals('Rooted URI',D+'a'+D+'b'+D+'c'+D+'d'+D+'e.txt',lName);
  AssertTrue('Drive letter URI converts',URIToFilename('file:///C:/x/y/z.txt',lName));
  AssertEquals('Drive letter URI','C:'+D+'x'+D+'y'+D+'z.txt',lName);
  AssertTrue('Round trip converts',URIToFilename(FilenameToURI(D+'p'+D+'q r'+D+'s.txt'),lName));
  AssertEquals('Round trip',D+'p'+D+'q r'+D+'s.txt',lName);
end;


function TestResolveNormal: TTestString;

begin
  Result:='';
  CheckResolve(cNormal);
end;


function TestResolveAboveRoot: TTestString;

begin
  Result:='';
  CheckResolve(cAboveRoot);
end;


function TestResolveIncompleteDots: TTestString;

begin
  Result:='';
  CheckResolve(cIncompleteDots);
end;


function TestResolveNonsensical: TTestString;

begin
  Result:='';
  CheckResolve(cNonsensical);
end;


function TestResolveDotsInQuery: TTestString;

begin
  Result:='';
  CheckResolve(cDotsInQuery);
end;


procedure RegisterTests;

var
  lSuite: PSuite;

begin
  lSuite:=AddSuite('URIParser');
  AddTest('Encode', @TestEncode, lSuite);
  AddTest('Parse', @TestParse, lSuite);
  AddTest('FilenameToURI', @TestFilenameToURI, lSuite);
  AddTest('URIToFilename', @TestURIToFilename, lSuite);
  AddTest('ResolveNormal', @TestResolveNormal, lSuite);
  AddTest('ResolveAboveRoot', @TestResolveAboveRoot, lSuite);
  AddTest('ResolveIncompleteDots', @TestResolveIncompleteDots, lSuite);
  AddTest('ResolveNonsensical', @TestResolveNonsensical, lSuite);
  AddTest('ResolveDotsInQuery', @TestResolveDotsInQuery, lSuite);
end;


end.
