unit tcgit;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, tsgit;

type

  { TTestRepository }

  // A temporary git repository
  TTestRepository = class
  private
    FDir : String;
    function Git(const aArgs : array of String) : String;
    procedure DeleteDir(const aDir : String);
  public
    // Create an empty repository
    constructor Create;
    // Delete the repository
    destructor Destroy; override;
    // Ignore the test if git is not available
    procedure CheckGit(aTest : TTestCase);
    // Commit exactly the given files and return the abbreviated hash
    function Commit(const aFiles : array of String) : String;
    // Directory of the repository
    property Dir : String read FDir;
  end;

  { TTestGit }

  TTestGit = class(TTestCase)
  private
    FRepo : TTestRepository;
    FSources : TGitSources;
    procedure AssertState(const aFileName : String; aState : TSourceState);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestIsRevision;
    procedure TestState;
    procedure TestInvalidRevision;
    procedure TestNoRepository;
  end;

implementation

uses
  process;

{ TTestRepository }

constructor TTestRepository.Create;

begin
  FDir:=GetTempFileName(GetTempDir(False),'tsgit');
  DeleteFile(FDir);
  if not CreateDir(FDir) then
    raise EInOutError.Create('Cannot create '+FDir);
  Git(['init','-q']);
end;


destructor TTestRepository.Destroy;

begin
  DeleteDir(FDir);
  inherited Destroy;
end;


procedure TTestRepository.DeleteDir(const aDir : String);

var
  lInfo : TSearchRec;
  lName : String;

begin
  if FindFirst(aDir+'/*',faAnyFile or faHidden,lInfo)=0 then
    try
      repeat
        lName:=aDir+'/'+lInfo.Name;
        if (lInfo.Name<>'.') and (lInfo.Name<>'..') then
          if (lInfo.Attr and faDirectory)<>0 then
            DeleteDir(lName)
          else
            begin
            FileSetAttr(lName,0);
            DeleteFile(lName);
            end;
      until FindNext(lInfo)<>0;
    finally
      FindClose(lInfo);
    end;
  RemoveDir(aDir);
end;


function TTestRepository.Git(const aArgs : array of String) : String;

var
  lArgs : TStringArray;
  lArg : String;

begin
  lArgs:=['-c','user.name=test','-c','user.email=test@localhost','-c','commit.gpgsign=false'];
  for lArg in aArgs do
    lArgs:=Concat(lArgs,[lArg]);
  Result:='';
  if RunCommandInDir(FDir,'git',lArgs,Result) then
    Result:=Trim(Result)
  else
    Result:='';
end;


procedure TTestRepository.CheckGit(aTest : TTestCase);

begin
  if Git(['--version'])='' then
    aTest.Ignore('git is not available');
end;


function TTestRepository.Commit(const aFiles : array of String) : String;

var
  lFile : String;

begin
  Git(['rm','-r','-q','--ignore-unmatch','.']);
  for lFile in aFiles do
    begin
    ForceDirectories(ExtractFilePath(FDir+'/'+lFile));
    with TStringList.Create do
      try
        Add(lFile);
        SaveToFile(FDir+'/'+lFile);
      finally
        Free;
      end;
    end;
  Git(['add','.']);
  Git(['commit','-q','-m','test']);
  Result:=Git(['log','-1','--format=%h']);
end;

{ TTestGit }

procedure TTestGit.SetUp;

begin
  inherited SetUp;
  FRepo:=TTestRepository.Create;
  FSources:=TGitSources.Create(FRepo.Dir);
end;


procedure TTestGit.TearDown;

begin
  FreeAndNil(FSources);
  FreeAndNil(FRepo);
  inherited TearDown;
end;


procedure TTestGit.AssertState(const aFileName : String; aState : TSourceState);

begin
  AssertEquals('State of '+aFileName,Ord(aState),Ord(FSources.GetState(aFileName)));
end;


procedure TTestGit.TestIsRevision;

begin
  AssertTrue('Abbreviated hash',IsGitRevision('913b378a83'));
  AssertTrue('Full hash',IsGitRevision('5ab1691c4a33834035ac81c3289e2802f5261375'));
  AssertFalse('Empty',IsGitRevision(''));
  AssertFalse('Svn revision',IsGitRevision('49513'));
  AssertFalse('Svn revision with changes',IsGitRevision('49510:49513M'));
  AssertFalse('Option',IsGitRevision('--output=x'));
  AssertFalse('Branch',IsGitRevision('fixes_3_2'));
end;


procedure TTestGit.TestState;

var
  lFirst,lSecond,lError : String;

begin
  FRepo.CheckGit(Self);
  lFirst:=FRepo.Commit(['tests/a.pp','tests/test/b '#$C3#$A9'.pp','rtl/tests/c.pp']);
  lSecond:=FRepo.Commit(['tests/d.pp','rtl/tests/e.pp']);
  AssertState('tests/a.pp',ssUnknown);
  AssertTrue('First revision of tests',FSources.LoadDir('tests',lFirst,lError));
  AssertState('tests/a.pp',ssPresent);
  AssertState('tests/test/b '#$C3#$A9'.pp',ssPresent);
  AssertState('tests/test',ssMissing);
  AssertState('tests/d.pp',ssMissing);
  AssertState('tests/../rtl/tests/e.pp',ssUnknown);
  AssertTrue('Second revision of rtl',FSources.LoadDir('rtl',lSecond,lError));
  AssertState('tests/../rtl/tests/e.pp',ssPresent);
  AssertState('tests/../rtl/tests/c.pp',ssMissing);
  AssertState('../../a.pp',ssUnknown);
end;


procedure TTestGit.TestInvalidRevision;

var
  lRevision,lError : String;

begin
  FRepo.CheckGit(Self);
  lRevision:=FRepo.Commit(['tests/a.pp']);
  AssertFalse('Svn revision',FSources.LoadDir('tests','49513',lError));
  AssertEquals('Message for svn revision','not a git revision',lError);
  AssertFalse('Unknown revision',FSources.LoadDir('tests','1234567',lError));
  AssertTrue('Message for unknown revision',lError<>'');
  AssertFalse('Unknown directory',FSources.LoadDir('rtl',lRevision,lError));
  AssertEquals('Message for unknown directory','no files found',lError);
  AssertState('tests/a.pp',ssUnknown);
  AssertState('rtl/a.pp',ssUnknown);
end;


procedure TTestGit.TestNoRepository;

var
  lError : String;

begin
  FreeAndNil(FSources);
  FSources:=TGitSources.Create(FRepo.Dir+'/none');
  AssertFalse('No repository',FSources.LoadDir('tests','1234567',lError));
  AssertTrue('Message',lError<>'');
end;


initialization
  RegisterTest(TTestGit);
end.
