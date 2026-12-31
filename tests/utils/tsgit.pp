{
    This file is part of the Free Pascal test suite.
    Looks up the files of a revision in a git repository.
    See the file COPYING.FPC, included in this distribution.
 **********************************************************************}
unit tsgit;

{$mode objfpc}
{$h+}

interface

uses
  classes, sysutils, generics.collections;

type
  // ssUnknown: the files of the directory were not loaded
  TSourceState = (ssUnknown,ssPresent,ssMissing);

  { TGitSources }

  // Files in the top level directories of a repository. Each directory can have its own revision
  TGitSources = class
  private type
    TFileSet = specialize THashSet<String>;
  private
    FGitDir : String;
    FDirs : TFileSet;
    FFiles : TFileSet;
  public
    // Create a list without files for a repository, this can be a bare repository
    constructor Create(const aGitDir : String);
    // Free the list
    destructor Destroy; override;
    // Load the files in a top level directory. Returns False with a message if the revision cannot be used
    function LoadDir(const aDir, aRevision : String; out aError : String) : Boolean;
    // State of a file, the name is relative to the root of the repository and can contain ../
    function GetState(const aFileName : String) : TSourceState;
  end;

// True if the text is an abbreviated or full git commit hash. Numbers of a svn revision are too short
function IsGitRevision(const aRevision : String) : Boolean;

implementation

uses
  process;

const
  MinHashLength = 7;
  MaxHashLength = 40;


function IsGitRevision(const aRevision : String) : Boolean;

var
  C : Char;

begin
  Result:=(Length(aRevision)>=MinHashLength) and (Length(aRevision)<=MaxHashLength);
  if Result then
    for C in aRevision do
      if not (C in ['0'..'9','a'..'f']) then
        exit(False);
end;


// Remove the . and .. parts from a file name
function NormalizeFileName(const aFileName : String) : String;

var
  lPart : String;

begin
  Result:='';
  for lPart in aFileName.Split(['/']) do
    case lPart of
      '','.' : ;
      '..' : Result:=Copy(Result,1,Result.LastIndexOf('/'));
    else
      if Result<>'' then
        Result:=Result+'/';
      Result:=Result+lPart;
    end;
end;

{ TGitSources }

constructor TGitSources.Create(const aGitDir : String);

begin
  FGitDir:=aGitDir;
  FDirs:=TFileSet.Create;
  FFiles:=TFileSet.Create;
end;


destructor TGitSources.Destroy;

begin
  FDirs.Free;
  FFiles.Free;
  inherited Destroy;
end;


function TGitSources.LoadDir(const aDir, aRevision : String; out aError : String) : Boolean;

var
  lProcess : TProcess;
  lOutput,lFile : String;
  lExitStatus : Integer;

begin
  Result:=False;
  aError:='';
  if not IsGitRevision(aRevision) then
    begin
    aError:='not a git revision';
    exit;
    end;
  lExitStatus:=-1;
  lOutput:='';
  lProcess:=TProcess.Create(Nil);
  try
    lProcess.Executable:='git';
    lProcess.Parameters.AddStrings(['-C',FGitDir,'ls-tree','-r','-z','--name-only','--full-tree',aRevision+'^{commit}','--',aDir]);
    lProcess.Options:=[poNoConsole];
    try
      Result:=(lProcess.RunCommandLoop(lOutput,aError,lExitStatus)=0) and (lExitStatus=0) and (lOutput<>'');
    except
      on E : EProcess do
        aError:=E.Message;
    end;
  finally
    lProcess.Free;
  end;
  aError:=Trim(aError);
  if not Result then
    begin
    if aError='' then
      aError:='no files found';
    exit;
    end;
  for lFile in lOutput.Split([#0]) do
    if lFile<>'' then
      FFiles.Add(lFile);
  FDirs.Add(aDir);
end;


function TGitSources.GetState(const aFileName : String) : TSourceState;

var
  lName : String;

begin
  lName:=NormalizeFileName(aFileName);
  if not FDirs.Contains(Copy(lName,1,Pos('/',lName)-1)) then
    Result:=ssUnknown
  else if FFiles.Contains(lName) then
    Result:=ssPresent
  else
    Result:=ssMissing;
end;

end.
