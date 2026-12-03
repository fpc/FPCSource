unit tcrecompile;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, tstppuutils;

type

  { TTestRecompile }

  TTestRecompile = class(TTestCase)
  private
    FCompiled: TStringList;
    FIncPath: string;
    FMainSrc: string;
    FOptionUr: boolean;
    FOutDir: string;
    FPP: string;
    FStep: string;
    FUnitPath: string;
    FExtraOption: string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    procedure CleanOutputDir; overload;
    procedure CleanOutputDir(Dir: string); overload;
    procedure Compile;
    procedure CompileFails(const ExpectedError: string); // the compile must fail with this error and without a crash of the compiler
    procedure CheckCompiled(const Must: TStringArray; const Optional: TStringArray = []);
    procedure TouchFile(const aFilename: string);
    procedure MakeDateDiffer(const File1, File2: string);
    procedure MakeDateSame(const File1, File2: string);
    property PP: string read FPP write FPP;
    property UnitPath: string read FUnitPath write FUnitPath;
    property IncPath: string read FIncPath write FIncPath;
    property OutDir: string read FOutDir write FOutDir;
    property ExtraOption: string read FExtraOption write FExtraOption; // one more compiler option for the next compiles
    property MainSrc: string read FMainSrc write FMainSrc;
    property Compiled: TStringList read FCompiled write FCompiled;
    property OptionUr: boolean read FOptionUr write FOptionUr;
    property Step: string read FStep write FStep;
  public
    constructor Create; override;
    procedure GetCompiler;
    procedure CheckCompiler;
  published
    // simple
    procedure TestSystemPPUNotFound;
    procedure TestTwoUnits; // 2 units, recompile first
    procedure TestChangeLeaf1; // prog->ant->bird, change bird, recompile ant as well
    procedure TestChangeInner1; // prog->ant->bird, change ant, keep bird.ppu
    procedure TestPrgVariant; // loading implicit variant ppu after parsing program
    procedure TestUnitVariant; // loading implicit variant ppu after parsing unit

    // cycles
    procedure TestCycle2_ChangeB; // prog->ant->bird, bird.impl->ant, change bird, same crc
    procedure TestCycle3_ChangeC; // prog->ant->bird->cat, cat.impl->ant, change cat same crc
    procedure TestCycle3_ChangeC_Intf; // prog->ant->bird->cat, cat.impl->ant, change cat interface crc
    procedure TestCycleImpl3_ChangeC; // prog->ant.impl->bird.impl->cat, cat.impl->ant, change cat
    procedure TestCycle2_ChangeB_CRC; // prog->ant->bird, bird.impl->ant, change bird crc
    procedure TestCycle22_ChangeC_CRC; // prog->ant->bird->cat, bird.impl->ant, cat.impl->bird, change cat crc
    procedure TestCycle32_ChangeC_CRC; // prog->ant->bird->cat, bird.impl->ant, cat.impl->bird+ant, change cat crc
    procedure TestBug41457; // two cycles of size 2 and 3
    procedure TestPrgNameClash1; // prg name clash with unit
    procedure TestReloadClass; // loaded class parameters and inline bodies after dependency reload
    procedure TestReloadClassIs; // "is" on a loaded subclass after its parent unit is recompiled
    procedure TestCycle_ErrorInInline; // prg->u2->u0, a unit of a cycle waiting to be finished gets an error in an inline function
    procedure TestCycle_ReloadSpecialization; // prg->ant+bird, ant.impl->bird, bird specializes a generic of ant, change bird
    procedure TestCycle_ReloadClassRef; // prg->ant+bird, ant.impl->bird, bird calls a class method of ant, change inline body in bird
    procedure TestCycle_PpuWaitsCrc; // prg->ant+bird+cat, ant.impl->cat, cat->bird->ant, ant specializes a generic of cat, change ant
    procedure TestReloadWaitGeneric1; // reload of a parsed unit waiting for the impl of a generic
    procedure TestReloadWaitGeneric2; // unit waits for the generic of a ppu waiting for the unit's crc

    // -Ur Generate release unit files (never automatically recompile ppu)
    procedure TestUr_ignoreinclude1; // ant->bird, change bird.inc
    procedure TestUr_newmainsrc1; // ant->bird, change bird.pas
    procedure TestUr_cycle2; //  ant->bird, bird.impl->ant
    procedure TestUr_CycleGeneric; // prg->u0, a unit compiled without -Ur in a cycle of -Ur units changes its implementation
    procedure TestUr_pkg1; // pkg2 uses pkg1, pk1 changes

    // positions in a loaded ppu
    procedure TestMacroInclude1; // ant's first include file is named "Macro a.inc", prg reports declarations in it

    // resources
    procedure TestResourceLFM1; // ToDo: prg->ant, ant has {$R *.lfm}, touch lfm

    // inline
    procedure TestInline1; // ant->bird->cat, cat inline body changes
    procedure TestChangeInlineBody; // prog+1 unit plus a package of 2 units, change of inline body

    // inline modifier in implementation (not in interface)
    procedure TestImplInline1; // 2 units, cycle, impl inline
    procedure TestImplInline2; // program + 2 units cycle, impl inline
    procedure TestImplInline_Bug41291; // program plus 3 cycles
    procedure TestImplInline3; // program + 2 units cycle, impl inline, implementation changed

    // inherited
    procedure TestAncestor_ChangeInheritedMethod; // changing inherited method in an indirectly used unit
    // ToDo: TestAncestor_ChangeInheritedMethodParamType; // changing inherited method para type in an indirectly used unit
    //         the indirect_crc does not yet support this. 16th Feb 2026

    // generics
    procedure TestGeneric_ChangeC; // change generic implementation of a specialization
    procedure TestGeneric_IndirectUses; // TODO: specialization of an inherited class in an indirectly used unit
    procedure TestGeneric_Cycle1; // prg->ant->bird, bird.impl->ant, TAnt->TBird
    procedure TestGeneric_Cycle2; // prg->ant.impl->bird, bird.impl->ant, TAnt->TBird
    procedure TestCycleHelperReresolve1; // prg->u0..u4, a unit with a class helper is loaded from ppu and re-resolved, change u3
    procedure TestCycleHelperExtdefs1; // prg->u3, u3 declares a class helper and is recompiled while another unit of the cycle waits, change u3
    procedure TestCycleHelperReadd1; // prg->u6->u1->u0, u0 declares a class helper used by u1 and is recompiled while u1 waits, change u1
    procedure TestCycleHelperOrder1; // prg->u6->u1->u0+uh, u0 and uh declare helpers for the same class, u0 is recompiled while u1 waits, change u1
    procedure TestCycle_ErrorAfterReset; // prg->u7->u1, a unit waiting to be finished is recompiled and the recompile stops with an error
    procedure TestCycle_PendingSpecialization; // prg->u7->u0, units with pending specializations of generics of a recompiled unit are reloaded
    procedure TestCycle_GenericUnitRecompiledTwice; // prg->u8->u6->u0, a unit waiting for the generic bodies of a unit which is recompiled again
    procedure TestCycle_ReloadDebugInfo; // prg->u7->u0, debug info of a reloaded unit: local vars with types of a recompiled unit
  end;


implementation


{ TTestRecompile }

procedure TTestRecompile.SetUp;
begin
  inherited SetUp;
  UnitPath:='';
  ExtraOption:='';
  IncPath:='';
  OutDir:='';
  MainSrc:='';
  OptionUr:=false;
  Compiled:=TStringList.Create;
end;

procedure TTestRecompile.TearDown;
begin
  FreeAndNil(FCompiled);
  inherited TearDown;
end;

procedure TTestRecompile.CleanOutputDir;
begin
  CleanOutputDir(OutDir);
end;

procedure TTestRecompile.CleanOutputDir(Dir: string);
var
  Info: TRawByteSearchRec;
  Filename: String;
  r: LongInt;
begin
  if Dir='' then
    Fail('TTestRecompile.CleanOutputDir: missing Dir');
  if Dir[length(Dir)]=PathDelim then
    Delete(Dir,length(Dir),1);

  if not DirectoryExists(Dir) then
    if not CreateDir(Dir) then
      Fail('unable to create output directory "'+Dir+'"');

  writeln('CleanOutputDir ',Dir);
  r:=FindFirst(Dir+PathDelim+AllFilesMask,faAnyFile,Info);
  try
    if r<>0 then exit;
    repeat
      case Info.Name of
      '','.','..': continue;
      end;
      if faDirectory and Info.Attr>0 then
        continue; // keep directories
      if Info.Name[1]='.' then
        continue; // keep hidden files
      case lowercase(ExtractFileExt(Info.Name)) of
      '.txt': continue; // keep txt files
      end;

      Filename:=Dir+PathDelim+Info.Name;
      if not DeleteFile(Filename) then
        Fail('unable to delete "'+Filename+'"');
    until FindNext(Info)<>0;
  finally
    FindClose(Info);
  end;
end;

procedure TTestRecompile.Compile;
var
  Params, Lines: TStringList;
  i: Integer;
  Line, Filename: String;
begin
  Compiled.Clear;
  if UnitPath='' then
    Fail('missing UnitPath, Step='+Step);

  if OutDir='' then
    Fail('missing OutDir, Step='+Step);
  if not DirectoryExists(OutDir) then
    Fail('OutDir not found "'+OutDir+'", Step='+Step);

  if MainSrc='' then
    Fail('missing MainSrc, Step='+Step);
  if not FileExists(MainSrc) then
    Fail('main src file not found "'+MainSrc+'", Step='+Step);

  Lines:=nil;
  Params:=TStringList.Create;
  try
    Params.Add('-Fu'+UnitPath);
    if IncPath>'' then
      Params.Add('-Fi'+IncPath);
    Params.Add('-FE'+OutDir);
    if OptionUr then
      Params.Add('-Ur');
    if ExtraOption>'' then
      Params.Add(ExtraOption);
    Params.Add(MainSrc);
    if not RunTool(PP,Params,'',false,true,Lines) then
      Fail('compile failed, Step='+Step);

    for i:=0 to Lines.Count-1 do
    begin
      Line:=Lines[i];
      if LeftStr(Line,length('Compiling '))='Compiling ' then
      begin
        Filename:=copy(Line,length('Compiling ')+1,length(Line));
        writeln('Compiling ',Filename);
        Filename:=ExtractFileName(Filename);
        if Compiled.IndexOf(Filename)<0 then
          Compiled.Add(Filename);
      end;
    end;
  finally
    Lines.Free;
    Params.Free;
  end;
end;

procedure TTestRecompile.CompileFails(const ExpectedError: string);
var
  Params, Lines: TStringList;
begin
  Params:=TStringList.Create;
  Lines:=nil;
  try
    Params.Add('-Fu'+UnitPath);
    Params.Add('-FE'+OutDir);
    Params.Add(MainSrc);
    if RunTool(PP,Params,'',false,true,Lines) then
      Fail('compile did not fail, Step='+Step);
    if Pos(ExpectedError,Lines.Text)=0 then
      Fail('missing error "'+ExpectedError+'", Step='+Step);
    if (Pos('exception',Lines.Text)>0) or (Pos('Internal error',Lines.Text)>0) then
      Fail('the compiler crashed, Step='+Step);
  finally
    Lines.Free;
    Params.Free;
  end;
end;

procedure TTestRecompile.CheckCompiled(const Must: TStringArray; const Optional: TStringArray);
var
  i, j: Integer;
begin
  // check that all Must are compiled
  for i:=0 to length(Must)-1 do
    if (Compiled=nil) or (Compiled.IndexOf(Must[i])<0) then
      Fail('missing compiling "'+Must[i]+'", Step='+Step);

  // check that only Must and Optional are compiled
  for i:=0 to Compiled.Count-1 do
  begin
    j:=length(Must)-1;
    while (j>=0) and (Must[j]<>Compiled[i]) do dec(j);
    if j>=0 then continue;
    j:=length(Optional)-1;
    while (j>=0) and (Optional[j]<>Compiled[i]) do dec(j);
    if j<0 then
      Fail('unexpected compiling "'+Compiled[i]+'", Step='+Step);
  end;
end;

procedure TTestRecompile.TouchFile(const aFilename: string);
var
  Age1: Int64;
begin
  Age1:=FileAge(aFilename);
  if Age1<0 then
    Fail('file not found "'+aFilename+'"');
  FileSetDate(aFilename,Age1+2);
end;

procedure TTestRecompile.MakeDateDiffer(const File1, File2: string);
var
  Age1, Age2: Int64;
begin
  Age1:=FileAge(File1);
  if Age1<0 then
    Fail('file not found "'+File1+'"');
  Age2:=FileAge(File2);
  if Age2<0 then
    Fail('file not found "'+File2+'"');
  if Age1<>Age2 then exit;
  FileSetDate(File2,Age2-2);
end;

procedure TTestRecompile.MakeDateSame(const File1, File2: string);
var
  Age1, Age2: Int64;
begin
  Age1:=FileAge(File1);
  if Age1<0 then
    Fail('file not found "'+File1+'"');
  Age2:=FileAge(File2);
  if Age2<0 then
    Fail('file not found "'+File2+'"');
  if Age1=Age2 then exit;
  FileSetDate(File2,Age1);
end;

constructor TTestRecompile.Create;
begin
  inherited Create;

  GetCompiler;
end;

procedure TTestRecompile.GetCompiler;
begin
  PP:=GetEnvironmentVariable(String('TEST_FPC'));
  if PP='' then
    PP:=GetEnvironmentVariable(String('PP'));
  if not FileExists(PP) then
    PP:=ExeSearch(PP,'');

  if PP<>'' then
  begin
    CheckCompiler;
    exit;
  end;

  raise Exception.Create('I need environment var "TEST_FPC" or "PP"');
end;

procedure TTestRecompile.CheckCompiler;

  procedure E(Msg: string);
  begin
    writeln('TTestRecompile.CheckCompiler: '+Msg);
    raise Exception.Create('TTestRecompile.CheckCompiler: '+Msg);
  end;

begin
  if PP='' then
    E('missing compiler');
  if not FileIsExecutable(PP) then
    E('compiler not executable: "'+PP+'"');
end;

procedure TTestRecompile.TestSystemPPUNotFound;
var
  Params, Lines: TStringList;
begin
  UnitPath:='twounits';
  OutDir:='twounits'+PathDelim+'ppus';
  MainSrc:='twounits'+PathDelim+'tppu_twounits_ant.pas';
  Step:='First compile';

  Params:=TStringList.Create;
  Lines:=nil;
  try
    Params.Add('-n');
    Params.Add('-Fu'+UnitPath);
    Params.Add('-FE'+OutDir);
    Params.Add('-FE'+OutDir);
    Params.Add(MainSrc);
    if RunTool(PP,Params,'',false,false,Lines) then
      Fail('compile succeeded without system.ppu');
  finally
    Lines.Free;
    Params.Free;
  end;
end;

procedure TTestRecompile.TestTwoUnits;
begin
  UnitPath:='twounits';
  OutDir:='twounits'+PathDelim+'ppus';
  MainSrc:='twounits'+PathDelim+'tppu_twounits_ant.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['tppu_twounits_ant.pas','tppu_twounits_bird.pas']);

  Step:='Second compile';
  Compile;
  // the bird ppu does not depend on ant, so it is kept
  CheckCompiled(['tppu_twounits_ant.pas']);
end;

procedure TTestRecompile.TestChangeLeaf1;
// prog->ant->bird, change bird
var
  Dir: String;
begin
  Dir:='changeleaf1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'changeleaf1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'changeleaf1_bird.pas',
    Dir+PathDelim+'src2'+PathDelim+'changeleaf1_bird.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['changeleaf1_prg.pas','changeleaf1_ant.pas','changeleaf1_bird.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, bird changed
  CheckCompiled(['changeleaf1_prg.pas','changeleaf1_bird.pas']);
end;

procedure TTestRecompile.TestChangeInner1;
// prog->ant->bird, change ant
var
  Dir: String;
begin
  Dir:='changeinner1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'changeinner1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'changeinner1_ant.pas',
    Dir+PathDelim+'src2'+PathDelim+'changeinner1_ant.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['changeinner1_prg.pas','changeinner1_ant.pas','changeinner1_bird.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, ant changed, bird is kept
  CheckCompiled(['changeinner1_prg.pas','changeinner1_ant.pas']);
end;

procedure TTestRecompile.TestPrgVariant;
// prog->ant->bird, prg name clash with bird
var
  Dir: String;
begin
  Dir:='prgvariant1';
  UnitPath:=Dir;
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'prgvariant1.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['prgvariant1.pas']);
end;

procedure TTestRecompile.TestUnitVariant;
// prog->ant->bird, prg name clash with bird
var
  Dir: String;
begin
  Dir:='unitvariant1';
  UnitPath:=Dir;
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'unitvariant1.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['unitvariant1.pas']);
end;

procedure TTestRecompile.TestPrgNameClash1;
// prog->ant->bird, prg name clash with bird
var
  Dir: String;
begin
  Dir:='prgnameclash1';
  UnitPath:=Dir;
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'prgnameclash1_prg.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['prgnameclash1_prg.pas','prgnameclash1_ant.pas','prgnameclash1_bird.pas']);

  Step:='Second compile';
  Compile;
  // the main src is always compiled
  CheckCompiled(['prgnameclash1_prg.pas']);
end;

procedure TTestRecompile.TestUr_ignoreinclude1;
// ant->bird, change bird.inc
var
  Dir: String;
begin
  Dir:='ur_ignoreinclude1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'ur_ignoreinclude1_ant.pas';
  OptionUr:=true;

  // compile with src1, having bird.pas
  Step:='First compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  IncPath:=Dir+PathDelim+'src1';
  CleanOutputDir;
  Compile;
  CheckCompiled(['ur_ignoreinclude1_ant.pas','ur_ignoreinclude1_bird.pas']);

  // compile again, no bird.pas in unitpath and changed bird.inc in path
  Step:='Second compile';
  UnitPath:=Dir;
  IncPath:=Dir+PathDelim+'src2';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'ur_ignoreinclude1_bird.inc',
    Dir+PathDelim+'src2'+PathDelim+'ur_ignoreinclude1_bird.inc');
  Compile;
  // the main src is always compiled, bird.inc changed, but is ignored due to -Ur and no bird.pas in path
  CheckCompiled(['ur_ignoreinclude1_ant.pas']);
end;

procedure TTestRecompile.TestUr_newmainsrc1;
// ant->bird, change bird.inc
var
  Dir: String;
begin
  Dir:='ur_newmainsrc1';
  MainSrc:=Dir+PathDelim+'ur_newmainsrc1_ant.pas';
  OptionUr:=true;

  // compile with src1/bird.pas and create ppus1/bird.ppu
  Step:='First compile';
  OutDir:=Dir+PathDelim+'ppus1';
  UnitPath:=Dir+PathDelim+'src1';
  CleanOutputDir;
  Compile;
  CheckCompiled(['ur_newmainsrc1_ant.pas','ur_newmainsrc1_bird.pas']);

  // compile with src2/bird.pp and ppus1 in unitpath and create ppus2/bird.ppu
  Step:='Second compile';
  OutDir:=Dir+PathDelim+'ppus2';
  UnitPath:=Dir+PathDelim+'src2'+';'+Dir+PathDelim+'ppus1';
  CleanOutputDir;
  Compile;
  // the main src is always compiled, main source of bird changed from bird.pas to bird.pp
  CheckCompiled(['ur_newmainsrc1_ant.pas','ur_newmainsrc1_bird.pp']);
end;

procedure TTestRecompile.TestUr_cycle2;
// ant->bird, bird.impl->ant
var
  Dir: String;
begin
  Dir:='ur_cycle2';
  UnitPath:=Dir;
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'ur_cycle2_ant.pas';
  OptionUr:=true;

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['ur_cycle2_ant.pas','ur_cycle2_bird.pas']);

  Step:='Second compile, only ant';
  Compile;
  // the main src is always compiled, bird is kept even though it is part of the cycle
  CheckCompiled(['ur_cycle2_ant.pas']);

  Step:='Third compile, only bird';
  MainSrc:=Dir+PathDelim+'ur_cycle2_bird.pas';
  Compile;
  // the main src is always compiled, ant is kept even though it is part of the cycle
  CheckCompiled(['ur_cycle2_bird.pas']);
end;

procedure TTestRecompile.TestUr_pkg1;
// pkg2 uses pkg1, pk1 changes
var
  Dir, Pkg1Dir, Pkg2Dir: String;
begin
  OptionUr:=true;
  Dir:='ur_pkg1'+PathDelim;
  Pkg1Dir:=Dir+'pkg1'+PathDelim;
  Pkg2Dir:=Dir+'pkg2'+PathDelim;

  Step:='Step 1: compile pkg1 with src1';
  MainSrc:=Pkg1Dir+'src1'+PathDelim+'ur_pkg1_ant.pas';
  UnitPath:=Pkg1Dir+'src1';
  OutDir:=Pkg1Dir+'ppus';
  CleanOutputDir;
  Compile;
  CheckCompiled(['ur_pkg1_ant.pas']);

  Step:='Step 2: first compile of pkg2';
  MainSrc:=Pkg2Dir+'ur_pkg1_bird.pas';
  UnitPath:=Pkg1Dir+'ppus'+';'+Pkg2Dir;
  OutDir:=Pkg2Dir+'ppus';
  CleanOutputDir;
  Compile;
  CheckCompiled(['ur_pkg1_bird.pas','ur_pkg1_cat.pas']);

  Step:='Step 3: compile pkg1 with src2';
  MainSrc:=Pkg1Dir+'src2'+PathDelim+'ur_pkg1_ant.pas';
  UnitPath:=Pkg1Dir+'src2';
  OutDir:=Pkg1Dir+'ppus';
  Compile;
  CheckCompiled(['ur_pkg1_ant.pas']);

  Step:='Step 4: second compile of pkg2';
  MainSrc:=Pkg2Dir+'ur_pkg1_bird.pas';
  UnitPath:=Pkg1Dir+'ppus'+';'+Pkg2Dir;
  OutDir:=Pkg2Dir+'ppus';
  Compile;
  // the main src bird is always compiled,
  // cat must be recompiled because cat.pas is available and used ant.ppu changed
  CheckCompiled(['ur_pkg1_bird.pas','ur_pkg1_cat.pas']);
end;

procedure TTestRecompile.TestMacroInclude1;
// ant declares the overloads of P in two include files, the first named
// "Macro a.inc". prg calls P wrongly, so the compiler lists both declarations
// with their positions, which it takes from ant's ppu.
var
  Dir, Line: String;
  Params, Lines: TStringList;
  i: Integer;
  FoundA, FoundB: Boolean;
begin
  Dir:='macroinclude1';
  OutDir:=Dir+PathDelim+'ppus';
  CleanOutputDir;

  // compiled in its own directory, ant stores its include files without a path
  Step:='Compile ant';
  Lines:=nil;
  Params:=TStringList.Create;
  try
    Params.Add('-FEppus');
    Params.Add('macroinclude1_ant.pas');
    if not RunTool(ExpandFileName(PP),Params,Dir,false,true,Lines) then
      Fail('compile failed, Step='+Step);
  finally
    Lines.Free;
    Params.Free;
  end;

  Step:='Compile prg';
  Lines:=nil;
  Params:=TStringList.Create;
  try
    Params.Add('-vh');
    Params.Add('-Fu'+OutDir);
    Params.Add('-FE'+OutDir);
    Params.Add(Dir+PathDelim+'macroinclude1_prg.pas');
    if RunTool(PP,Params,'',false,false,Lines) then
      Fail('compile succeeded, Step='+Step);
    FoundA:=false;
    FoundB:=false;
    for i:=0 to Lines.Count-1 do
    begin
      Line:=Lines[i];
      if (LeftStr(Line,length('Compiling '))='Compiling ')
          and (ExtractFileName(copy(Line,length('Compiling ')+1,length(Line)))='macroinclude1_ant.pas') then
        Fail('ant was compiled again instead of read from its ppu, Step='+Step);
      if Pos('Found declaration',Line)>0 then
      begin
        writeln(Line);
        if (Pos('Macro a.inc(2,11)',Line)>0) and (Pos('P(LongInt)',Line)>0) then
          FoundA:=true;
        if (Pos('macroinclude1_b.inc(3,11)',Line)>0) and (Pos('ShortString',Line)>0) then
          FoundB:=true;
      end;
    end;
    if not FoundA then
      Fail('P(LongInt) not reported at "Macro a.inc(2,11)", Step='+Step);
    if not FoundB then
      Fail('P(const ShortString) not reported at "macroinclude1_b.inc(3,11)", Step='+Step);
  finally
    Lines.Free;
    Params.Free;
  end;
end;

procedure TTestRecompile.TestResourceLFM1;
// prg->ant, ant has {$R *.lfm}, touch lfm
var
  Dir: String;
begin
  exit; // ToDo

  Dir:='reslfm1';
  UnitPath:=Dir;
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'reslfm1_prg.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['reslfm1_prg.pas','reslfm1_ant.pas'],['reslfm1_prg.or']);

  Step:='Second compile';
  Compile;
  // nothing changed, ant.ppu is kept
  CheckCompiled(['reslfm1_prg.pas'],['reslfm1_prg.or']);

  Step:='Third compile';
  TouchFile(Dir+PathDelim+'reslfm1_ant.lfm');
  Compile;
  // the lfm changed, so ant must be recompiled
  CheckCompiled(['reslfm1_prg.pas','reslfm1_ant.pas'],['reslfm1_prg.or']);
end;

procedure TTestRecompile.TestCycle2_ChangeB;
// prog->ant->bird, bird.impl->ant, change bird same crc
var
  Dir: String;
begin
  Dir:='cycle2_changeb';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle2_changeb_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle2_changeb_bird.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle2_changeb_bird.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle2_changeb_prg.pas','cycle2_changeb_ant.pas','cycle2_changeb_bird.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, bird changed same crc, so ant is kept
  CheckCompiled(['cycle2_changeb_prg.pas','cycle2_changeb_bird.pas']);
end;

procedure TTestRecompile.TestReloadClass;
// child->base, base.impl->control, control->base+child. Changing control's
// interface recompiles base after child.ppu has already resolved TBase.
var
  Dir: String;
begin
  Dir:='reloadclass';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'reloadclass_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'reloadclass_control.pas',
    Dir+PathDelim+'src2'+PathDelim+'reloadclass_control.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['reloadclass_prg.pas','reloadclass_base.pas',
    'reloadclass_child.pas','reloadclass_control.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // child's own CRC is unchanged, so reload its references without recompiling.
  CheckCompiled(['reloadclass_prg.pas','reloadclass_base.pas','reloadclass_control.pas']);
end;

procedure TTestRecompile.TestReloadClassIs;
// child defines TChild = class(TBase). Changing control recompiles base.
// child.ppu stays loaded, so "Value is TChild" must see the new TBase.
var
  Dir: String;
begin
  Dir:='reloadclassis';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'isprg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'iscontrol.pas',
    Dir+PathDelim+'src2'+PathDelim+'iscontrol.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['isprg.pas','isbase.pas','ischild.pas','iscontrol.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  CheckCompiled(['isprg.pas','isbase.pas','iscontrol.pas']);
end;

procedure TTestRecompile.TestReloadWaitGeneric1;
// ant.impl->bird, bird.impl->ant, ant specializes a generic of bird. ant has been parsed
// and waits for the implementation of bird.ppu, while the crc change of ant recompiles bird.
var
  Dir: String;
begin
  Dir:='reloadwaitgen1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'reloadwaitgen1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'reloadwaitgen1_ant.pas',
    Dir+PathDelim+'src2'+PathDelim+'reloadwaitgen1_ant.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['reloadwaitgen1_prg.pas','reloadwaitgen1_ant.pas','reloadwaitgen1_bird.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  CheckCompiled(['reloadwaitgen1_prg.pas','reloadwaitgen1_ant.pas','reloadwaitgen1_bird.pas']);
end;

procedure TTestRecompile.TestReloadWaitGeneric2;
// bird->cat, cat.impl->ant, ant.impl->bird, bird specializes a generic of cat. bird waits for
// the implementation of cat.ppu, which waits indirectly (by ant) for the crc of bird.
var
  Dir: String;
begin
  Dir:='reloadwaitgen2';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'reloadwaitgen2_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'reloadwaitgen2_bird.pas',
    Dir+PathDelim+'src2'+PathDelim+'reloadwaitgen2_bird.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['reloadwaitgen2_prg.pas','reloadwaitgen2_ant.pas','reloadwaitgen2_bird.pas','reloadwaitgen2_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  CheckCompiled(['reloadwaitgen2_prg.pas','reloadwaitgen2_ant.pas','reloadwaitgen2_bird.pas','reloadwaitgen2_cat.pas']);
end;

procedure TTestRecompile.TestCycle3_ChangeC;
// prog->ant->bird->cat, cat.impl->ant, change cat same crc
var
  Dir: String;
begin
  Dir:='cycle3_changec';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle3_changec_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle3_changec_cat.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle3_changec_cat.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle3_changec_prg.pas','cycle3_changec_ant.pas','cycle3_changec_bird.pas','cycle3_changec_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, cat changed but not crc,
  CheckCompiled(['cycle3_changec_prg.pas','cycle3_changec_cat.pas']);
end;

procedure TTestRecompile.TestCycle3_ChangeC_Intf;
// prog->ant->bird->cat, cat.impl->ant, change cat interface crc
var
  Dir: String;
begin
  Dir:='cycle3_changec_intf';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle3_changec_intf_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle3_changec_intf_cat.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle3_changec_intf_cat.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle3_changec_intf_prg.pas','cycle3_changec_intf_ant.pas',
    'cycle3_changec_intf_bird.pas','cycle3_changec_intf_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, cat changed interface crc, so bird must be recompiled
  CheckCompiled(['cycle3_changec_intf_prg.pas','cycle3_changec_intf_bird.pas','cycle3_changec_intf_cat.pas']);
end;

procedure TTestRecompile.TestCycleImpl3_ChangeC;
// prog->ant.impl->bird.impl->cat, cat.impl->ant, change cat impl
var
  Dir: String;
begin
  Dir:='cycleimpl3_changec';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycleimpl3_changec_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycleimpl3_changec_cat.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycleimpl3_changec_cat.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycleimpl3_changec_prg.pas','cycleimpl3_changec_ant.pas','cycleimpl3_changec_bird.pas','cycleimpl3_changec_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, cat changed but same crc
  CheckCompiled(['cycleimpl3_changec_prg.pas','cycleimpl3_changec_cat.pas']);
end;

procedure TTestRecompile.TestCycle2_ChangeB_CRC;
// prog->ant->bird, bird.impl->ant, change bird
var
  Dir: String;
begin
  Dir:='cycle2_changeb_crc';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle2_changeb_crc_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle2_changeb_crc_bird.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle2_changeb_crc_bird.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle2_changeb_crc_prg.pas','cycle2_changeb_crc_ant.pas','cycle2_changeb_crc_bird.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, bird's crc changed, so ant must be recompiled as well
  CheckCompiled(['cycle2_changeb_crc_prg.pas','cycle2_changeb_crc_ant.pas','cycle2_changeb_crc_bird.pas']);
end;

procedure TTestRecompile.TestCycle22_ChangeC_CRC;
// prog->ant->bird->cat, bird.impl->ant, cat.impl->bird, change cat crc
var
  Dir: String;
begin
  Dir:='cycle22_changec';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle22_changec_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle22_changec_cat.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle22_changec_cat.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle22_changec_prg.pas','cycle22_changec_ant.pas',
                 'cycle22_changec_bird.pas','cycle22_changec_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, cat changed crc, so bird must be recompiled same crc,
  // so ant is kept
  CheckCompiled(['cycle22_changec_prg.pas',
                 'cycle22_changec_bird.pas','cycle22_changec_cat.pas']);
end;

procedure TTestRecompile.TestCycle32_ChangeC_CRC;
// prog->ant->bird->cat, bird.impl->ant, cat.impl->bird+ant, change cat crc
var
  Dir: String;
begin
  Dir:='cycle32_changec';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle32_changec_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle32_changec_cat.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle32_changec_cat.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle32_changec_prg.pas','cycle32_changec_ant.pas',
                 'cycle32_changec_bird.pas','cycle32_changec_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, cat changed crc, so bird must be recompiled same crc,
  // so ant either needs a reload or a recompile
  CheckCompiled(['cycle32_changec_prg.pas','cycle32_changec_ant.pas',
                 'cycle32_changec_bird.pas','cycle32_changec_cat.pas']);
end;

procedure TTestRecompile.TestChangeInlineBody;
var
  ProgDir, PkgDir, PkgOutDir: String;
begin
  // unit elk uses an inline function of unit bird
  // elk belongs to the program, bird to the package, so they are compiled separately
  // when the inline body of bird changes, the elk.ppu must be rebuilt too

  ProgDir:='changeinlinebody'+PathDelim;
  PkgDir:=ProgDir+'pkg';
  PkgOutDir:=PkgDir+PathDelim+'lib';
  MakeDateDiffer(
    ProgDir+'original'+PathDelim+'testcib_bird.pas',
    ProgDir+'changed'+PathDelim+'testcib_bird.pas');

  // compile package containing testcib_ant.pas and testcib_bird.pas
  Step:='Compile original package';
  UnitPath:=PkgDir+';'+ProgDir+'original';
  OutDir:=PkgOutDir;
  MainSrc:=PkgDir+PathDelim+'testcib_ant.pas';
  CleanOutputDir;
  Compile;
  CheckCompiled(['testcib_ant.pas','testcib_bird.pas']);

  // compile program
  Step:='Compile program with original package ppus';
  UnitPath:=ProgDir+';'+PkgOutDir;
  OutDir:=ProgDir+'lib';
  MainSrc:=ProgDir+'testcib_prog.pas';
  CleanOutputDir;
  Compile;
  CheckCompiled(['testcib_prog.pas','testcib_elk.pas']);

  // recompile package with changed testcib_bird.pas
  Step:='Compile changed package';
  UnitPath:=PkgDir+';'+ProgDir+'changed';
  OutDir:=PkgOutDir;
  MainSrc:=PkgDir+PathDelim+'testcib_ant.pas';
  Compile;
  CheckCompiled(['testcib_ant.pas','testcib_bird.pas']);

  // recompile program
  Step:='Compile program with changed package ppus';
  UnitPath:=ProgDir+';'+PkgOutDir;
  OutDir:=ProgDir+'lib';
  MainSrc:=ProgDir+'testcib_prog.pas';
  Compile;
  CheckCompiled(['testcib_prog.pas','testcib_elk.pas']);
end;

procedure TTestRecompile.TestBug41457;
// ant: intf->bird
// bird: intf->seagull,eagle, impl->ant
// seagull: impl->bird
// eagle: intf->hawk
// hawk: impl->bird
begin
  UnitPath:='bug41457';
  OutDir:=UnitPath+PathDelim+'ppus';
  MainSrc:=UnitPath+PathDelim+'bug41457_ant.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['bug41457_ant.pas',
    'bug41457_bird.pas',
    'bug41457_eagle.pas',
    'bug41457_hawk.pas',
    'bug41457_seagull.pas']);

  Step:='Second compile';
  Compile;
  CheckCompiled(['bug41457_ant.pas']);
end;

procedure TTestRecompile.TestInline1;
// ant->bird->cat, cat inline body changes
var
  Dir: String;
begin
  Dir:='inline1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'inline1_ant.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'inline1_cat.pas',
    Dir+PathDelim+'src2'+PathDelim+'inline1_cat.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['inline1_ant.pas','inline1_bird.pas','inline1_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, ant impl changed, so bird is also compiled
  CheckCompiled(['inline1_ant.pas','inline1_bird.pas','inline1_cat.pas']);
end;

procedure TTestRecompile.TestImplInline1;
// unit ant uses bird
// unit bird impl uses ant and has a function with inline modifier in implementation
begin
  UnitPath:='implinline1';
  OutDir:='implinline1'+PathDelim+'ppus';
  MainSrc:='implinline1'+PathDelim+'implinline1_ant.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['implinline1_ant.pas','implinline1_bird.pas']);

  Step:='Second compile';
  Compile;
  // the main src is always compiled
  CheckCompiled(['implinline1_ant.pas']);
end;

procedure TTestRecompile.TestImplInline2;
// prg uses ant
// unit ant uses bird
// unit bird impl uses ant and has a function with inline modifier in implementation
begin
  UnitPath:='implinline2';
  OutDir:='implinline2'+PathDelim+'ppus';
  MainSrc:='implinline2'+PathDelim+'implinline2_prg.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['implinline2_prg.pas','implinline2_ant.pas','implinline2_bird.pas']);

  Step:='Second compile';
  Compile;
  // the main src is always compiled, the two ppus of ant and bird are kept
  CheckCompiled(['implinline2_prg.pas']);
end;

procedure TTestRecompile.TestImplInline_Bug41291;
begin
  UnitPath:='bug41291';
  OutDir:='bug41291'+PathDelim+'ppus';
  MainSrc:='bug41291'+PathDelim+'bug41291_app.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['bug41291_app.pas','bug41291_mclasses.pas','bug41291_mseapplication.pas',
    'bug41291_mseclasses.pas','bug41291_mseeditglob.pas','bug41291_mseifiglob.pas']);

  Step:='Second compile';
  Compile;
  // the main src is always compiled, the other ppus are kept
  CheckCompiled(['bug41291_app.pas']);
end;

procedure TTestRecompile.TestImplInline3;
var
  Dir: String;
begin
  Dir:='implinline3';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'implinline3_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'implinline3_ant.pas',
    Dir+PathDelim+'src2'+PathDelim+'implinline3_ant.pas');
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'implinline3_bird.pas',
    Dir+PathDelim+'src2'+PathDelim+'implinline3_bird.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['implinline3_prg.pas','implinline3_ant.pas','implinline3_bird.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, and the ant impl changed, so bird is also compiled
  CheckCompiled(['implinline3_prg.pas','implinline3_ant.pas','implinline3_bird.pas']);
end;

procedure TTestRecompile.TestAncestor_ChangeInheritedMethod;
// ant->bird->cat->eagle, change method in eagle used by bird
var
  Dir: String;
begin
  Dir:='ancestorchange1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'ancestorchange1_ant.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'ancestorchange1_eagle.pas',
    Dir+PathDelim+'src2'+PathDelim+'ancestorchange1_eagle.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['ancestorchange1_ant.pas','ancestorchange1_bird.pas','ancestorchange1_cat.pas',
    'ancestorchange1_eagle.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, cat intf class TCat changed, so bird and ant are recompiled
  CheckCompiled(['ancestorchange1_ant.pas','ancestorchange1_bird.pas','ancestorchange1_cat.pas',
    'ancestorchange1_eagle.pas']);
end;

procedure TTestRecompile.TestGeneric_ChangeC;
// ant->bird->cat, bird specializes cat, change the generic implementation of cat
var
  Dir: String;
begin
  Dir:='generic_changec';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'generic_changec_ant.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'generic_changec_cat.pas',
    Dir+PathDelim+'src2'+PathDelim+'generic_changec_cat.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['generic_changec_ant.pas','generic_changec_bird.pas','generic_changec_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, cat impl of the generic changed, so specialization in bird changed
  CheckCompiled(['generic_changec_ant.pas','generic_changec_bird.pas','generic_changec_cat.pas']);
end;

procedure TTestRecompile.TestGeneric_IndirectUses;
// prog->ant.impl->bird->cat, ant specializes cat, change the generic func of cat
var
  Dir: String;
begin
  exit;

  Dir:='generic_indirectuses';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'generic_indirectuses_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'generic_indirectuses_cat.pas',
    Dir+PathDelim+'src2'+PathDelim+'generic_indirectuses_cat.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['generic_indirectuses_prg.pas','generic_indirectuses_ant.pas',
     'generic_indirectuses_bird.pas','generic_indirectuses_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, cat impl of the generic changed, so specialization in ant changed
  CheckCompiled(['generic_indirectuses_prg.pas','generic_indirectuses_ant.pas','generic_indirectuses_cat.pas']);
end;

procedure TTestRecompile.TestGeneric_Cycle1;
// prg->ant->bird, bird.impl->ant, TAnt->TBird
var
  Dir: String;
begin
  Dir:='generic_cycle1';
  UnitPath:=Dir;
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'generic_cycle1_prg.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['generic_cycle1_prg.pas','generic_cycle1_ant.pas','generic_cycle1_bird.pas']);

  Step:='Second compile';
  Compile;
  // the main src is always compiled
  CheckCompiled(['generic_cycle1_prg.pas']);
end;

procedure TTestRecompile.TestGeneric_Cycle2;
// prg->ant.impl->bird, bird.impl->ant, TAnt->TBird
var
  Dir: String;
begin
  Dir:='generic_cycle1';
  UnitPath:=Dir;
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'generic_cycle1_prg.pas';

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['generic_cycle1_prg.pas','generic_cycle1_ant.pas','generic_cycle1_bird.pas']);

  Step:='Second compile';
  Compile;
  // the main src is always compiled
  CheckCompiled(['generic_cycle1_prg.pas']);
end;

procedure TTestRecompile.TestCycle_ErrorInInline;
// Any CPU and options. m->u2->u0, u0 (implementation uses u1, u2) gets an error in the body of its inline
// function and is compiled while the other units of the cycle are loaded from ppu files; a unit of the cycle
// has to be recompiled then. The derefs that are built for u0 before that (CRASH-001) must not be built after
// an error: the inline tree contains error defs (internal error 2024011501).
var
  Dir: String;
begin
  Dir:='cycle_errinline1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_errinline1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_errinline1_u0.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_errinline1_u0.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  CompileFails('nosuchident');

  Step:='Third compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  Compile;
end;

procedure TTestRecompile.TestCycle_ReloadSpecialization;
// prg->ant+bird, ant.impl->bird, bird.intf->ant, bird specializes a generic of ant, change bird.
// Recompiling ant must not leave bird with pointers to the freed defs of the old ant: bird has the
// specialization in its implementation (static) symtable, its derefs must exist before ant is recompiled.
// The compiler used the freed generic def (internal error 2016090204 or access violation) when writing
// bird.ppu. Any CPU and options. A use after free: reproducible for sure with a compiler built with -gh
// and run with HEAPTRC=keepreleased (freed memory is poisoned).
var
  Dir: String;
begin
  Dir:='cycle_reload_spec1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_reload_spec1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_reload_spec1_bird.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_reload_spec1_bird.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle_reload_spec1_prg.pas','cycle_reload_spec1_ant.pas','cycle_reload_spec1_bird.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, bird changed, so ant must be recompiled as well
  CheckCompiled(['cycle_reload_spec1_prg.pas','cycle_reload_spec1_ant.pas','cycle_reload_spec1_bird.pas']);

  Step:='Third compile';
  Compile;
  // the main src is always compiled
  CheckCompiled(['cycle_reload_spec1_prg.pas']);
end;

procedure TTestRecompile.TestCycle_ReloadClassRef;
// prg->ant+bird, ant.impl->bird, bird.intf->ant, bird calls a class method of ant (TAnt.InstanceSize),
// change the body of the inline function of bird.
// The list of created class types of bird (wpo info) must be re-resolved when ant is recompiled,
// also if no wpo feedback file is generated; else bird.ppu is written with the freed class def of the old ant
// (internal error 2016090204 or access violation). Any CPU and options. A use after free: reproducible for sure
// with a compiler built with -gh and run with HEAPTRC=keepreleased (freed memory is poisoned).
var
  Dir: String;
begin
  Dir:='cycle_reload_classref1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_reload_classref1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_reload_classref1_bird.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_reload_classref1_bird.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle_reload_classref1_prg.pas','cycle_reload_classref1_ant.pas','cycle_reload_classref1_bird.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // the main src is always compiled, the interface crc of bird changed (inline body), so ant must be recompiled as well
  CheckCompiled(['cycle_reload_classref1_prg.pas','cycle_reload_classref1_ant.pas','cycle_reload_classref1_bird.pas']);

  Step:='Third compile';
  Compile;
  // the main src is always compiled
  CheckCompiled(['cycle_reload_classref1_prg.pas']);
end;

procedure TTestRecompile.TestCycle_PpuWaitsCrc;
// prg->ant+bird+cat, ant.impl->cat, cat.intf->bird, bird.intf->ant, ant specializes a generic of cat, change ant.
// ant is compiled from sources and waits for cat (implementation uses), cat and bird are loaded from ppu and
// wait for the crc of ant: a dead lock. The scheduler must break it by recompiling cat or bird from sources,
// else internal error 2026033114. Any CPU and options.
var
  Dir: String;
begin
  Dir:='cycle_ppuwait_crc1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_ppuwait_crc1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_ppuwait_crc1_ant.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_ppuwait_crc1_ant.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle_ppuwait_crc1_prg.pas','cycle_ppuwait_crc1_ant.pas','cycle_ppuwait_crc1_bird.pas','cycle_ppuwait_crc1_cat.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  // ant changed, cat is recompiled to break the cycle, the interface of ant did not change, so bird can be kept
  CheckCompiled(['cycle_ppuwait_crc1_prg.pas','cycle_ppuwait_crc1_ant.pas','cycle_ppuwait_crc1_cat.pas'],
    ['cycle_ppuwait_crc1_bird.pas']);

  Step:='Third compile';
  Compile;
  // the main src is always compiled
  CheckCompiled(['cycle_ppuwait_crc1_prg.pas']);
end;

procedure TTestRecompile.TestCycleHelperReresolve1;
// Any CPU and options. prg->u0..u4, class helper TH4 for TC4 in u4 (interface uses u1), u3 (implementation uses
// u1) specializes a generic of u1; change u3. u3 is recompiled, u0 and u4 that were loaded from ppu are
// reloaded: re-resolving the ppu-loaded unit u4 stopped with internal error 200611031 (tprocsym.deref: the
// procsym CH$HH, that is created for the class helper when the ppu is loaded, has no derefs).
var
  Dir: String;
begin
  Dir:='cycle_helper_reresolve1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_helper_reresolve1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_helper_reresolve1_u3.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_helper_reresolve1_u3.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle_helper_reresolve1_prg.pas','cycle_helper_reresolve1_u0.pas','cycle_helper_reresolve1_u1.pas','cycle_helper_reresolve1_u2.pas','cycle_helper_reresolve1_u3.pas','cycle_helper_reresolve1_u4.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  CheckCompiled(['cycle_helper_reresolve1_prg.pas','cycle_helper_reresolve1_u3.pas'],['cycle_helper_reresolve1_u0.pas','cycle_helper_reresolve1_u1.pas']);

  Step:='Third compile';
  Compile;
  CheckCompiled(['cycle_helper_reresolve1_prg.pas']);
end;

procedure TTestRecompile.TestCycleHelperExtdefs1;
// Any CPU and options. prg->u0..u4 in a unit cycle, a class helper is declared in a unit that is recompiled (u3
// is changed), another unit that is compiled from source waits for the end of the cycle: its extendeddefs still
// pointed to the helper objectdefs of the recompiled unit that had been freed, and popping the unit symtables in
// finish_compile_unit stopped with internal error 2011031501 or SIGSEGV in remove_helpers.
var
  Dir: String;
begin
  Dir:='cycle_helper_extdefs1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_helper_extdefs1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_helper_extdefs1_u3.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_helper_extdefs1_u3.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle_helper_extdefs1_prg.pas','cycle_helper_extdefs1_u0.pas','cycle_helper_extdefs1_u1.pas','cycle_helper_extdefs1_u2.pas','cycle_helper_extdefs1_u3.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  CheckCompiled(['cycle_helper_extdefs1_prg.pas','cycle_helper_extdefs1_u3.pas'],['cycle_helper_extdefs1_u0.pas','cycle_helper_extdefs1_u1.pas']);

  Step:='Third compile';
  Compile;
  CheckCompiled(['cycle_helper_extdefs1_prg.pas']);
end;

procedure TTestRecompile.TestCycleHelperReadd1;
// Any CPU and options. prg->u6->u1 (interface uses u0), u0 (implementation uses u1 and u4) declares a class
// helper TH0 for TC0, u1 (implementation uses u4) calls a method of that helper; a new overload of F1 is added
// to the interface of u1. u0 is recompiled while u1 waits for the end of the cycle: the class helper of the old
// u0 is removed from extendeddefs of u1 and has to be added again after the reload (error 'Identifier idents no
// member' when it was not; it depends on the heap layout, seen with a -gh compiler without keepreleased).
var
  Dir: String;
begin
  Dir:='cycle_helper_readd1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_helper_readd1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_helper_readd1_u1.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_helper_readd1_u1.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;
  CheckCompiled(['cycle_helper_readd1_prg.pas','cycle_helper_readd1_u0.pas','cycle_helper_readd1_u1.pas','cycle_helper_readd1_u4.pas','cycle_helper_readd1_u6.pas']);

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
  CheckCompiled(['cycle_helper_readd1_prg.pas','cycle_helper_readd1_u1.pas'],['cycle_helper_readd1_u0.pas','cycle_helper_readd1_u4.pas','cycle_helper_readd1_u6.pas']);

  Step:='Third compile';
  Compile;
  CheckCompiled(['cycle_helper_readd1_prg.pas']);
end;

procedure TTestRecompile.TestCycleHelperOrder1;
// Any CPU and options. u1 uses u0 and uh (interface), both declare a class helper for the same class: the helper
// of uh is the active one. u0 is recompiled while u1 waits for the units of its implementation: the new helper of
// u0 must be added before the one of uh, else u1 uses the helper of u0 (error 'Identifier idents no member').
var
  Dir: String;
begin
  Dir:='cycle_helper_order1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_helper_order1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_helper_order1_u1.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_helper_order1_u1.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
end;

procedure TTestRecompile.TestCycle_ErrorAfterReset;
// Any CPU and options. u1 (changed: u0, used in its interface, is also added to the uses of its implementation,
// "Duplicate identifier") is compiled with a (not fatal) error and waits for the end of the unit cycle; then it
// is reset to be recompiled and the recompile stops before its first procedure. tmodule.reset freed
// tmodule.procinfo without setting it to nil, so it was freed a second time at the end of the compiler
// (access violation after the error messages).
var
  Dir: String;
begin
  Dir:='cycle_errreload1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_errreload1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_errreload1_u1.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_errreload1_u1.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  CompileFails('Duplicate identifier');
end;

procedure TTestRecompile.TestCycle_PendingSpecialization;
// Any CPU. After the first compile u5 is changed and the unit u6 is compiled alone with other options (-O2; with
// the same options the units are compiled in an order that does not show the bug). u2 (its static
// symtable has specializations of generics of u0 and u1 whose methods are still to be generated) waits to be
// finished, is flagged for reload and reloaded after u0 and u1 were recompiled. Those specializations were not
// registered, so they had no derefs and kept pointing to the freed generic defs (access violation in
// find_module_from_symtable, called from generate_specialization_procs). A use after free: reproducible for
// sure with a compiler built with -gh and run with HEAPTRC=keepreleased.
var
  Dir: String;
begin
  Dir:='cycle_reload_spec2';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_reload_spec2_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_reload_spec2_u5.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_reload_spec2_u5.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  MainSrc:=Dir+PathDelim+'cycle_reload_spec2_u6.pas';
  ExtraOption:='-O2';
  Compile;
end;

procedure TTestRecompile.TestCycle_GenericUnitRecompiledTwice;
// Any CPU, no options. After the first compile the interface of u0 is changed (TR0 becomes packed). u4
// specializes the generic TG2 of u2; in the rebuild it waits for the implementation of u2, is released when u2
// has been compiled and then u2 is recompiled once more, before u4 is finished. u4 did not wait again, so the
// body of the method TG2<integer>.Id was not available when u4 was finished: it was silently left out and
// linking failed (undefined reference). The units without code are needed for the order of the compilation.
var
  Dir: String;
begin
  Dir:='cycle_generic_wait1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_generic_wait1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_generic_wait1_u0.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_generic_wait1_u0.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;

  Step:='Compile after the change of u0';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  Compile;
end;

procedure TTestRecompile.TestCycle_ReloadDebugInfo;
// Any CPU with debug info (DWARF). After the first compile (no options) u5 gets a new function in its interface and
// the unit u6 is compiled alone with debug info (-gl or -g). u2 has generated its code (F2 has a local variable of
// the class TC0 of u0) and waits to be finished, then u0 is recompiled once more and u2 is only reloaded. The types
// of local variables have no derefs, so they still point to the discarded defs of u0, and they are read again when
// the debug info of u2 is written (access violation in dbgdwarf). A use after free: reproducible for sure with a
// compiler built with -gh and run with HEAPTRC=keepreleased.
var
  Dir: String;
begin
  Dir:='cycle_reload_dbg1';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  OutDir:=Dir+PathDelim+'ppus';
  MainSrc:=Dir+PathDelim+'cycle_reload_dbg1_prg.pas';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'cycle_reload_dbg1_u5.pas',
    Dir+PathDelim+'src2'+PathDelim+'cycle_reload_dbg1_u5.pas');

  Step:='First compile';
  CleanOutputDir;
  Compile;

  Step:='Second compile';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  MainSrc:=Dir+PathDelim+'cycle_reload_dbg1_u6.pas';
  ExtraOption:='-gl';
  Compile;
end;

procedure TTestRecompile.TestUr_CycleGeneric;
// Any CPU, no options but the -Ur of the second compile. u0 uses u1 and u2 (implementation), u1 uses u0
// (interface) and u3 (implementation), u3 uses u2 (interface) and u0 (implementation). First u2 is compiled
// alone without -Ur, then the program with -Ur, so all other units are release ppus. Then the implementation
// of u2 (the body of a generic function) changes. A release unit only depends on the interface crc of the
// used units. That was not done everywhere: u0 was rejected for the implementation crc of u2 only after u1
// had been finished (internal error 2026022510). With other options of the third compile (e.g. -O3 or -vi)
// the units are loaded in an order that does not show the bug.
var
  Dir: String;
begin
  Dir:='ur_cycle_generic1';
  OutDir:=Dir+PathDelim+'ppus';
  MakeDateDiffer(
    Dir+PathDelim+'src1'+PathDelim+'ur_cycle_generic1_u2.pas',
    Dir+PathDelim+'src2'+PathDelim+'ur_cycle_generic1_u2.pas');

  Step:='Compile u2 without -Ur';
  UnitPath:=Dir+';'+Dir+PathDelim+'src1';
  MainSrc:=Dir+PathDelim+'src1'+PathDelim+'ur_cycle_generic1_u2.pas';
  CleanOutputDir;
  Compile;
  CheckCompiled(['ur_cycle_generic1_u2.pas']);

  Step:='Compile the program with -Ur';
  MainSrc:=Dir+PathDelim+'ur_cycle_generic1_prg.pas';
  OptionUr:=true;
  Compile;
  CheckCompiled(['ur_cycle_generic1_prg.pas','ur_cycle_generic1_u0.pas','ur_cycle_generic1_u1.pas','ur_cycle_generic1_u3.pas']);

  Step:='Compile after the change of u2';
  UnitPath:=Dir+';'+Dir+PathDelim+'src2';
  OptionUr:=false;
  Compile;
  // u0 and u3 may be recompiled: it depends on the order in which the units are loaded
  CheckCompiled(['ur_cycle_generic1_prg.pas','ur_cycle_generic1_u2.pas'],['ur_cycle_generic1_u0.pas','ur_cycle_generic1_u3.pas']);
end;

initialization
  RegisterTests([TTestRecompile]);

end.

