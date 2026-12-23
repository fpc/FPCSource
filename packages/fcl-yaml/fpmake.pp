{$ifndef ALLPACKAGES}
{$mode objfpc}{$H+}
program fpmake;

uses {$ifdef unix}cthreads,{$endif} fpmkunit;

Var
  T : TTarget;
  P : TPackage;
begin
  With Installer do
    begin
{$endif ALLPACKAGES}

    P:=AddPackage('fcl-yaml');
    P.ShortName:='openapi';
{$ifdef ALLPACKAGES}
    P.Directory:=ADirectory;
{$endif ALLPACKAGES}
    P.Version:='3.3.1';
    P.Dependencies.Add('fcl-base');
    P.Dependencies.Add('rtl-objpas');
    P.Dependencies.Add('fcl-fpcunit');
    P.Dependencies.Add('fcl-json');
    P.Author := 'Michael van Canneyt';
    P.License := 'LGPL with modification, ';
    P.HomepageURL := 'www.freepascal.org';
    P.Email := '';
    P.Description := 'YAML file reader and data structures. YAML to JSON converter.';
    P.NeedLibC:= false;
    P.OSes:=AllOSes-[embedded,msdos,win16,macosclassic,palmos,zxspectrum,msxdos,amstradcpc,sinclairql,human68k,ps1,wasip2];
    if Defaults.CPU=jvm then
      P.OSes := P.OSes - [java,android];

    P.SourcePath.Add('src');

    T:=P.Targets.AddUnit('fpyaml.strings.pp');
//    T.ResourceStrings:=true;

    T:=P.Targets.AddUnit('fpyaml.types.pp');
    with T.Dependencies do
      AddUnit('fpyaml.strings');

    T:=P.Targets.AddUnit('fpyaml.data.pp');
    with T.Dependencies do
      begin
      AddUnit('fpyaml.strings');
      AddUnit('fpyaml.types');
      end;

    T:=P.Targets.AddUnit('fpyaml.scanner.pp');
    with T.Dependencies do
      begin
      AddUnit('fpyaml.strings');
      AddUnit('fpyaml.types');
      AddUnit('fpyaml.data');
      end;
    T:=P.Targets.AddUnit('fpyaml.parser.pp');
    with T.Dependencies do
      begin
      AddUnit('fpyaml.strings');
      AddUnit('fpyaml.types');
      AddUnit('fpyaml.data');
      AddUnit('fpyaml.scanner');
      AddUnit('fpyaml.events');
      end;

    T:=P.Targets.AddUnit('fpyaml.events.pp');
    with T.Dependencies do
      begin
      AddUnit('fpyaml.strings');
      AddUnit('fpyaml.types');
      AddUnit('fpyaml.scanner');
      end;

    T:=P.Targets.AddUnit('fpyaml.writer.pp');
    with T.Dependencies do
      begin
      AddUnit('fpyaml.strings');
      AddUnit('fpyaml.types');
      AddUnit('fpyaml.data');
      end;

   T:=P.Targets.AddUnit('fpyaml.json.pp');
   with T.Dependencies do
     begin
     AddUnit('fpyaml.strings');
     AddUnit('fpyaml.types');
     AddUnit('fpyaml.data');
     end;

    T:=P.Targets.AddUnit('fpyaml.iregexp.pp');

    T:=P.Targets.AddUnit('fpyaml.path.pp');
    with T.Dependencies do
      begin
      AddUnit('fpyaml.strings');
      AddUnit('fpyaml.types');
      AddUnit('fpyaml.data');
      AddUnit('fpyaml.iregexp');
      end;

    // Example programs are not compiled by fpmake, their sources are installed with --installexamples.
    // The tests are in tests/ (see README.md).
    P.ExamplePath.Add('examples');
    T:=P.Targets.AddExampleProgram('dumpyaml.pp');
    T:=P.Targets.AddExampleProgram('yaml2json.pp');
    T:=P.Targets.AddExampleProgram('yamlfmt.pp');

{$ifndef ALLPACKAGES}
    Run;
    end;
end.
{$endif ALLPACKAGES}



