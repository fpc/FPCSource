{$ifndef ALLPACKAGES}
{$mode objfpc}{$H+}
program fpmake;

uses {$ifdef unix}cthreads,{$endif} fpmkunit;

Var
  P : TPackage;
  T : TTarget;
begin
  With Installer do
    begin
{$endif ALLPACKAGES}

    P:=AddPackage('mariadb');
    P.ShortName:='mari';
{$ifdef ALLPACKAGES}
    P.Directory:=ADirectory;
{$endif ALLPACKAGES}
    P.Version:='3.3.1';
    P.SourcePath.Add('src');
    P.IncludePath.Add('src');
    P.OSes := AllUnixOSes+AllWindowsOSes-[qnx];
    if Defaults.CPU=jvm then
      P.OSes := P.OSes - [java,android];

    T:=P.Targets.AddUnit('mariadb31dyn.pp');
      with T.Dependencies do
        begin
          AddInclude('mariadb.inc');
        end;
    T.ResourceStrings := True;

    T:=P.Targets.AddUnit('mariadb33dyn.pp');
      with T.Dependencies do
        begin
          AddInclude('mariadb.inc');
        end;
    T.ResourceStrings := True;

    T:=P.Targets.AddUnit('mariadb34dyn.pp');
      with T.Dependencies do
        begin
          AddInclude('mariadb.inc');
        end;
    T.ResourceStrings := True;

    P.ExamplePath.Add('examples');
    P.Targets.AddExampleProgram('testdbmaria3.pp');
    P.Targets.AddExampleProgram('testdbmaria33.pp');
    P.Targets.AddExampleProgram('testdbmaria34.pp');

    P.NamespaceMap:='namespaces.lst';

{$ifndef ALLPACKAGES}
    Run;
    end;
end.
{$endif ALLPACKAGES}
