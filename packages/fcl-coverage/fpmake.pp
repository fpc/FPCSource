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
    P:=AddPackage('fcl-coverage');
    P.ShortName:='fccv';

{$ifdef ALLPACKAGES}
    P.Directory:=ADirectory;
{$endif ALLPACKAGES}

    P.Author := 'Free Pascal development team';
    P.License := 'LGPL with modification, ';
    P.HomepageURL := 'www.freepascal.org';
    P.Email := '';
    P.Description := 'Line coverage of programs, measured with valgrind callgrind and the DWARF line table.';
    P.NeedLibC:= false;
    P.OSes:=AllUnixOSes+AllWindowsOSes-[android,aix];

    P.Dependencies.Add('fcl-process');

    P.Version:='3.3.1';
    T:=P.Targets.AddUnit('src/fpcoverage.pp');
    T:=P.Targets.AddUnit('src/fpdwarfcoverage.pp');
    T.Dependencies.AddUnit('fpcoverage');

    T:=P.Targets.AddExampleProgram('examples/coverage.pp');

{$ifndef ALLPACKAGES}
    Run;
    end;
end.
{$endif ALLPACKAGES}
