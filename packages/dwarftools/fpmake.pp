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

    P:=AddPackage('dwarftools');
    P.ShortName:='dwarftools';
{$ifdef ALLPACKAGES}
    P.Directory:=ADirectory;
{$endif ALLPACKAGES}
    P.Version:='3.3.1';
    P.Description := 'DWARF debug info tools';
    P.OSes := [linux,win64,win32];
    P.CPUs := [i386,x86_64,aarch64];

    P.SourcePath.Add('src');

    T:=P.Targets.AddUnit('readdwarf.pp');
    T:=P.Targets.AddUnit('dwarfdata.pp');

    T:=P.Targets.AddUnit('dwarfinforeader.pp');
    with T.Dependencies do
      begin
      AddUnit('dwarfdata');
      AddUnit('readdwarf');
      end;

    T:=P.Targets.AddUnit('dwarflinereader.pp');
    with T.Dependencies do
      begin
      AddUnit('dwarfdata');
      AddUnit('readdwarf');
      AddUnit('dwarfinforeader');
      end;

    P.NamespaceMap:='namespaces.lst';

{$ifndef ALLPACKAGES}
    Run;
    end;
end.
{$endif ALLPACKAGES}
