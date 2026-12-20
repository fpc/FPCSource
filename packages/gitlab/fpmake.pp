{$ifndef ALLPACKAGES}
{$mode objfpc}{$H+}
program fpmake;

uses {$ifdef unix}cthreads,{$endif} fpmkunit;

{$endif ALLPACKAGES}

procedure add_gitlab(const ADirectory: string);

Const
  TargetsWithfpWeb = [linux,beos,haiku,freebsd,netbsd,openbsd,darwin,iphonesim,ios,solaris,win32,win64,wince,aix,dragonfly];

Var
  P : TPackage;
  T : TTarget;

begin
  With Installer do
    begin
    P:=AddPackage('gitlab');
    P.ShortName:='gitlab';
    P.Directory:=ADirectory;
    P.Version:='3.3.1';
    P.OSes := TargetsWithfpWeb;
    if Defaults.CPU=jvm then
      P.OSes := P.OSes - [java,android];

    P.Dependencies.Add('fcl-base');
    P.Dependencies.Add('fcl-json');
    P.Dependencies.Add('fcl-net');
    P.Dependencies.Add('fcl-web');
    P.Dependencies.Add('openssl',AllUnixOSes+AllWindowsOSes);
    P.Author := 'FreePascal development team';
    P.License := 'LGPL with modification, ';
    P.HomepageURL := 'www.freepascal.org';
    P.Email := '';
    P.Description := 'Client for the Gitlab v4 REST API and its GraphQL work items';
    P.NeedLibC:= false;

    P.SourcePath.Add('src');
    T:=P.Targets.addUnit('gitlabclient.pas');
    T:=P.Targets.addUnit('gitlabgraphql.pas');
    T.Dependencies.AddUnit('gitlabclient');
    T:=P.Targets.addUnit('gitlabworkitems.pas');
    T.Dependencies.AddUnit('gitlabclient');
    T.Dependencies.AddUnit('gitlabgraphql');

    // Examples
    P.ExamplePath.Add('examples/closetodo');
    P.ExamplePath.Add('examples/issuestats');
    P.ExamplePath.Add('examples/workitems');
    P.Sources.AddExample('examples/closetodo/sample.cfg','.');
    T:=P.Targets.AddExampleProgram('closetodo.pp');
    T.Dependencies.AddUnit('gitlabclient');
    T:=P.Targets.AddExampleProgram('issuestats.pp');
    T.Dependencies.AddUnit('gitlabclient');
    T:=P.Targets.AddExampleProgram('workitems.pp');
    T.Dependencies.AddUnit('gitlabworkitems');

    P.NamespaceMap:='namespaces.lst';
    end;
end;

{$ifndef ALLPACKAGES}
begin
  add_gitlab('');
  Installer.Run;
end.
{$endif ALLPACKAGES}
