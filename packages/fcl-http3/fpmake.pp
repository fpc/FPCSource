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
    P:=AddPackage('fcl-http3');
    P.ShortName:='fch3';

{$ifdef ALLPACKAGES}
    P.Directory:=ADirectory;
{$endif ALLPACKAGES}

    P.Author := 'Free Pascal development team';
    P.License := 'LGPL with modification, ';
    P.HomepageURL := 'www.freepascal.org';
    P.Email := '';
    P.Description := 'HTTP/3 (RFC 9114) server and client for fcl-web with static-table QPACK (RFC 9204), '+
                     'on top of fcl-quic.';
    P.NeedLibC:= false;
    P.OSes:=AllUnixOSes+AllWindowsOSes-[android];

    P.Dependencies.Add('rtl-objpas');
    P.Dependencies.Add('fcl-base');
    P.Dependencies.Add('fcl-net');
    P.Dependencies.Add('fcl-web');
    P.Dependencies.Add('fcl-quic');

    P.Version:='3.3.1';
    T:=P.Targets.AddUnit('src/http3.consts.pp');
    T:=P.Targets.AddUnit('src/http3.frames.pp');
    T.Dependencies.AddUnit('http3.consts');
    T:=P.Targets.AddUnit('src/http3.qpack.pp');
    T.Dependencies.AddUnit('http3.consts');
    T:=P.Targets.AddUnit('src/http3.request.pp');
    T.Dependencies.AddUnit('http3.frames');
    T.Dependencies.AddUnit('http3.qpack');
    T:=P.Targets.AddUnit('src/http3.control.pp');
    T.Dependencies.AddUnit('http3.frames');
    T.Dependencies.AddUnit('http3.qpack');
    T:=P.Targets.AddUnit('src/http3.connection.pp');
    T.Dependencies.AddUnit('http3.request');
    T.Dependencies.AddUnit('http3.control');
    T:=P.Targets.AddUnit('src/http3.server.pp');
    T.Dependencies.AddUnit('http3.connection');
    T:=P.Targets.AddUnit('src/http3.client.pp');
    T.Dependencies.AddUnit('http3.control');
    T:=P.Targets.AddUnit('src/http3.webclient.pp');
    T.Dependencies.AddUnit('http3.client');

    T:=P.Targets.AddExampleProgram('examples/http3server.pp');
    T:=P.Targets.AddExampleProgram('examples/http3client.pp');

{$ifndef ALLPACKAGES}
    Run;
    end;
end.
{$endif ALLPACKAGES}
