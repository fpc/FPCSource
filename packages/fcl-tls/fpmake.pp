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
    P:=AddPackage('fcl-tls');
    P.ShortName:='fclt';

{$ifdef ALLPACKAGES}
    P.Directory:=ADirectory;
{$endif ALLPACKAGES}

    P.Author := 'Free Pascal development team';
    P.License := 'LGPL with modification, ';
    P.HomepageURL := 'www.freepascal.org';
    P.Email := '';
    P.Description := 'Native TLS 1.3 (RFC 8446) server and client without external libraries.';
    P.NeedLibC:= false;
    P.OSes:=P.OSes-[embedded,win16,macosclassic,palmos,zxspectrum,msxdos,amstradcpc,sinclairql,msdos,human68k,ps1,wasip2];
    if Defaults.CPU=jvm then
      P.OSes := P.OSes - [java,android];

    P.Dependencies.Add('rtl-objpas');
    P.Dependencies.Add('fcl-base');
    P.Dependencies.Add('hash');
    P.Dependencies.Add('fcl-hash');
    P.Dependencies.Add('rtl-extra',AllUnixOSes+AllWindowsOSes+AllAmigaLikeOSes+[OS2,EMX]);
    P.Dependencies.Add('fcl-net',AllUnixOSes+AllWindowsOSes+AllAmigaLikeOSes+[OS2,EMX]);

    P.Version:='3.3.1';
    T:=P.Targets.AddUnit('src/fptls.consts.pp');
    T:=P.Targets.AddUnit('src/fptls.types.pp');
    T.Dependencies.AddUnit('fptls.consts');
    T:=P.Targets.AddUnit('src/fptls.buffers.pp');
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.consts');
    T.Dependencies.AddUnit('fptls.types');
    T:=P.Targets.AddUnit('src/fptls.recordlayer.pp');
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.consts');
    T.Dependencies.AddUnit('fptls.types');
    T.Dependencies.AddUnit('fptls.buffers');
    T:=P.Targets.AddUnit('src/fptls.keyexchange.pp');
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.consts');
    T.Dependencies.AddUnit('fptls.types');
    T:=P.Targets.AddUnit('src/fptls.connection.pp');
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.consts');
    T.Dependencies.AddUnit('fptls.types');
    T.Dependencies.AddUnit('fptls.buffers');
    T.Dependencies.AddUnit('fptls.recordlayer');
    T:=P.Targets.AddUnit('src/fptls.server.pp');
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.consts');
    T.Dependencies.AddUnit('fptls.types');
    T.Dependencies.AddUnit('fptls.buffers');
    T.Dependencies.AddUnit('fptls.recordlayer');
    T.Dependencies.AddUnit('fptls.keyexchange');
    T.Dependencies.AddUnit('fptls.connection');
    T:=P.Targets.AddUnit('src/fptls.der.pp');
    T.ResourceStrings:=true;
    T:=P.Targets.AddUnit('src/fptls.signatures.pp');
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.consts');
    T.Dependencies.AddUnit('fptls.types');
    T.Dependencies.AddUnit('fptls.der');
    T:=P.Targets.AddUnit('src/fptls.client.pp');
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.consts');
    T.Dependencies.AddUnit('fptls.types');
    T.Dependencies.AddUnit('fptls.buffers');
    T.Dependencies.AddUnit('fptls.recordlayer');
    T.Dependencies.AddUnit('fptls.keyexchange');
    T.Dependencies.AddUnit('fptls.signatures');
    T.Dependencies.AddUnit('fptls.connection');
    T:=P.Targets.AddUnit('src/fptls.credentials.pp');
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.consts');
    T.Dependencies.AddUnit('fptls.types');
    T.Dependencies.AddUnit('fptls.der');
    T.Dependencies.AddUnit('fptls.server');
    T:=P.Targets.AddUnit('src/fptls.x509.pp',AllUnixOSes+AllWindowsOSes+AllAmigaLikeOSes+[OS2,EMX]);
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.types');
    T.Dependencies.AddUnit('fptls.der');
    T:=P.Targets.AddUnit('src/fptls.x509verify.pp');
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.consts');
    T.Dependencies.AddUnit('fptls.types');
    T.Dependencies.AddUnit('fptls.der');
    T.Dependencies.AddUnit('fptls.signatures');
    T.Dependencies.AddUnit('fptls.client');
    T:=P.Targets.AddUnit('src/fptls.sockets.pp',AllUnixOSes+AllWindowsOSes+AllAmigaLikeOSes+[OS2,EMX]);
    T.ResourceStrings:=true;
    T.Dependencies.AddUnit('fptls.types');
    T.Dependencies.AddUnit('fptls.connection');
    T.Dependencies.AddUnit('fptls.server');
    T.Dependencies.AddUnit('fptls.client');
    T.Dependencies.AddUnit('fptls.credentials');
    T.Dependencies.AddUnit('fptls.x509');
    T.Dependencies.AddUnit('fptls.x509verify');

    T:=P.Targets.AddExampleProgram('examples/tlsserver.pp',AllUnixOSes+AllWindowsOSes+AllAmigaLikeOSes+[OS2,EMX]);
    T:=P.Targets.AddExampleProgram('examples/tlsclient.pp',AllUnixOSes+AllWindowsOSes+AllAmigaLikeOSes+[OS2,EMX]);

{$ifndef ALLPACKAGES}
    Run;
    end;
end.
{$endif ALLPACKAGES}
