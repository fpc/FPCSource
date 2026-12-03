program quicsupport;

{ Loads the GnuTLS library (the default one, or the one named on the command line)
  and reports its version and whether it exports the QUIC handshake functions. }

{$mode objfpc}{$H+}

uses
  SysUtils, gnutls;

var
  lLib : String;
  lFailed : Boolean;

// Writes aMessage and marks the run as failed when aCondition is False
procedure Check(aCondition : Boolean; const aMessage : String);

begin
  if not aCondition then
    begin
    Writeln('FAIL: ',aMessage);
    lFailed:=True;
    end;
end;


begin
  lFailed:=False;
  lLib:=ParamStr(1);
  Check(GnuTLSVersion='','GnuTLSVersion is empty before loading');
  Check(not GnuTLSHasQUIC,'GnuTLSHasQUIC is False before loading');
  Check(not TryLoadGnuTLS('libnonexistent-gnutls.so'),'TryLoadGnuTLS fails for a missing library');
  if not TryLoadGnuTLS(lLib) then
    begin
    Writeln('GnuTLS library could not be loaded');
    Halt(1);
    end;
  Writeln('GnuTLS version: ',GnuTLSVersion);
  Writeln('QUIC functions: ',BoolToStr(GnuTLSHasQUIC,'present','absent'));
  Check(GnuTLSVersion<>'','GnuTLSVersion is set after loading');
  Check(GnuTLSHasQUIC=(gnutls_check_version('3.7.0')<>Nil),'GnuTLSHasQUIC matches gnutls_check_version(''3.7.0'')');
  FreeGnuTLS;
  Check(GnuTLSVersion='','GnuTLSVersion is empty after FreeGnuTLS');
  Check(not GnuTLSHasQUIC,'GnuTLSHasQUIC is False after FreeGnuTLS');
  if lFailed then
    Halt(1);
  Writeln('PASS');
end.
