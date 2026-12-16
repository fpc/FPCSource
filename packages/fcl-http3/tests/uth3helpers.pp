{
  This file is part of the Free Component Library.
  Shared helpers for the fcl-http3 tests: OpenSSL loading and test data location.
  See the file COPYING.FPC, included in this distribution, for details about the copyright.
}
unit uth3helpers;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, FpQuic.OpenSSL;

// Loads OpenSSL from $QUIC_OPENSSL_DIR (or the default search path) once; raises when it fails.
procedure NeedOpenSSL;

// Directory containing the test certificate and key.
function TestDataDir: String;

implementation

const
{$IFDEF WINDOWS}
  SSLLibraryName = 'libssl-3-x64.dll';
  CryptoLibraryName = 'libcrypto-3-x64.dll';
{$ELSE}
  SSLLibraryName = 'libssl.so.3';
  CryptoLibraryName = 'libcrypto.so.3';
{$ENDIF}

var
  GLoaded: Boolean;

procedure NeedOpenSSL;

var
  lDir: String;

begin
  if GLoaded then
    Exit;
  lDir:=GetEnvironmentVariable('QUIC_OPENSSL_DIR');
  if lDir<>'' then
    GLoaded:=QuicInitOpenSSL(IncludeTrailingPathDelimiter(lDir)+SSLLibraryName,
                             IncludeTrailingPathDelimiter(lDir)+CryptoLibraryName)
  else
    GLoaded:=QuicInitOpenSSL;
  if not GLoaded then
    raise Exception.Create('Cannot load OpenSSL 3.5 or later');
end;


function TestDataDir: String;

begin
  Result:=ExtractFilePath(ParamStr(0))+'../../tests/data/';
end;


end.
