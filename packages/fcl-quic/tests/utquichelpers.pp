{
  This file is part of the Free Component Library.
  Shared helpers for the fcl-quic tests: loading of the OpenSSL, GnuTLS and native backends and the cipher factory.
  See the file COPYING.FPC, included in this distribution, for details about the copyright.
}
unit utquichelpers;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, FpQuic.Crypto, FpQuic.TLS, FpQuic.OpenSSL, FpQuic.GnuTLS, FpQuic.Native;

// Loads OpenSSL from $QUIC_OPENSSL_DIR (or the default search path) once and makes it the default backend;
// raises when it fails.
procedure NeedOpenSSL;

// Loads GnuTLS from $QUIC_GNUTLS_LIB (or the default name) once; raises when it fails or lacks the QUIC API.
procedure NeedGnuTLS;

// The OpenSSL backend, loaded.
function OpenSSLBackend: TQuicTLSBackend;

// The GnuTLS backend, loaded.
function GnuTLSBackend: TQuicTLSBackend;

// The native backend.
function NativeBackend: TQuicTLSBackend;

// Cipher factory shared by all tests.
function TestCipherFactory: IQuicCipherFactory;

// Directory containing the test certificate and key.
function TestDataDir: String;

// Contents of a file.
function FileBytes(const aFileName: String): TBytes;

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
  GGnuTLSLoaded: Boolean;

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
  QuicSetDefaultTLSBackend('OpenSSL');
end;


procedure NeedGnuTLS;

begin
  if GGnuTLSLoaded then
    Exit;
  GGnuTLSLoaded:=QuicInitGnuTLS(GetEnvironmentVariable('QUIC_GNUTLS_LIB'));
  if not GGnuTLSLoaded then
    raise Exception.Create('Cannot load GnuTLS 3.7 or later');
end;


function OpenSSLBackend: TQuicTLSBackend;

begin
  NeedOpenSSL;
  Result:=QuicFindTLSBackend('OpenSSL');
end;


function GnuTLSBackend: TQuicTLSBackend;

begin
  NeedGnuTLS;
  Result:=QuicFindTLSBackend('GnuTLS');
end;


function NativeBackend: TQuicTLSBackend;

begin
  Result:=QuicFindTLSBackend('Native');
end;


function TestCipherFactory: IQuicCipherFactory;

begin
  Result:=OpenSSLBackend.CipherFactory;
end;


function TestDataDir: String;

begin
  Result:=ExtractFilePath(ParamStr(0))+'../../tests/data/';
end;


function FileBytes(const aFileName: String): TBytes;

var
  lFile: TFileStream;

begin
  Result:=nil;
  lFile:=TFileStream.Create(aFileName,fmOpenRead);
  try
    SetLength(Result,lFile.Size);
    lFile.ReadBuffer(Result[0],lFile.Size);
  finally
    lFile.Free;
  end;
end;

end.
