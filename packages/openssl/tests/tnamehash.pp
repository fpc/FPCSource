{ X509NameHash gives the subject name hash of openssl x509 -subject_hash, also on OpenSSL 3, where only
  X509_NAME_hash_ex is exported. Exit code is the number of failed checks. }
program tnamehash;

{$mode objfpc}{$H+}

uses
  SysUtils, ctypes, openssl;

const
  { Subject CN=FPC host check test CA; openssl x509 -subject_hash gives 5a65b0d3 }
  CACert =
    '-----BEGIN CERTIFICATE-----'+LineEnding+
    'MIIBqTCCAU+gAwIBAgIUatl0aWKlTW87sHVq75IQ/sf6RgwwCgYIKoZIzj0EAwIw'+LineEnding+
    'ITEfMB0GA1UEAwwWRlBDIGhvc3QgY2hlY2sgdGVzdCBDQTAgFw0yNjExMjIxNTM4'+LineEnding+
    'MDlaGA8yMTI2MTAyOTE1MzgwOVowITEfMB0GA1UEAwwWRlBDIGhvc3QgY2hlY2sg'+LineEnding+
    'dGVzdCBDQTBZMBMGByqGSM49AgEGCCqGSM49AwEHA0IABJGknPGPxMm5zIhW76ZA'+LineEnding+
    '3ckx/JarD5SX1N7FksCtMgE6+VuBhM70/GVqyukfrQPg3lIFa3CabDtzMBBldutx'+LineEnding+
    'WfijYzBhMB0GA1UdDgQWBBQvGW3//o9xg1h9GiX+Eol8hytlozAfBgNVHSMEGDAW'+LineEnding+
    'gBQvGW3//o9xg1h9GiX+Eol8hytlozAPBgNVHRMBAf8EBTADAQH/MA4GA1UdDwEB'+LineEnding+
    '/wQEAwIBBjAKBggqhkjOPQQDAgNIADBFAiEAv+kugvOoelAqC2JrtbcDSX4FMf/1'+LineEnding+
    'GsE8Jb907t1IhEcCIDHJV4F3GxwJ+xZNHtIeFVqIkGJ4WeGDmAX3thD0ZgYY'+LineEnding+
    '-----END CERTIFICATE-----'+LineEnding;

  { Subject CN=localhost; openssl x509 -subject_hash gives ce275665 }
  LocalhostCert =
    '-----BEGIN CERTIFICATE-----'+LineEnding+
    'MIIBtzCCAV2gAwIBAgIUYuwJ7TZ0V9/kiMsn6D+bNI72STEwCgYIKoZIzj0EAwIw'+LineEnding+
    'ITEfMB0GA1UEAwwWRlBDIGhvc3QgY2hlY2sgdGVzdCBDQTAgFw0yNjExMjIxNTM4'+LineEnding+
    'MDlaGA8yMTI2MTAyOTE1MzgwOVowFDESMBAGA1UEAwwJbG9jYWxob3N0MFkwEwYH'+LineEnding+
    'KoZIzj0CAQYIKoZIzj0DAQcDQgAEQnrBOMYbDKKfReH2x95Yk76xDfVBV6eV9zNJ'+LineEnding+
    'hK8rPImJrwdpLzJ/U4+F5sma1lU1aH/gVaHA9p+/c3rZvhMaiKN+MHwwGgYDVR0R'+LineEnding+
    'BBMwEYIJbG9jYWxob3N0hwR/AAABMAkGA1UdEwQCMAAwEwYDVR0lBAwwCgYIKwYB'+LineEnding+
    'BQUHAwEwHQYDVR0OBBYEFESAeQ0B2pFjlgM9Fd05MxfK5pxRMB8GA1UdIwQYMBaA'+LineEnding+
    'FC8Zbf/+j3GDWH0aJf4SiXyHK2WjMAoGCCqGSM49BAMCA0gAMEUCIQCOD7uqYrCp'+LineEnding+
    'sExdlV/qge2tdZcEUbK6w9XqWjKWfgdRDQIgNI8HF96P/TZ5Ho14u8y8yVgiBxGM'+LineEnding+
    'DaHd/c7oCh3uHck='+LineEnding+
    '-----END CERTIFICATE-----'+LineEnding;

var
  gFailures: Integer;


// Records the outcome of one check
procedure Check(aOK: Boolean; const aMessage: String);

begin
  if aOK then
    Writeln('ok    ',aMessage)
  else
    begin
    Writeln('FAIL  ',aMessage);
    Inc(gFailures);
    end;
end;


// Checks the subject name hash of the PEM certificate aPEM against aExpected
procedure CheckHash(const aPEM: AnsiString; aExpected: cuLong; const aName: String);

var
  lBio: PBIO;
  lCert: PX509;
  lHash: cuLong;

begin
  lBio:=BioNew(BioSMem);
  BioWrite(lBio,aPEM,Length(aPEM));
  lCert:=PEMReadBioX509(lBio,nil,nil,nil);
  BioFreeAll(lBio);
  if lCert=nil then
    begin
    Check(False,aName+': certificate parses');
    Exit;
    end;
  lHash:=X509NameHash(X509GetSubjectName(lCert));
  Check(lHash=aExpected,aName+': subject hash '+IntToHex(aExpected,8)+' (got '+IntToHex(lHash,8)+')');
  X509Free(lCert);
end;


begin
  if not InitSSLInterface then
    begin
    Writeln('OpenSSL not available');
    Halt(1);
    end;
  CheckHash(CACert,$5a65b0d3,'test CA');
  CheckHash(LocalhostCert,$ce275665,'localhost certificate');
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
