{ InitSSLInterface accepts a library pair only when the core TLS functions exist and its version is at least
  MinOpenSSLVersion; OpenSSLLoadError says why a pair was refused. Exit code is the number of failed checks. }
program tsslversion;

{$mode objfpc}{$H+}

uses
  SysUtils, ctypes, openssl;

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


var
  lDefault: culong;

begin
  lDefault:=MinOpenSSLVersion;
  Check(lDefault=$10101000,'default MinOpenSSLVersion is 1.1.1');
  Check(InitSSLInterface,'OpenSSL loads with the default floor ('+OpenSSLLoadError+')');
  Check(OpenSSLLoadError='','no load error after a successful load');
  DestroySSLInterface;

  MinOpenSSLVersion:=$7FFFFFFF;
  Check(not InitSSLInterface,'a floor above every version refuses all libraries');
  Check(Pos('below MinOpenSSLVersion',OpenSSLLoadError)>0,'load error names the version floor ('+OpenSSLLoadError+')');
  Check(not IsSSLloaded,'nothing loaded after the refusal');
  MinOpenSSLVersion:=0;
  Check(InitSSLInterface,'MinOpenSSLVersion 0 accepts the library');
  DestroySSLInterface;
  MinOpenSSLVersion:=lDefault;

  {$ifdef linux}
  // libcrypto has no SSL functions: as libssl it must be refused for the missing core functions
  Check(not InitSSLInterface('libcrypto.so.3','libcrypto.so.3'),'libcrypto as SSL library is refused');
  Check(Pos('has no SSL_CTX_new',OpenSSLLoadError)>0,'load error names the missing function ('+OpenSSLLoadError+')');
  Check(InitSSLInterface,'OpenSSL loads again afterwards');
  DestroySSLInterface;
  {$endif}

  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
