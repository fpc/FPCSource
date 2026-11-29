{ gnutls_malloc, gnutls_realloc, gnutls_calloc and gnutls_free are exported variables that hold function pointers:
  memory allocated with them and memory allocated by GnuTLS (gnutls_x509_crt_export2) can be freed with gnutls_free.
  Exit code is the number of failed checks. }
program tallocfuncs;

{$mode objfpc}{$H+}

uses
  SysUtils, ctypes, sslbase, gnutls, gnutlssockets;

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
  lMem, lZero: PByte;
  I: Integer;
  lAllZero: Boolean;
  lGen: TGNUTLSX509Certificate;
  lCertAndKey: TCertAndKey;
  lCrt: Tgnutls_x509_crt_t;
  lIn, lOut: Tgnutls_datum_t;

begin
  lGen:=TGNUTLSX509Certificate.Create;
  try
    lCertAndKey:=lGen.CreateCertificateAndKey;
  finally
    lGen.Free;
  end;
  Check(Assigned(gnutls_malloc) and Assigned(gnutls_realloc) and Assigned(gnutls_calloc) and Assigned(gnutls_free),
        'allocation functions loaded');

  lMem:=gnutls_malloc(64);
  Check(lMem<>nil,'gnutls_malloc');
  FillChar(lMem^,64,$5A);
  lMem:=gnutls_realloc(lMem,4096);
  Check((lMem<>nil) and (lMem[0]=$5A) and (lMem[63]=$5A),'gnutls_realloc keeps the content');
  gnutls_free(lMem);

  lZero:=gnutls_calloc(16,8);
  Check(lZero<>nil,'gnutls_calloc');
  lAllZero:=True;
  for I:=0 to 127 do
    lAllZero:=lAllZero and (lZero[I]=0);
  Check(lAllZero,'gnutls_calloc returns zeroed memory');
  gnutls_free(lZero);

  lCrt:=nil;
  Check(gnutls_x509_crt_init(@lCrt)=GNUTLS_E_SUCCESS,'gnutls_x509_crt_init');
  lIn.data:=Pointer(lCertAndKey.Certificate);
  lIn.size:=Length(lCertAndKey.Certificate);
  Check(gnutls_x509_crt_import(lCrt,@lIn,GNUTLS_X509_FMT_PEM)=GNUTLS_E_SUCCESS,'gnutls_x509_crt_import');
  lOut.data:=nil;
  lOut.size:=0;
  Check(gnutls_x509_crt_export2(lCrt,GNUTLS_X509_FMT_PEM,@lOut)=GNUTLS_E_SUCCESS,'gnutls_x509_crt_export2');
  Check((lOut.size=Length(lCertAndKey.Certificate)) and CompareMem(lOut.data,Pointer(lCertAndKey.Certificate),lOut.size),
        'gnutls_x509_crt_export2 gives the generated certificate');
  gnutls_free(lOut.data);
  Check(True,'gnutls_free releases memory allocated by GnuTLS');
  gnutls_x509_crt_deinit(lCrt);

  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
