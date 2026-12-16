{ Generates a 3072-bit RSA key pair in PEM format: private.pem (mode 0600 on Unix) and public.pem.
  Usage: genkeypair [passphrase]. With a passphrase the private key is encrypted with AES-256-CBC. }
{$mode objfpc}
{$h+}
program genkeypair;

uses sysutils, openssl;

procedure DoKey(Const FNPrivate, FNPublic, APassphrase : String; AKeySize : Integer = 3072);

  Procedure RaiseErr(Const Msg : String);

  Var
    Err : AnsiString;

  begin
    Err:='';
    ErrErrorString(ErrGetError,Err,256);
    Raise Exception.Create(Msg+' : '+Err);
  end;

  Function GetKey(K : pBIO) : String;

  Var
    L : Integer;
    p : pchar;

  begin
    l:=BIO_ctrl(K,BIO_CTRL_INFO,0,PChar(@P));
    setlength(Result,l);
    move(P^,Result[1],l);
  end;

  // Writes Key to the new file FN with Unix permissions ARights
  Procedure WriteKey(Const FN,Key : String; ARights : Integer);

  Var
    H : THandle;

  begin
    H:=FileCreate(FN,fmShareExclusive,ARights);
    if H=THandle(-1) then
      Raise Exception.Create('Could not create '+FN);
    try
      if FileWrite(H,Key[1],Length(Key))<>Length(Key) then
        Raise Exception.Create('Could not write '+FN);
    finally
      FileClose(H);
    end;
  end;

  // New RSA key of AKeySize bits
  Function GenerateKey : PEVP_PKEY;

  Var
    Ctx : PEVP_PKEY_CTX;

  begin
    Result:=Nil;
    Ctx:=EVP_PKEY_CTX_new_id(EVP_PKEY_RSA,Nil);
    if Ctx=Nil then
      RaiseErr('Could not create key generation context');
    try
      if (EVP_PKEY_keygen_init(Ctx)<=0)
         or (EVP_PKEY_CTX_ctrl(Ctx,EVP_PKEY_RSA,EVP_PKEY_OP_KEYGEN,EVP_PKEY_CTRL_RSA_KEYGEN_BITS,AKeySize,Nil)<=0)
         or (EVP_PKEY_keygen(Ctx,Result)<=0) then
        RaiseErr('Could not create RSA key');
    finally
      EVP_PKEY_CTX_free(Ctx);
    end;
  end;

Var
  PK :PEVP_PKEY;
  PrivKey, PubKey: pBIO;
  Key : string;
  Cipher : PEVP_CIPHER;
  Pass : PAnsiChar;

begin
  if not InitSSLInterface then
    Raise Exception.Create('Could not load OpenSSL');
  PK:=GenerateKey;
  try
    Cipher:=Nil;
    Pass:=Nil;
    if APassphrase<>'' then
      begin
      Cipher:=EVP_get_cipherbyname('AES-256-CBC');
      if Cipher=Nil then
        RaiseErr('Cipher AES-256-CBC is not available');
      Pass:=PAnsiChar(APassphrase);
      end;
    // Private key, encrypted with the passphrase when one is given
    PrivKey:=BIOnew(BIOsmem);
    if PrivKey=Nil then
      Raise exception.Create('Could not allocate BIO structure for private key.');
    try
      if PEM_write_bio_PrivateKey(PrivKey,PK,Cipher,Pass,Length(APassphrase),Nil,Nil)=0 then
        RaiseErr('Could not write private key');
      Key:=GetKey(PrivKey);
      WriteKey(FNPrivate,Key,&600);
    finally
      BioFreeAll(PrivKey);
    end;
    // Public key
    PubKey:=BIOnew(BIOsmem);
    if PubKey=Nil then
      Raise exception.Create('Could not allocate BIO structure for public key.');
    try
      if PEM_write_bio_PubKey(PubKey,PK)=0 then
        RaiseErr('Could not write public key');
      Key:=GetKey(PubKey);
      WriteKey(FNPublic,Key,&644);
    finally
      BioFreeAll(PubKey);
    end;
  finally
    EvpPkeyFree(PK);
  end;
end;

Const
  FNPrivate = 'private.pem';
  FNPublic = 'public.pem';
  KeySize = 3072;

begin
  if FileExists(FNPrivate) or FileExists(FNPublic) then
    begin
    writeln(FNPrivate,' or ',FNPublic,' already exists; remove them first.');
    Halt(1);
    end;
  write('Writing private/public key of length ',KeySize,' to ',FNPrivate,'/',FNPublic,' (PEM format');
  if ParamStr(1)<>'' then
    writeln(', private key encrypted with AES-256-CBC)')
  else
    writeln(', private key not encrypted)');
  DoKey(FNPrivate,FNPublic,ParamStr(1),KeySize);
end.
