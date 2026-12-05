{
  Seals and opens 2^32+1000 zero bytes in place with ChaCha20-Poly1305 and AES-256-GCM, and compares the tags
  with values computed by OpenSSL. Needs a 64-bit target and about 4 GiB of memory.
  Usage: testlargeaead [chacha|gcm|all]; exit code 1 when a check fails.
}
program testlargeaead;

{$mode objfpc}{$H+}

uses
  SysUtils, fphashutils, fpaesgcm, fpchacha20poly1305;

{$IFDEF CPU64}
const
  DataSize = SizeInt(4294967296+1000);
  TagSize = 16;
  KeyHex = '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f';
  NonceHex = '070000004041424344454647';
  AD = 'large block';
  ChaChaTag = '151ac55e8f5d7a32662932610cc79cdf';
  GCMTag = '9881f7849b769af6c2413875d3f3ae4a';

type
  TAlgorithm = (alChaCha, alGCM);

var
  Buffer: PByte;
  Key, Nonce, AData: TBytes;
  Failures: Integer;


// True when the aLen bytes at aData are all zero
function AllZero(aData: PByte; aLen: SizeInt): Boolean;

var
  lEnd: PByte;

begin
  lEnd:=aData+aLen;
  while (aData+8<=lEnd) and (PQWord(aData)^=0) do
    Inc(aData,8);
  while (aData<lEnd) and (aData^=0) do
    Inc(aData);
  Result:=aData=lEnd;
end;


// Report the outcome of the check aName
procedure Check(const aName: String; aOK: Boolean);

begin
  if aOK then
    WriteLn('  OK    ',aName)
  else
    begin
    WriteLn('  FAIL  ',aName);
    Inc(Failures);
    end;
end;


// Seal and open the zeroed buffer with aAlgorithm and check the tag and the plaintext
procedure Run(aAlgorithm: TAlgorithm);

var
  lChaCha: TChaCha20Poly1305;
  lGCM: TAESGCM;
  lExpected: String;
  lStart: TDateTime;
  lOpened: Boolean;

begin
  if aAlgorithm=alChaCha then
    begin
    WriteLn('ChaCha20-Poly1305, ',DataSize,' bytes');
    lExpected:=ChaChaTag;
    lChaCha.Init(Key);
    end
  else
    begin
    WriteLn('AES-256-GCM, ',DataSize,' bytes');
    lExpected:=GCMTag;
    lGCM.Init(Key);
    end;
  FillChar(Buffer^,DataSize+TagSize,0);
  lStart:=Now;
  if aAlgorithm=alChaCha then
    lChaCha.Seal(PByte(Nonce),Length(Nonce),PByte(AData),Length(AData),Buffer,DataSize,Buffer)
  else
    lGCM.Seal(PByte(Nonce),Length(Nonce),PByte(AData),Length(AData),Buffer,DataSize,Buffer);
  WriteLn('  Sealed in ',FormatDateTime('n:ss',Now-lStart));
  Check('Tag matches OpenSSL',LowerCase(BytesToHexStr(BytesFromVar(Buffer+DataSize,TagSize)))=lExpected);
  lStart:=Now;
  if aAlgorithm=alChaCha then
    lOpened:=lChaCha.Open(PByte(Nonce),Length(Nonce),PByte(AData),Length(AData),Buffer,DataSize+TagSize,Buffer)
  else
    lOpened:=lGCM.Open(PByte(Nonce),Length(Nonce),PByte(AData),Length(AData),Buffer,DataSize+TagSize,Buffer);
  WriteLn('  Opened in ',FormatDateTime('n:ss',Now-lStart));
  Check('Open accepts the tag',lOpened);
  Check('Plaintext is zero again',AllZero(Buffer,DataSize));
  if aAlgorithm=alChaCha then
    lChaCha.Clear
  else
    lGCM.Clear;
end;


var
  lWhich: String;

begin
  lWhich:=LowerCase(ParamStr(1));
  if lWhich='' then
    lWhich:='all';
  if (lWhich<>'all') and (lWhich<>'chacha') and (lWhich<>'gcm') then
    begin
    WriteLn('Usage: testlargeaead [chacha|gcm|all]');
    Halt(2);
    end;
  Key:=HexStrToBytes(KeyHex);
  Nonce:=HexStrToBytes(NonceHex);
  AData:=TEncoding.ASCII.GetBytes(AD);
  Failures:=0;
  Buffer:=GetMem(DataSize+TagSize);
  try
    if lWhich<>'gcm' then
      Run(alChaCha);
    if lWhich<>'chacha' then
      Run(alGCM);
  finally
    FreeMem(Buffer);
  end;
  if Failures>0 then
    begin
    WriteLn(Failures,' check(s) failed');
    Halt(1);
    end;
  WriteLn('All checks passed');
end.
{$ELSE}
begin
  WriteLn('testlargeaead needs a 64-bit target');
end.
{$ENDIF}
