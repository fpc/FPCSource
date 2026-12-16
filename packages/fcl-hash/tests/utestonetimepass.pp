unit utestonetimepass;

{$mode ObjFPC}{$H+}

interface

uses
  FPCUnit, TestRegistry, Classes, SysUtils, Types, basenenc, fphashutils, onetimepass ;

type

  { TTestOnetimePass }

  TTestOnetimePass = class(TTestCase)
  Published
    Procedure Test1Interval;
    Procedure Test2Intervals;
    Procedure TestValid1;
    Procedure TestInValid1;
    Procedure TestGen;
    Procedure TestGenDefaultLength;
    Procedure TestGenCustomLength;
    Procedure TestGenTooShort;
    Procedure TestGenDiffers;
    Procedure TestGenIndependentOfRandSeed;
    Procedure TestGenCallback;
    Procedure TestGenInsecureSource;
    Procedure TestValidateRFC6238;
    Procedure TestHOTPRFC4226;
    Procedure TestHOTP64BitCounter;
    Procedure TestValidateWindow;
    Procedure TestValidateStepMinus1;
  end;

implementation

Const
  Secret = 'MFRGGZDFMZTWQ2LK';

Procedure TTestOnetimePass.Test1Interval;

begin
  AssertEquals('1 interval', 765705, HOTPCalculateToken(Secret, 1));
end;

procedure TTestOnetimePass.Test2Intervals;
begin
  AssertEquals('2 interval', 816065, HOTPCalculateToken(Secret, 2));
end;

procedure TTestOnetimePass.TestValid1;

Var
  C,Tok : LongInt;

begin
  C:=1;
  Tok:=TOTPCalculateToken(Secret);
  AssertTrue('Valid',TOTPValidate(Secret,Tok,1,C));
end;

procedure TTestOnetimePass.TestInValid1;
Var
  C,Tok : LongInt;

begin
  C:=1;
  Tok:=TOTPCalculateToken(Secret);
  AssertFalse('Invalid',TOTPValidate(Secret,Tok+1,1,C));
end;

procedure TTestOnetimePass.TestGen;

var
  lSecret : String;
  C,Tok : LongInt;

begin
  c:=1;
  lSecret:=TOTPSharedSecret();
  AssertEquals('Length',32,Length(lSecret));
  Tok:=TOTPCalculateToken(lSecret);
  AssertTrue('Valid',TOTPValidate(lSecret,Tok,1,C));
end;

procedure TTestOnetimePass.TestGenDefaultLength;

begin
  AssertEquals('default secret decodes to TOTP_SecretLength bytes', TOTP_SecretLength,
    Length(Base32.Decode(TOTPSharedSecret())));
end;


procedure TTestOnetimePass.TestGenCustomLength;

begin
  AssertEquals('a 32 byte secret decodes to 32 bytes', 32, Length(Base32.Decode(TOTPSharedSecret(Nil, 32))));
end;


procedure TTestOnetimePass.TestGenTooShort;

var
  lRaised : Boolean;

begin
  lRaised:=False;
  try
    TOTPSharedSecret(Nil, TOTP_MinSecretLength-1);
  except
    on EOTPError do
      lRaised:=True;
  end;
  AssertTrue('a secret below TOTP_MinSecretLength raises EOTPError', lRaised);
  AssertEquals('TOTP_MinSecretLength is accepted', TOTP_MinSecretLength,
    Length(Base32.Decode(TOTPSharedSecret(Nil, TOTP_MinSecretLength))));
end;


procedure TTestOnetimePass.TestGenDiffers;

begin
  AssertTrue('two generated secrets differ', TOTPSharedSecret()<>TOTPSharedSecret());
end;


procedure TTestOnetimePass.TestGenIndependentOfRandSeed;

var
  lFirst, lSecond : AnsiString;

begin
  if not OSRandomBytesAvailable then
    Ignore('no system random source on this target');
  RandSeed:=42;
  lFirst:=TOTPSharedSecret();
  RandSeed:=42;
  lSecond:=TOTPSharedSecret();
  AssertTrue('the secret does not come from the RTL Random', lFirst<>lSecond);
end;


// Fill aBytes with 1, 2, 3, ...
procedure CountingBytes(aBytes : TByteDynArray);

var
  I : Integer;

begin
  for I:=0 to Length(aBytes)-1 do
    aBytes[I]:=I+1;
end;


procedure TTestOnetimePass.TestGenCallback;

var
  lExpected : TByteDynArray;

begin
  lExpected:=[];
  SetLength(lExpected, TOTP_SecretLength);
  CountingBytes(lExpected);
  AssertEquals('the secret is made from the callback bytes', Base32.Encode(lExpected),
    TOTPSharedSecret(@CountingBytes));
end;


procedure TTestOnetimePass.TestGenInsecureSource;

var
  lSaved : TGetRandomBytes;
  lRaised : Boolean;

begin
  lSaved:=GetRandomBytes;
  lRaised:=False;
  try
    GetRandomBytes:=@InsecureRandomBytes;
    try
      TOTPSharedSecret();
    except
      on EOTPError do
        lRaised:=True;
    end;
  finally
    GetRandomBytes:=lSaved;
  end;
  AssertTrue('InsecureRandomBytes as source raises EOTPError', lRaised);
end;


procedure TTestOnetimePass.TestHOTPRFC4226;

const
  // RFC 4226 appendix D: secret '12345678901234567890', counters 0..9
  RFCSecret = 'GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ';
  Tokens: array[0..9] of LongInt = (755224, 287082, 359152, 969429, 338314, 254676, 287922, 162583, 399871, 520489);

var
  I: Integer;

begin
  for I:=0 to High(Tokens) do
    AssertEquals('HOTP token for counter '+IntToStr(I),Tokens[I],HOTPCalculateToken(RFCSecret,I));
end;


procedure TTestOnetimePass.TestHOTP64BitCounter;

const
  // RFC 4226 secret '12345678901234567890'; tokens computed with Python hmac/hashlib
  RFCSecret = 'GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ';
  Counters: array[0..3] of Int64 = (2147483648, 4294967297, 1099511627783, 4611686018427387904);
  Tokens: array[0..3] of LongInt = (197202, 108930, 658338, 109307);

var
  I: Integer;

begin
  for I:=0 to High(Counters) do
    AssertEquals('HOTP token for counter '+IntToStr(Counters[I]),Tokens[I],HOTPCalculateToken(RFCSecret,Counters[I]));
end;


procedure TTestOnetimePass.TestValidateWindow;

const
  RFCSecret = 'GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ';
  UnixTime = 1111111111;

var
  lCounter: LongInt;
  lStep: Int64;

begin
  lStep:=UnixTime div 30;
  lCounter:=12345;
  AssertTrue('Token of the next step with window 1',
             TOTPValidate(RFCSecret,HOTPCalculateToken(RFCSecret,lStep+1),1,UnixTime,lCounter));
  AssertEquals('Counter is the matching step',lStep+1,lCounter);
  AssertFalse('Token of the next step with window 0',
              TOTPValidate(RFCSecret,HOTPCalculateToken(RFCSecret,lStep+1),0,UnixTime,lCounter));
  AssertEquals('Counter after failure is the last step tried plus 1',lStep+1,lCounter);
  AssertFalse('Negative window',
              TOTPValidate(RFCSecret,HOTPCalculateToken(RFCSecret,lStep),-1,UnixTime,lCounter));
  AssertEquals('Counter for a negative window is the current step',lStep,lCounter);
end;


procedure TTestOnetimePass.TestValidateStepMinus1;

const
  RFCSecret = 'GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ';
  // HOTP token for counter $FFFFFFFFFFFFFFFF, computed with Python hmac/hashlib
  TokenMinus1 = 94451;

var
  lCounter: LongInt;

begin
  AssertTrue('Token of step -1 at Unix time 0 with window 1',TOTPValidate(RFCSecret,TokenMinus1,1,0,lCounter));
  AssertEquals('Counter is step -1',-1,lCounter);
  AssertTrue('Token of step 0 at Unix time 0',TOTPValidate(RFCSecret,755224,1,0,lCounter));
  AssertEquals('Counter is step 0',0,lCounter);
end;


procedure TTestOnetimePass.TestValidateRFC6238;

const
  // RFC 6238 appendix B, SHA-1: secret '12345678901234567890', last 6 digits of the 8 digit tokens
  RFCSecret = 'GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ';
  Times: array[0..5] of Int64 = (59, 1111111109, 1111111111, 1234567890, 2000000000, 20000000000);
  Tokens: array[0..5] of LongInt = (287082, 081804, 050471, 005924, 279037, 353130);

var
  I: Integer;
  lCounter: LongInt;

begin
  for I:=0 to High(Times) do
    begin
    lCounter:=0;
    AssertTrue('Token at Unix time '+IntToStr(Times[I]),TOTPValidate(RFCSecret,Tokens[I],0,Times[I],lCounter));
    AssertEquals('Time step at Unix time '+IntToStr(Times[I]),Times[I] div 30,lCounter);
    AssertFalse('Other token at Unix time '+IntToStr(Times[I]),TOTPValidate(RFCSecret,(Tokens[I]+1) mod 1000000,0,Times[I],lCounter));
    end;
  lCounter:=0;
  AssertTrue('Token at the 2038 Longint limit',
             TOTPValidate(RFCSecret,HOTPCalculateToken(RFCSecret,2147483648 div 30),1,2147483648,lCounter));
  AssertEquals('Time step at the 2038 Longint limit',2147483648 div 30,lCounter);
end;


initialization
  RegisterTest(TTestOnetimePass);
end.

