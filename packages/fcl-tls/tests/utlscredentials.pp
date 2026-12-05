{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    DER helpers, server credential loading and the self-signed certificate generator.
}
unit utlscredentials;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, sslbase, fphashutils, fptlskdf, fpecc, fpecdsa, fprsa, fppem,
  FpTls.Consts, FpTls.Der, FpTls.Credentials, FpTls.X509;

type

  { TTestTLSDer }

  TTestTLSDer = class(TTestCase)
  published
    procedure TestOID;
    procedure TestInvalidOID;
    procedure TestUnsigned;
    procedure TestTime;
    procedure TestLongLength;
    procedure TestReaderErrors;
    procedure TestNextElement;
  end;

  { TTestTLSCredentials }

  TTestTLSCredentials = class(TTestCase)
  private
    FCredentials: TTLSKeyCredentials;
    procedure CheckECSignature;
    procedure CheckRSASignatures(const aKeyDER: TBytes);
    procedure ExpectLoadError(const aKey: String; const aMessagePart: String);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestECSEC1PEM;
    procedure TestECPKCS8PEM;
    procedure TestECDER;
    procedure TestRSAPKCS1PEM;
    procedure TestRSAPKCS8PEM;
    procedure TestRSADER;
    procedure TestEncryptedKey;
    procedure TestUnsupportedCurve;
    procedure TestKeyMismatch;
    procedure TestCombinedPEM;
    procedure TestChainPEM;
    procedure TestChainDER;
    procedure TestNoCertificate;
    procedure TestMalformedKey;
    procedure TestValidateMissing;
    procedure TestFiles;
  end;

  { TTestTLSX509 }

  TTestTLSX509 = class(TTestCase)
  published
    procedure TestGeneratedCertificate;
    procedure TestGeneratedIPAddress;
    procedure TestVersion1;
    procedure TestRandomSerial;
    procedure TestLocalhostSubjectAltName;
    procedure TestParseIPAddress;
  end;

// Bytes of the single-byte string aText.
function TextBytes(const aText: AnsiString): TBytes;

const
  ECKeySEC1 =
    '-----BEGIN EC PRIVATE KEY-----'#10+
    'MHcCAQEEIHYGWEG2OJr0yRsZZ+xo9wV2Mhhd1OYmqsJWPTvAzVtpoAoGCCqGSM49'#10+
    'AwEHoUQDQgAEQ9rzOqYFbGlsuiHYLTiLBtgYIadMGm6XmtWLzYkUpQeyC3U6fyOz'#10+
    'mSK9CiReEknBEHsolBmrLbIv5MlGltanxA=='#10+
    '-----END EC PRIVATE KEY-----';
  ECKeyPKCS8 =
    '-----BEGIN PRIVATE KEY-----'#10+
    'MIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQgdgZYQbY4mvTJGxln'#10+
    '7Gj3BXYyGF3U5iaqwlY9O8DNW2mhRANCAARD2vM6pgVsaWy6IdgtOIsG2Bghp0wa'#10+
    'bpea1YvNiRSlB7ILdTp/I7OZIr0KJF4SScEQeyiUGastsi/kyUaW1qfE'#10+
    '-----END PRIVATE KEY-----';
  ECKeyEncrypted =
    '-----BEGIN ENCRYPTED PRIVATE KEY-----'#10+
    'MIHsMFcGCSqGSIb3DQEFDTBKMCkGCSqGSIb3DQEFDDAcBAh4yiBjHPNVVgICCAAw'#10+
    'DAYIKoZIhvcNAgkFADAdBglghkgBZQMEASoEECinqpYs9D9IWR7BbUbn4JUEgZBm'#10+
    'Zw2BJBmx7UyrJwqdlkcqLYFk/4C9yc+opQmfuPlxYtio8pS9Cwo5N1qMJcruYyNJ'#10+
    'abSkTrrIYrlcrCAGzjyZMJh5DazedTMEp6DyM4caju4whnR+Q0jx9eJwexbVRK3N'#10+
    'Srvz1G88YvrGBqDS4xhqwR1TvKUM1VGVXQJ+qQeELXgzBY4iMD7k13ET/djmJGM='#10+
    '-----END ENCRYPTED PRIVATE KEY-----';
  ECCert =
    '-----BEGIN CERTIFICATE-----'#10+
    'MIIBFjCBvaADAgECAgEHMAoGCCqGSM49BAMCMBUxEzARBgNVBAMMCmVjLmV4YW1w'#10+
    'bGUwHhcNMjYwMTAxMDAwMDAwWhcNMzUxMjMwMDAwMDAwWjAVMRMwEQYDVQQDDApl'#10+
    'Yy5leGFtcGxlMFkwEwYHKoZIzj0CAQYIKoZIzj0DAQcDQgAEQ9rzOqYFbGlsuiHY'#10+
    'LTiLBtgYIadMGm6XmtWLzYkUpQeyC3U6fyOzmSK9CiReEknBEHsolBmrLbIv5MlG'#10+
    'ltanxDAKBggqhkjOPQQDAgNIADBFAiBBIDI1wjW7VVfvOpto65NqANw13/8UMBj1'#10+
    'zfJmIK6KLgIhAJuWSXf4Hwd3NTgqeBMupt9fHRphUt9wzWmq7Ik1Bkaw'#10+
    '-----END CERTIFICATE-----';
  ECCert2 =
    '-----BEGIN CERTIFICATE-----'#10+
    'MIIBFzCBv6ADAgECAgEHMAoGCCqGSM49BAMCMBYxFDASBgNVBAMMC2VjMi5leGFt'#10+
    'cGxlMB4XDTI2MDEwMTAwMDAwMFoXDTM1MTIzMDAwMDAwMFowFjEUMBIGA1UEAwwL'#10+
    'ZWMyLmV4YW1wbGUwWTATBgcqhkjOPQIBBggqhkjOPQMBBwNCAAQfX/9sC1Mv7jw5'#10+
    'xJM7P39AIDR77UHxRwa5SqOwWjJa0cZ7G+Fx9X8vDtoAmnVzzJX73Bw8UOEFo5GU'#10+
    'kccvqPNaMAoGCCqGSM49BAMCA0cAMEQCIH9+t2AW+AvkhEwdSNSYg2Wi5RUoaUuo'#10+
    'UCvHI6sRce2AAiB9L3L2g1sSS+dfuefQIYEwR1Y96PWJPQnFQQ2n/lw1Uw=='#10+
    '-----END CERTIFICATE-----';
  P384KeyPKCS8 =
    '-----BEGIN PRIVATE KEY-----'#10+
    'MIG2AgEAMBAGByqGSM49AgEGBSuBBAAiBIGeMIGbAgEBBDC6ASddFkyA2mS/r5zt'#10+
    'MbhMc3UqfKTGICZC2FJTYXWDrhTH5SGEMSbwaPFls3shSaihZANiAAQusuegfOqP'#10+
    'w0BiXX9fNopYvWtHczaVyVkOeSM3C2e5oJ+Zrl9GqgvesABbqR+b9akRWTBO7dQZ'#10+
    '4jwuSWIAGc9ao8Z0CVyegmY2o1jetDlma3mDxNRDr1XsRbA77NtbmEg='#10+
    '-----END PRIVATE KEY-----';
  RSAKeyPKCS1 =
    '-----BEGIN RSA PRIVATE KEY-----'#10+
    'MIIEowIBAAKCAQEApmkobX3tMRYUSooM4oo79p0Y/OvBOMNSOOPMzaLxZVIvYo5R'#10+
    '510xh6A4Tx/arWAMPGBWRori4EDc/PAKOvl9nrvsUaw58onptYwf7IXR/jJQeUJz'#10+
    'G0HkIqyszKuRuHUYE2UZv/E9q502bb9qRWGxLOszISUNoSFi49sIPMzs28tdFgbm'#10+
    'ZNatudZfpYh3PshJxmApwIHnx+/bdf/CsQytFj/T9wGQTEnUgFNCMVnq4oBF5jbz'#10+
    'BA7GyAPUG7HrGdVVCRjhw2ikHFNtyfh6zu0pOWT4+FkRahSHn3A98b9yxj7X5f2v'#10+
    'hPHXjroJAQLJrhKpeCOfuwKwddpf5+vgTW+CYQIDAQABAoIBAAJwHLSi8UZEcqpn'#10+
    'ZJouiIObyFWPPiLO4L3e332dPyBbAID3AQ3szHiWUTDekHl1BGTfi/AHYZzDsoEd'#10+
    'oqa7yDp6uhL1vRkXqmX7ni2cxcdttQZbwfwynk0gPr1WX6GGTKKfGu4YEo1YtacM'#10+
    'tHm8/UehT/vSs0UKrExWhYO/hFJRfbav+SJ6qGOfpLn0Ydyed8+u03jSk4opA4VM'#10+
    '+jKH74Zo8+C2LD8X94MrQcnWECc2qPPmze5VD5/wceg+RRgWxH0A1PAnQi2+awBo'#10+
    'AgGtxOo6OBUI6ufleE+DsM+LwFLzYJqrYunP60p8GHlUHnAdAE7aDJl1tofu/NKT'#10+
    'KDkGrqECgYEA2XW/cq78NXhANf1PEJCSscSo2GnDmgnIcvgngLak0e0bfxLdYLMd'#10+
    'sw8+eXeKluUFs9bP0YqIHvW7MXqFIWzBsoVMCFvZbP3mHkocLFBiNBWzO8AYgzSd'#10+
    '1n9l18Ra6owERF5s5/yXxM71hWAzOLcmcRKJ/4Gh45wsNAuSHXrYF9ECgYEAw+dJ'#10+
    'ZjEGqnD4wa2HI9J7vI/LVypFBdsRurr4fMStXY0zlhJ9DV105JSBNvQKuSL1AqEM'#10+
    'dDG0QtWhoZzlG2+4ud94NZArG0FUe06qGmJ5EXhQb5hwkKh7VgqLB20zgaypA5Gz'#10+
    'ODLGO02DRFtLi7QMNCuDLNY1LMx6JKUhQXUP9ZECgYBarKVyrZJOvWCQ4pnYP2Bb'#10+
    'rbP14UwFa/TgM6dNHVtmiWbAut4CV02X/1A+l+D7AG47SeQH7KrLtg0jGYJvqIiv'#10+
    '5rMIfTwRHWGZ2a8brzzzmOTOkk/mTcdOzHpr2N1MFawl0fW5WfLyxpVL0wwopv3p'#10+
    'giB2oNgfL1yjKvv3POTkMQKBgGhddSrt/2EZ4kw8B/y7i5P+/xMmv7LI7H8QUIUX'#10+
    'ukxWhx7yJpDSMw37V4NRK81JpEGMTrgwKppYeU1B6oRdVoofVUkjzvMsMLeoRtLb'#10+
    'lygJcsCg84b9WweRglOoh4IT28689j+APT8mokHuaSa5+q5oZ++hBp8hKAkRt8/J'#10+
    'b4EhAoGBAJklNOX6QZ72sJ/64jzJDqTSyEtDiAGVc9eEkvwrUGwiCLMOcunpG771'#10+
    'vRFDNwizRiwnF4liJ7mLxWI9VWvgRJIS2X6/RqqEIVTHIuKPAnCyqJIphcdbYNCp'#10+
    '9YoOw0n4xasEw+aHBqeG262SQP5gTAKgVK6QFr/0K75X/qZqC4U3'#10+
    '-----END RSA PRIVATE KEY-----';
  RSAKeyPKCS8 =
    '-----BEGIN PRIVATE KEY-----'#10+
    'MIIEvQIBADANBgkqhkiG9w0BAQEFAASCBKcwggSjAgEAAoIBAQCmaShtfe0xFhRK'#10+
    'igziijv2nRj868E4w1I448zNovFlUi9ijlHnXTGHoDhPH9qtYAw8YFZGiuLgQNz8'#10+
    '8Ao6+X2eu+xRrDnyiem1jB/shdH+MlB5QnMbQeQirKzMq5G4dRgTZRm/8T2rnTZt'#10+
    'v2pFYbEs6zMhJQ2hIWLj2wg8zOzby10WBuZk1q251l+liHc+yEnGYCnAgefH79t1'#10+
    '/8KxDK0WP9P3AZBMSdSAU0IxWerigEXmNvMEDsbIA9QbsesZ1VUJGOHDaKQcU23J'#10+
    '+HrO7Sk5ZPj4WRFqFIefcD3xv3LGPtfl/a+E8deOugkBAsmuEql4I5+7ArB12l/n'#10+
    '6+BNb4JhAgMBAAECggEAAnActKLxRkRyqmdkmi6Ig5vIVY8+Is7gvd7ffZ0/IFsA'#10+
    'gPcBDezMeJZRMN6QeXUEZN+L8AdhnMOygR2iprvIOnq6EvW9GReqZfueLZzFx221'#10+
    'BlvB/DKeTSA+vVZfoYZMop8a7hgSjVi1pwy0ebz9R6FP+9KzRQqsTFaFg7+EUlF9'#10+
    'tq/5InqoY5+kufRh3J53z67TeNKTiikDhUz6Mofvhmjz4LYsPxf3gytBydYQJzao'#10+
    '8+bN7lUPn/Bx6D5FGBbEfQDU8CdCLb5rAGgCAa3E6jo4FQjq5+V4T4Owz4vAUvNg'#10+
    'mqti6c/rSnwYeVQecB0ATtoMmXW2h+780pMoOQauoQKBgQDZdb9yrvw1eEA1/U8Q'#10+
    'kJKxxKjYacOaCchy+CeAtqTR7Rt/Et1gsx2zDz55d4qW5QWz1s/Rioge9bsxeoUh'#10+
    'bMGyhUwIW9ls/eYeShwsUGI0FbM7wBiDNJ3Wf2XXxFrqjAREXmzn/JfEzvWFYDM4'#10+
    'tyZxEon/gaHjnCw0C5IdetgX0QKBgQDD50lmMQaqcPjBrYcj0nu8j8tXKkUF2xG6'#10+
    'uvh8xK1djTOWEn0NXXTklIE29Aq5IvUCoQx0MbRC1aGhnOUbb7i533g1kCsbQVR7'#10+
    'TqoaYnkReFBvmHCQqHtWCosHbTOBrKkDkbM4MsY7TYNEW0uLtAw0K4Ms1jUszHok'#10+
    'pSFBdQ/1kQKBgFqspXKtkk69YJDimdg/YFuts/XhTAVr9OAzp00dW2aJZsC63gJX'#10+
    'TZf/UD6X4PsAbjtJ5Afsqsu2DSMZgm+oiK/mswh9PBEdYZnZrxuvPPOY5M6ST+ZN'#10+
    'x07MemvY3UwVrCXR9blZ8vLGlUvTDCim/emCIHag2B8vXKMq+/c85OQxAoGAaF11'#10+
    'Ku3/YRniTDwH/LuLk/7/Eya/ssjsfxBQhRe6TFaHHvImkNIzDftXg1ErzUmkQYxO'#10+
    'uDAqmlh5TUHqhF1Wih9VSSPO8ywwt6hG0tuXKAlywKDzhv1bB5GCU6iHghPbzrz2'#10+
    'P4A9PyaiQe5pJrn6rmhn76EGnyEoCRG3z8lvgSECgYEAmSU05fpBnvawn/riPMkO'#10+
    'pNLIS0OIAZVz14SS/CtQbCIIsw5y6ekbvvW9EUM3CLNGLCcXiWInuYvFYj1Va+BE'#10+
    'khLZfr9GqoQhVMci4o8CcLKokimFx1tg0Kn1ig7DSfjFqwTD5ocGp4bbrZJA/mBM'#10+
    'AqBUrpAWv/Qrvlf+pmoLhTc='#10+
    '-----END PRIVATE KEY-----';
  RSACert =
    '-----BEGIN CERTIFICATE-----'#10+
    'MIICpTCCAY2gAwIBAgIBBzANBgkqhkiG9w0BAQsFADAWMRQwEgYDVQQDDAtyc2Eu'#10+
    'ZXhhbXBsZTAeFw0yNjAxMDEwMDAwMDBaFw0zNTEyMzAwMDAwMDBaMBYxFDASBgNV'#10+
    'BAMMC3JzYS5leGFtcGxlMIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEA'#10+
    'pmkobX3tMRYUSooM4oo79p0Y/OvBOMNSOOPMzaLxZVIvYo5R510xh6A4Tx/arWAM'#10+
    'PGBWRori4EDc/PAKOvl9nrvsUaw58onptYwf7IXR/jJQeUJzG0HkIqyszKuRuHUY'#10+
    'E2UZv/E9q502bb9qRWGxLOszISUNoSFi49sIPMzs28tdFgbmZNatudZfpYh3PshJ'#10+
    'xmApwIHnx+/bdf/CsQytFj/T9wGQTEnUgFNCMVnq4oBF5jbzBA7GyAPUG7HrGdVV'#10+
    'CRjhw2ikHFNtyfh6zu0pOWT4+FkRahSHn3A98b9yxj7X5f2vhPHXjroJAQLJrhKp'#10+
    'eCOfuwKwddpf5+vgTW+CYQIDAQABMA0GCSqGSIb3DQEBCwUAA4IBAQCjMUAg8Aib'#10+
    'VJdW4SYq+sfYF9t4sACytx8W9xy23U8aNH0U6Zevd+jrCanUWGwJ2MjhANRx4qRh'#10+
    'jyX55Zm7x3QZUqfJ8BmQQUDihlz/w/PBjqxH6Gz+D6jHm4TXgezkCwfQ0YOsficF'#10+
    '8uRqdMtqh2B61EdrxbyMaEAKruNgLxNEYs3u4+jHT2ZPXj4uUyskzyaRvQuj9hJ9'#10+
    '+OGZcf0/210d5iNbMauV2Oe8lkbE/3jMNqMAnzbpq8qKDnBKfAChlCxs8Bl9iRQG'#10+
    'sf5fQiFUc+hlBU6tbza6ta2k9RtTq3vCljWUGc1iq9ddMr5RzJgnaPcaUvicBtDL'#10+
    'veIBae7T6H00'#10+
    '-----END CERTIFICATE-----';
  ECPrivateHex = '76065841b6389af4c91b1967ec68f7057632185dd4e626aac2563d3bc0cd5b69';

implementation


function TextBytes(const aText: AnsiString): TBytes;

begin
  Result:=nil;
  SetLength(Result,Length(aText));
  if Length(aText)>0 then
    Move(aText[1],Result[0],Length(aText));
end;


// Lower case hex of aBytes.
function Hex(const aBytes: TBytes): String;

begin
  Result:=LowerCase(BytesToHexStr(aBytes));
end;


// DER of the first PEM block between aBegin and aEnd lines of aText.
function PemBlock(const aText, aLabel: String): TBytes;

begin
  Result:=PemToDER(aText,'-----BEGIN '+aLabel+'-----','-----END '+aLabel+'-----');
end;


// Contents of the TBSCertificate, signature algorithm and signature value of the DER certificate aCert.
procedure SplitCertificate(const aCert: TBytes; out aTBS: TBytes; out aSignature: TBytes);

var
  R, lCert, lBits: TDerReader;

begin
  R.Init(aCert);
  lCert:=R.Expect(DerSequence);
  aTBS:=lCert.NextElement;
  lCert.Expect(DerSequence);
  lBits:=lCert.Expect(DerBitString);
  aSignature:=lBits.Bytes;
  aSignature:=Copy(aSignature,1,Length(aSignature)-1);
end;


// Uncompressed EC public key point of the DER certificate aCert.
function CertificatePoint(const aCert: TBytes): TBytes;

var
  R, lCert, lTBS, lDummy, lInfo, lBits: TDerReader;
  lTag: Byte;
  I: Integer;

begin
  R.Init(aCert);
  lCert:=R.Expect(DerSequence);
  lTBS:=lCert.Expect(DerSequence);
  lTBS.Optional(DerContext,lDummy);
  for I:=1 to 5 do
    lTBS.Next(lTag);
  lInfo:=lTBS.Expect(DerSequence);
  lInfo.Expect(DerSequence);
  lBits:=lInfo.Expect(DerBitString);
  Result:=lBits.Bytes;
  Result:=Copy(Result,1,Length(Result)-1);
end;


{ TTestTLSDer }

procedure TTestTLSDer.TestOID;

begin
  AssertEquals('secp256r1','06082a8648ce3d030107',Hex(DerEncodeOID(OIDSecp256r1)));
  AssertEquals('Large first arcs','0603883703',Hex(DerEncodeOID('2.999.3')));
  AssertEquals('Decoded secp256r1',OIDSecp256r1,DerDecodeOID(HexStrToBytes('2a8648ce3d030107')));
  AssertEquals('Decoded 2.999.3','2.999.3',DerDecodeOID(HexStrToBytes('883703')));
  AssertEquals('Round trip of a 32-bit arc','1.3.6.1.4294967295',
    DerDecodeOID(Copy(DerEncodeOID('1.3.6.1.4294967295'),2,MaxInt)));
end;


procedure TTestTLSDer.TestInvalidOID;

const
  Invalid: array[0..4] of String = ('1', '3.1', '1.40', '1.2.x', '1.2.4294967296');

var
  I: Integer;

begin
  for I:=0 to High(Invalid) do
    try
      DerEncodeOID(Invalid[I]);
      Fail('EDerError for OID '+Invalid[I]);
    except
      on E: EDerError do ;
    end;
  try
    DerDecodeOID(HexStrToBytes('2a86'));
    Fail('EDerError for a truncated OID');
  except
    on E: EDerError do ;
  end;
end;


procedure TTestTLSDer.TestUnsigned;

begin
  AssertEquals('High bit gets a zero byte','02020080',Hex(DerUnsigned([$80])));
  AssertEquals('Leading zeros removed','020105',Hex(DerUnsigned([0,0,5])));
  AssertEquals('Zero','020100',Hex(DerUnsigned([0,0])));
  AssertEquals('Small integer','0202012c',Hex(DerSmallInt(300)));
end;


procedure TTestTLSDer.TestTime;

begin
  AssertEquals('UTCTime before 2050','170d'+Hex(TextBytes('261205010203Z')),
    Hex(DerTime(EncodeDate(2026,12,5)+EncodeTime(1,2,3,0))));
  AssertEquals('GeneralizedTime from 2050','180f'+Hex(TextBytes('20500101000000Z')),
    Hex(DerTime(EncodeDate(2050,1,1))));
end;


procedure TTestTLSDer.TestLongLength;

var
  lContent, lEncoded: TBytes;
  R: TDerReader;

begin
  SetLength(lContent,300);
  FillChar(lContent[0],300,$41);
  lEncoded:=DerEncode(DerOctetString,lContent);
  AssertEquals('Two-byte length','0482012c',Hex(Copy(lEncoded,0,4)));
  R.Init(lEncoded);
  AssertEquals('Contents read back',300,Length(R.Expect(DerOctetString).Bytes));
  AssertTrue('Reader at end',R.AtEnd);
end;


procedure TTestTLSDer.TestReaderErrors;

const
  Malformed: array[0..3] of String = ('3005020101', '3080', '3084000000010500', '30');

var
  R: TDerReader;
  lTag: Byte;
  I: Integer;

begin
  for I:=0 to High(Malformed) do
    begin
    R.Init(HexStrToBytes(Malformed[I]));
    try
      R.Next(lTag);
      Fail('EDerError for '+Malformed[I]);
    except
      on E: EDerError do ;
    end;
    end;
  R.Init(HexStrToBytes('020101'));
  try
    R.Expect(DerSequence);
    Fail('EDerError for an unexpected tag');
  except
    on E: EDerError do ;
  end;
  R.Init(HexStrToBytes('0205ff00000000'));
  try
    R.ReadSmallInt;
    Fail('EDerError for an integer above 2^31-1');
  except
    on E: EDerError do ;
  end;
end;


procedure TTestTLSDer.TestNextElement;

var
  R: TDerReader;
  lInner: TDerReader;

begin
  R.Init(HexStrToBytes('3003020107050004020a0b'));
  AssertEquals('First element','3003020107',Hex(R.NextElement));
  AssertTrue('Optional NULL present',R.Optional(DerNull,lInner));
  AssertFalse('Optional BOOLEAN absent',R.Optional(DerBoolean,lInner));
  AssertEquals('Octet string','0a0b',Hex(R.Expect(DerOctetString).Bytes));
  R.ExpectEnd;
end;


{ TTestTLSCredentials }

procedure TTestTLSCredentials.SetUp;

begin
  FCredentials:=TTLSKeyCredentials.Create;
end;


procedure TTestTLSCredentials.TearDown;

begin
  FreeAndNil(FCredentials);
end;


procedure TTestTLSCredentials.CheckECSignature;

var
  lPrivate: TEccPrivateKey;
  lPublic: TEccPublicKey;
  lKey, lContent, lSignature, lHash: TBytes;
  lEccHash: TEccHash;
  lRaw: TEccSignature;

begin
  FCredentials.Validate;
  AssertTrue('EC key',FCredentials.KeyType=tktECDSA);
  AssertEquals('One signature scheme',1,Length(FCredentials.SignatureSchemes));
  AssertEquals('ecdsa_secp256r1_sha256',TLSSigEcdsaSecp256r1Sha256,FCredentials.SignatureSchemes[0]);
  lKey:=HexStrToBytes(ECPrivateHex);
  Move(lKey[0],lPrivate,SizeOf(lPrivate));
  EccPublicKeyFromPrivateKey(lPublic,lPrivate);
  lContent:=TextBytes('content to sign');
  lSignature:=FCredentials.Sign(TLSSigEcdsaSecp256r1Sha256,lContent);
  AssertTrue('DER signature',TECDSA.SignatureFromDER(lSignature,lRaw));
  lHash:=TTLS.Hash(thaSHA256,lContent);
  Move(lHash[0],lEccHash,SizeOf(lEccHash));
  AssertTrue('Signature verifies',EcdsaVerify(lPublic,lEccHash,lRaw));
  AssertEquals('No RSA signature from an EC key',0,Length(FCredentials.Sign(TLSSigRsaPssRsaeSha256,lContent)));
end;


procedure TTestTLSCredentials.CheckRSASignatures(const aKeyDER: TBytes);

var
  lRSA: TRSA;
  lContent, lSignature: TBytes;
  lHashInfo: TRSAHashFuncInfo;
  I: Integer;

begin
  FCredentials.Validate;
  AssertTrue('RSA key',FCredentials.KeyType=tktRSA);
  AssertEquals('Three signature schemes for RSA-2048',3,Length(FCredentials.SignatureSchemes));
  lContent:=TextBytes('content to sign');
  RSACreate(lRSA);
  try
    RSAInitFromPrivateKeyDER(lRSA,aKeyDER);
    for I:=0 to 2 do
      begin
      lSignature:=FCredentials.Sign(FCredentials.SignatureSchemes[I],lContent);
      AssertEquals('Signature length',256,Length(lSignature));
      case I of
        0: lHashInfo.UseSHA256;
        1: lHashInfo.UseSHA384;
      else
        lHashInfo.UseSHA512;
      end;
      AssertEquals('PSS signature verifies for scheme '+IntToStr(I),0,RSASSA_PSS_Verify(lRSA,PByte(lContent),
        Length(lContent),@lHashInfo,PByte(lSignature),RSA_PSS_SaltLen_HashLen));
      end;
  finally
    RSAFree(lRSA);
  end;
  AssertEquals('No ECDSA signature from an RSA key',0,Length(FCredentials.Sign(TLSSigEcdsaSecp256r1Sha256,lContent)));
end;


procedure TTestTLSCredentials.ExpectLoadError(const aKey: String; const aMessagePart: String);

begin
  try
    FCredentials.LoadPrivateKey(TextBytes(aKey));
    Fail('ETLSCredentials expected');
  except
    on E: ETLSCredentials do
      AssertTrue('Message "'+E.Message+'" contains "'+aMessagePart+'"',Pos(aMessagePart,E.Message)>0);
  end;
  AssertTrue('No key after a failed load',FCredentials.KeyType=tktNone);
end;


procedure TTestTLSCredentials.TestECSEC1PEM;

begin
  FCredentials.LoadCertificates(TextBytes(ECCert));
  FCredentials.LoadPrivateKey(TextBytes(ECKeySEC1));
  CheckECSignature;
end;


procedure TTestTLSCredentials.TestECPKCS8PEM;

begin
  FCredentials.LoadCertificates(TextBytes(ECCert));
  FCredentials.LoadPrivateKey(TextBytes(ECKeyPKCS8));
  CheckECSignature;
end;


procedure TTestTLSCredentials.TestECDER;

begin
  FCredentials.LoadCertificates(PemBlock(ECCert,'CERTIFICATE'));
  FCredentials.LoadPrivateKey(PemBlock(ECKeySEC1,'EC PRIVATE KEY'));
  CheckECSignature;
  FCredentials.LoadPrivateKey(PemBlock(ECKeyPKCS8,'PRIVATE KEY'));
  CheckECSignature;
end;


procedure TTestTLSCredentials.TestRSAPKCS1PEM;

begin
  FCredentials.LoadCertificates(TextBytes(RSACert));
  FCredentials.LoadPrivateKey(TextBytes(RSAKeyPKCS1));
  CheckRSASignatures(PemBlock(RSAKeyPKCS1,'RSA PRIVATE KEY'));
end;


procedure TTestTLSCredentials.TestRSAPKCS8PEM;

begin
  FCredentials.LoadCertificates(TextBytes(RSACert));
  FCredentials.LoadPrivateKey(TextBytes(RSAKeyPKCS8));
  CheckRSASignatures(PemBlock(RSAKeyPKCS1,'RSA PRIVATE KEY'));
end;


procedure TTestTLSCredentials.TestRSADER;

begin
  FCredentials.LoadCertificates(PemBlock(RSACert,'CERTIFICATE'));
  FCredentials.LoadPrivateKey(PemBlock(RSAKeyPKCS8,'PRIVATE KEY'));
  CheckRSASignatures(PemBlock(RSAKeyPKCS1,'RSA PRIVATE KEY'));
  FCredentials.LoadPrivateKey(PemBlock(RSAKeyPKCS1,'RSA PRIVATE KEY'));
  CheckRSASignatures(PemBlock(RSAKeyPKCS1,'RSA PRIVATE KEY'));
end;


procedure TTestTLSCredentials.TestEncryptedKey;

begin
  ExpectLoadError(ECKeyEncrypted,'Encrypted');
end;


procedure TTestTLSCredentials.TestUnsupportedCurve;

begin
  ExpectLoadError(P384KeyPKCS8,'P-256');
end;


procedure TTestTLSCredentials.TestKeyMismatch;

begin
  FCredentials.LoadCertificates(TextBytes(ECCert2));
  FCredentials.LoadPrivateKey(TextBytes(ECKeySEC1));
  try
    FCredentials.Validate;
    Fail('Key of another EC certificate rejected');
  except
    on E: ETLSCredentials do ;
  end;
  FCredentials.LoadCertificates(TextBytes(RSACert));
  try
    FCredentials.Validate;
    Fail('EC key with an RSA certificate rejected');
  except
    on E: ETLSCredentials do ;
  end;
  FCredentials.LoadPrivateKey(TextBytes(RSAKeyPKCS1));
  FCredentials.LoadCertificates(TextBytes(ECCert));
  try
    FCredentials.Validate;
    Fail('RSA key with an EC certificate rejected');
  except
    on E: ETLSCredentials do ;
  end;
end;


procedure TTestTLSCredentials.TestCombinedPEM;

var
  lData: TBytes;

begin
  lData:=TextBytes(ECKeySEC1+#10+ECCert+#10);
  FCredentials.LoadCertificates(lData);
  FCredentials.LoadPrivateKey(lData);
  CheckECSignature;
end;


procedure TTestTLSCredentials.TestChainPEM;

begin
  FCredentials.LoadCertificates(TextBytes(ECCert+#10+ECCert2+#10));
  AssertEquals('Two certificates',2,Length(FCredentials.CertificateChain));
  AssertEquals('Order kept',Hex(PemBlock(ECCert2,'CERTIFICATE')),Hex(FCredentials.CertificateChain[1]));
  FCredentials.LoadPrivateKey(TextBytes(ECKeySEC1));
  FCredentials.Validate;
end;


procedure TTestTLSCredentials.TestChainDER;

begin
  FCredentials.LoadCertificates(Concat(PemBlock(ECCert,'CERTIFICATE'),PemBlock(RSACert,'CERTIFICATE')));
  AssertEquals('Two DER certificates',2,Length(FCredentials.CertificateChain));
  AssertEquals('First certificate',Hex(PemBlock(ECCert,'CERTIFICATE')),Hex(FCredentials.CertificateChain[0]));
end;


procedure TTestTLSCredentials.TestNoCertificate;

const
  Inputs: array[0..3] of String = ('', '-----BEGIN PRIVATE KEY-----'#10'AAAA'#10'-----END PRIVATE KEY-----', 'garbage',
    #$30#$05#$02#$01);

var
  I: Integer;

begin
  for I:=0 to High(Inputs) do
    try
      FCredentials.LoadCertificates(TextBytes(Inputs[I]));
      Fail('ETLSCredentials for certificate input '+IntToStr(I));
    except
      on E: ETLSCredentials do ;
    end;
end;


procedure TTestTLSCredentials.TestMalformedKey;

begin
  ExpectLoadError('',' key');
  ExpectLoadError(#$30#$03#$02#$01#$05,'private key');
  ExpectLoadError('-----BEGIN CERTIFICATE-----'#10'AAAA'#10'-----END CERTIFICATE-----','private key');
end;


procedure TTestTLSCredentials.TestValidateMissing;

begin
  try
    FCredentials.Validate;
    Fail('Validate without a chain');
  except
    on E: ETLSCredentials do ;
  end;
  FCredentials.LoadCertificates(TextBytes(ECCert));
  try
    FCredentials.Validate;
    Fail('Validate without a key');
  except
    on E: ETLSCredentials do ;
  end;
end;


procedure TTestTLSCredentials.TestFiles;

var
  lCertFile, lKeyFile: String;
  lList: TStringList;

begin
  lCertFile:=GetTempFileName(GetTempDir,'tlscert');
  lKeyFile:=GetTempFileName(GetTempDir,'tlskey');
  lList:=TStringList.Create;
  try
    lList.Text:=ECCert;
    lList.SaveToFile(lCertFile);
    lList.Text:=ECKeyPKCS8;
    lList.SaveToFile(lKeyFile);
    FCredentials.LoadCertificatesFromFile(lCertFile);
    FCredentials.LoadPrivateKeyFromFile(lKeyFile);
    CheckECSignature;
  finally
    lList.Free;
    DeleteFile(lCertFile);
    DeleteFile(lKeyFile);
  end;
end;


{ TTestTLSX509 }

procedure TTestTLSX509.TestGeneratedCertificate;

var
  lGenerator: TTLSX509Certificate;
  lPair: TCertAndKey;
  lCredentials: TTLSKeyCredentials;
  lTBS, lSignature, lHash, lPoint: TBytes;
  lRaw: TEccSignature;
  lEccHash: TEccHash;
  lPublic: TEccPublicKey;
  R, lFields: TDerReader;

begin
  lGenerator:=TTLSX509Certificate.Create;
  try
    lGenerator.HostName:='www.example.org';
    lGenerator.Organization:='Free Pascal';
    lGenerator.Country:='BE';
    lPair:=lGenerator.CreateCertificateAndKey;
  finally
    lGenerator.Free;
  end;
  lCredentials:=TTLSKeyCredentials.Create;
  try
    lCredentials.LoadCertificates(lPair.Certificate);
    lCredentials.LoadPrivateKey(lPair.PrivateKey);
    lCredentials.Validate;
    AssertTrue('EC P-256 key',lCredentials.KeyType=tktECDSA);
  finally
    lCredentials.Free;
  end;
  SplitCertificate(lPair.Certificate,lTBS,lSignature);
  R.Init(lTBS);
  lFields:=R.Expect(DerSequence);
  AssertEquals('Version 3','a003020102',Hex(lFields.NextElement));
  AssertTrue('Host name in subjectAltName',Pos(Hex(TextBytes('www.example.org')),Hex(lTBS))>0);
  AssertTrue('Common name is the host name',Pos('0c0f'+Hex(TextBytes('www.example.org')),Hex(lTBS))>0);
  AssertTrue('Organization',Pos('0c0b'+Hex(TextBytes('Free Pascal')),Hex(lTBS))>0);
  AssertTrue('Country as PrintableString',Pos('1302'+Hex(TextBytes('BE')),Hex(lTBS))>0);
  AssertTrue('serverAuth extended key usage',Pos(Hex(DerEncodeOID(OIDServerAuth)),Hex(lTBS))>0);
  AssertTrue('Signature in DER',TECDSA.SignatureFromDER(lSignature,lRaw));
  lPoint:=CertificatePoint(lPair.Certificate);
  AssertTrue('Public key point',EccImportX963(PByteBuffer(PByte(lPoint)),Length(lPoint),lPublic));
  lHash:=TTLS.Hash(thaSHA256,lTBS);
  Move(lHash[0],lEccHash,SizeOf(lEccHash));
  AssertTrue('Self-signature verifies',EcdsaVerify(lPublic,lEccHash,lRaw));
end;


procedure TTestTLSX509.TestGeneratedIPAddress;

var
  lGenerator: TTLSX509Certificate;
  lPair: TCertAndKey;

begin
  lGenerator:=TTLSX509Certificate.Create;
  try
    lGenerator.HostName:='192.168.1.10';
    lPair:=lGenerator.CreateCertificateAndKey;
  finally
    lGenerator.Free;
  end;
  AssertTrue('iPAddress entry',Pos('8704c0a8010a',Hex(lPair.Certificate))>0);
end;


procedure TTestTLSX509.TestVersion1;

var
  lGenerator: TTLSX509Certificate;
  lPair: TCertAndKey;
  lTBS, lSignature: TBytes;
  R, lFields: TDerReader;

begin
  lGenerator:=TTLSX509Certificate.Create;
  try
    lGenerator.Version:=1;
    lGenerator.Serial:=1234;
    lPair:=lGenerator.CreateCertificateAndKey;
  finally
    lGenerator.Free;
  end;
  SplitCertificate(lPair.Certificate,lTBS,lSignature);
  R.Init(lTBS);
  lFields:=R.Expect(DerSequence);
  AssertEquals('Serial first, no version field','020204d2',Hex(lFields.NextElement));
  AssertEquals('No subjectAltName',0,Pos(Hex(DerEncodeOID(OIDSubjectAltName)),Hex(lTBS)));
end;


procedure TTestTLSX509.TestRandomSerial;

var
  lGenerator: TTLSX509Certificate;
  lFirst, lSecond, lTBS, lSignature: TBytes;
  R, lFields: TDerReader;

begin
  lGenerator:=TTLSX509Certificate.Create;
  try
    SplitCertificate(lGenerator.CreateCertificateAndKey.Certificate,lTBS,lSignature);
    R.Init(lTBS);
    lFields:=R.Expect(DerSequence);
    lFields.NextElement;
    lFirst:=lFields.NextElement;
    SplitCertificate(lGenerator.CreateCertificateAndKey.Certificate,lTBS,lSignature);
    R.Init(lTBS);
    lFields:=R.Expect(DerSequence);
    lFields.NextElement;
    lSecond:=lFields.NextElement;
  finally
    lGenerator.Free;
  end;
  AssertEquals('16-byte positive serial',18,Length(lFirst));
  AssertTrue('Serials differ',Hex(lFirst)<>Hex(lSecond));
end;


procedure TTestTLSX509.TestLocalhostSubjectAltName;

begin
  AssertEquals('localhost, 127.0.0.1 and ::1','3023'+'8209'+Hex(TextBytes('localhost'))+'87047f000001'
    +'871000000000000000000000000000000001',Hex(TLSSubjectAltName('')));
  AssertEquals('DNS name','300d820b'+Hex(TextBytes('example.org')),Hex(TLSSubjectAltName('example.org')));
end;


procedure TTestTLSX509.TestParseIPAddress;

begin
  AssertEquals('IPv4','c0a8010a',Hex(TLSParseIPAddress('192.168.1.10')));
  AssertEquals('IPv6 loopback','00000000000000000000000000000001',Hex(TLSParseIPAddress('::1')));
  AssertEquals('IPv6 with gap','20010db80000000000080800200c417a',
    Hex(TLSParseIPAddress('2001:db8::8:800:200c:417a')));
  AssertEquals('IPv6 gap at the end','fe800000000000000000000000000000',Hex(TLSParseIPAddress('fe80::')));
  AssertEquals('Full IPv6','00010002000300040005000600070008',Hex(TLSParseIPAddress('1:2:3:4:5:6:7:8')));
  AssertEquals('Three parts','',Hex(TLSParseIPAddress('1.2.3')));
  AssertEquals('Octet above 255','',Hex(TLSParseIPAddress('256.1.1.1')));
  AssertEquals('Two gaps','',Hex(TLSParseIPAddress('1::2::3')));
  AssertEquals('Host name','',Hex(TLSParseIPAddress('example.org')));
  AssertEquals('Group of five digits','',Hex(TLSParseIPAddress('12345::1')));
end;


initialization
  RegisterTests([TTestTLSDer,TTestTLSCredentials,TTestTLSX509]);
end.
