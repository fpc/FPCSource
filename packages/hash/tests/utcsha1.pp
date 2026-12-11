{ SHA-1 digests of the sha1 unit against the FIPS 180 test vectors }
unit UTCSha1;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, sha1, fpcunit, testregistry;

type

  { TTestSha1 }

  TTestSha1 = class(TTestCase)
  published
    // SHA-1 of 'abc'.
    procedure TestAbc;
    // SHA-1 of the 448-bit two-block message.
    procedure TestTwoBlocks;
    // SHA-1 of a million 'a' characters in 1000 updates.
    procedure TestMillionA;
  end;

implementation

procedure TTestSha1.TestAbc;

begin
  AssertEquals('SHA-1 of ''abc''', 'a9993e364706816aba3e25717850c26c9cd0d89d', SHA1Print(SHA1String('abc')));
end;


procedure TTestSha1.TestTwoBlocks;

begin
  AssertEquals('SHA-1 of the two-block message', '84983e441c3bd26ebaae4aa1f95129e5e54670f1',
    SHA1Print(SHA1String('abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq')));
end;


procedure TTestSha1.TestMillionA;

var
  lData: RawByteString;
  lCtx: TSHA1Context;
  lDigest: TSHA1Digest;
  i: Integer;

begin
  lData:=StringOfChar('a', 1000);
  SHA1Init(lCtx);
  for i:=0 to 999 do
    SHA1Update(lCtx, PAnsiChar(lData)^, 1000);
  SHA1Final(lCtx, lDigest);
  AssertEquals('SHA-1 of a million ''a''', '34aa973cd4c4daa4f61eeb2bdbad27316534016f', SHA1Print(lDigest));
end;


initialization
  RegisterTest(TTestSha1);
end.
