{ This file is part of the Free Component Library.

  Elliptic curve secp384r1 (NIST P-384): key generation, ECDH and ECDSA.

  See the file COPYING.FPC, included in this distribution, for details about the copyright. }

{$mode delphi}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpecc384;
{$ENDIF FPC_DOTTEDUNITS}

interface

const
  // Byte size of a coordinate, a private key and a hash of secp384r1 (ASN.1 OID 1.3.132.0.34)
  ECC384_BYTES = 48;

type
  // Compressed public key: $02 or $03, then x
  TEcc384PublicKey = array[0..ECC384_BYTES] of Byte;
  TEcc384PrivateKey = array[0..ECC384_BYTES-1] of Byte;
  TEcc384Hash = array[0..ECC384_BYTES-1] of Byte;
  TEcc384SecretKey = array[0..ECC384_BYTES-1] of Byte;
  // r then s, big-endian
  TEcc384Signature = array[0..2*ECC384_BYTES-1] of Byte;

// Compressed public key of aPrivateKey.
procedure Ecc384PublicKeyFromPrivateKey(out aPublicKey: TEcc384PublicKey; const aPrivateKey: TEcc384PrivateKey);
// True when aPrivateKey is a scalar in [1, n-1].
function Ecc384PrivateKeyValid(const aPrivateKey: TEcc384PrivateKey): Boolean;
// Compressed aPublicKey from the uncompressed point at aInput: aLen = 1+2*ECC384_BYTES, byte $04 then x and y.
// False for another length or prefix, or a point not on the curve.
function Ecc384ImportX963(aInput: PByte; aLen: Integer; out aPublicKey: TEcc384PublicKey): Boolean;
// Uncompressed point of aPublicKey into aOutput: $04, x and y. False when aLen < 1+2*ECC384_BYTES or the key is invalid.
function Ecc384ExportX963(const aPublicKey: TEcc384PublicKey; aOutput: PByte; aLen: Integer): Boolean;
// New key pair. False when no random number is available.
function Ecc384MakeKey(out aPublicKey: TEcc384PublicKey; out aPrivateKey: TEcc384PrivateKey): Boolean;
// ECDH shared secret: x of aPrivateKey times aPublicKey. False for an invalid public key.
function Ecdh384SharedSecret(const aPublicKey: TEcc384PublicKey; const aPrivateKey: TEcc384PrivateKey;
  out aSecret: TEcc384SecretKey): Boolean;
// ECDSA signature (r, s) of aHash. False when no random number is available.
function Ecdsa384Sign(const aPrivateKey: TEcc384PrivateKey; const aHash: TEcc384Hash;
  out aSignature: TEcc384Signature): Boolean;
// True when aSignature is a valid signature of aHash for aPublicKey.
function Ecdsa384Verify(const aPublicKey: TEcc384PublicKey; const aHash: TEcc384Hash;
  const aSignature: TEcc384Signature): Boolean;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.SysUtils, System.Hash.Utils;
{$ELSE FPC_DOTTEDUNITS}
uses sysutils, fphashutils;
{$ENDIF FPC_DOTTEDUNITS}

const
  ECC_BYTES = ECC384_BYTES;
  NUM_ECC_DIGITS = ECC_BYTES div 8;
  MAX_TRIES = 16;

type
  TByteBuffer = array[0..MaxInt-1] of Byte;
  PByteBuffer = ^TByteBuffer;
  TEccPublicKey = TEcc384PublicKey;
  TEccPrivateKey = TEcc384PrivateKey;
  TEccHash = TEcc384Hash;
  TEccSecretKey = TEcc384SecretKey;
  TSignature = TEcc384Signature;
  TVLI = array[0..NUM_ECC_DIGITS-1] of UInt64;
  PVLI = ^TVLI;
  TVLI2 = array[0..(2*NUM_ECC_DIGITS)-1] of UInt64;
  UInt128 = record
    m_low: UInt64;
    m_high: UInt64;
  end;
  TEccPoint = record
    x: TVLI;
    y: TVLI;
  end;
  PEccPoint = ^TEccPoint;

const
  Curve_P: TVLI = ($00000000FFFFFFFF, UInt64($FFFFFFFF00000000), UInt64($FFFFFFFFFFFFFFFE),
                   UInt64($FFFFFFFFFFFFFFFF), UInt64($FFFFFFFFFFFFFFFF), UInt64($FFFFFFFFFFFFFFFF));
  Curve_B: TVLI = ($2A85C8EDD3EC2AEF, UInt64($C656398D8A2ED19D), $0314088F5013875A,
                   $181D9C6EFE814112, UInt64($988E056BE3F82D19), UInt64($B3312FA7E23EE7E4));
  Curve_G: TEccPoint = (x: ($3A545E3872760AB7, $5502F25DBF55296C, $59F741E082542A38,
                            $6E1D3B628BA79B98, UInt64($8EB1C71EF320AD74), UInt64($AA87CA22BE8B0537));
                        y: ($7A431D7C90EA0E5F, $0A60B1CE1D7E819D, UInt64($E9DA3113B5F0B8C0),
                            UInt64($F8F41DBD289A147C), $5D9E98BF9292DC29, $3617DE4A96262C6F));
  Curve_N: TVLI = (UInt64($ECEC196ACCC52973), $581A0DB248B0A77A, UInt64($C7634D81F4372DDF),
                   UInt64($FFFFFFFFFFFFFFFF), UInt64($FFFFFFFFFFFFFFFF), UInt64($FFFFFFFFFFFFFFFF));

var
  EccGetRandomNumber: function(out VLI: TVLI): Boolean;


procedure vli_mmod_fast(out Output: TVLI; var p_product: TVLI2); forward;

{$i ecccore.inc}

// Output = p_product mod p with the NIST P-384 reduction on 32-bit words.
procedure vli_mmod_fast(out Output: TVLI; var p_product: TVLI2);

var
  C: array[0..23] of Int64;
  Acc: array[0..11] of Int64;
  I: Integer;
  Overflow: Int64;

begin
  for I := 0 to 11 do
  begin
    C[2*I] := Int64(p_product[I] and $FFFFFFFF);
    C[2*I+1] := Int64(p_product[I] shr 32);
  end;
  // t + s2
  for I := 0 to 11 do
    Acc[I] := C[I] + C[12+I];
  // 2*s1
  Acc[4] := Acc[4] + 2*C[21];
  Acc[5] := Acc[5] + 2*C[22];
  Acc[6] := Acc[6] + 2*C[23];
  // s3
  for I := 3 to 11 do
    Acc[I] := Acc[I] + C[I+9];
  Acc[0] := Acc[0] + C[21];
  Acc[1] := Acc[1] + C[22];
  Acc[2] := Acc[2] + C[23];
  // s4
  for I := 4 to 11 do
    Acc[I] := Acc[I] + C[I+8];
  Acc[3] := Acc[3] + C[20];
  Acc[1] := Acc[1] + C[23];
  // s5
  Acc[4] := Acc[4] + C[20];
  Acc[5] := Acc[5] + C[21];
  Acc[6] := Acc[6] + C[22];
  Acc[7] := Acc[7] + C[23];
  // s6
  Acc[0] := Acc[0] + C[20];
  Acc[3] := Acc[3] + C[21];
  Acc[4] := Acc[4] + C[22];
  Acc[5] := Acc[5] + C[23];
  // d1
  for I := 1 to 11 do
    Acc[I] := Acc[I] - C[I+11];
  Acc[0] := Acc[0] - C[23];
  // d2
  Acc[1] := Acc[1] - C[20];
  Acc[2] := Acc[2] - C[21];
  Acc[3] := Acc[3] - C[22];
  Acc[4] := Acc[4] - C[23];
  // d3
  Acc[3] := Acc[3] - C[23];
  Acc[4] := Acc[4] - C[23];
  Overflow := 0;
  for I := 0 to 11 do
  begin
    Overflow := Overflow + Acc[I];
    Acc[I] := Overflow and $FFFFFFFF;
    Overflow := SarInt64(Overflow, 32);
  end;
  for I := 0 to NUM_ECC_DIGITS-1 do
    Output[I] := UInt64(Acc[2*I]) or (UInt64(Acc[2*I+1]) shl 32);
  if Overflow < 0 then
  begin
    repeat
      Overflow := Overflow + vli_add(Output, Output, Curve_P);
    until not (Overflow < 0);
  end else
  begin
    while (Overflow <> 0) or (vli_cmp(Curve_P, Output) <> 1) do
      Overflow := Overflow - vli_sub(Output, Output, Curve_P);
  end;
end;


procedure Ecc384PublicKeyFromPrivateKey(out aPublicKey: TEcc384PublicKey; const aPrivateKey: TEcc384PrivateKey);

begin
  EccPublicKeyFromPrivateKey(aPublicKey, aPrivateKey);
end;


function Ecc384PrivateKeyValid(const aPrivateKey: TEcc384PrivateKey): Boolean;

begin
  Result := EccPrivateKeyValid(aPrivateKey);
end;


function Ecc384ImportX963(aInput: PByte; aLen: Integer; out aPublicKey: TEcc384PublicKey): Boolean;

begin
  Result := EccImportX963(PByteBuffer(aInput), aLen, aPublicKey);
end;


function Ecc384ExportX963(const aPublicKey: TEcc384PublicKey; aOutput: PByte; aLen: Integer): Boolean;

begin
  Result := EccExportX963(aPublicKey, PByteBuffer(aOutput), aLen);
end;


function Ecc384MakeKey(out aPublicKey: TEcc384PublicKey; out aPrivateKey: TEcc384PrivateKey): Boolean;

begin
  Result := EccMakeKey(aPublicKey, aPrivateKey);
end;


function Ecdh384SharedSecret(const aPublicKey: TEcc384PublicKey; const aPrivateKey: TEcc384PrivateKey;
  out aSecret: TEcc384SecretKey): Boolean;

begin
  Result := EcdhSharedSecret(aPublicKey, aPrivateKey, aSecret);
end;


function Ecdsa384Sign(const aPrivateKey: TEcc384PrivateKey; const aHash: TEcc384Hash;
  out aSignature: TEcc384Signature): Boolean;

begin
  Result := EcdsaSign(aPrivateKey, aHash, aSignature);
end;


function Ecdsa384Verify(const aPublicKey: TEcc384PublicKey; const aHash: TEcc384Hash;
  const aSignature: TEcc384Signature): Boolean;

begin
  Result := EcdsaVerify(aPublicKey, aHash, aSignature);
end;


initialization
  EccGetRandomNumber := @IntEccGetRandomNumber;
end.
