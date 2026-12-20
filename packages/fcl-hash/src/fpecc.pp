{ This file is part of the Free Component Library.

  Elliptic curve crypto hashing

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{
  Part of this code is based on earlier work by Wolfgang Erhardt.
}


{$mode delphi}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpECC;
{$ENDIF FPC_DOTTEDUNITS}

interface

const
  // Byte size of a coordinate of secp256r1 (NIST P-256, ASN.1 OID 1.2.840.10045.3.1.7), the only curve of this unit
  secp256r1 = 32;
  // Byte size of a coordinate of the curve in use
  ECC_CURVE = secp256r1;
  // Byte size of a coordinate, a private key and a hash
  ECC_BYTES = ECC_CURVE;
  // Number of 64-bit digits in a coordinate
  NUM_ECC_DIGITS = ECC_BYTES div 8;
  MAX_TRIES = 16;

type
  UInt32 = Cardinal;
  {$IFNDEF POSIX}
    Int32 = LongInt;
  {$ENDIF}
  UInt64 = QWord;

  TByteBuffer = array[0..MaxInt-1] of Byte;
  PByteBuffer = ^TByteBuffer;

  TEccPublicKey = array[0..ECC_BYTES] of Byte;
  TEccPrivateKey = array[0..ECC_BYTES-1] of Byte;
  PEccPrivateKey = ^TEccPrivateKey;
  TEccHash = array[0..ECC_BYTES-1] of Byte;
  PEccHash = ^TEccHash;
  TEccSecretKey = array[0..ECC_BYTES-1] of Byte;
  TEccSignature = array[0..2*ECC_BYTES-1] of Byte;

  TVLI = array[0..NUM_ECC_DIGITS-1] of UInt64;
  PVLI = ^TVLI;
  TVLI2 = array[0..(2*NUM_ECC_DIGITS)-1] of UInt64;

  TEccGetRandomNumber = function(out VLI: TVLI): Boolean;

  TPublicKey = TECCPublicKey;
  TPrivateKey = TECCPrivateKey;
  TSignature = TEccSignature;
  PPrivateKey = PEccPrivateKey;


// Util function to work with ASN.1
procedure EccPublicKeyFromPrivateKey(out PublicKey: TEccPublicKey; const PrivateKey: TEccPrivateKey);
// True when PrivateKey is a scalar in [1, n-1].
function EccPrivateKeyValid(const aPrivateKey: TEccPrivateKey): Boolean;
// Compressed PublicKey from an uncompressed point: InputLen = 1+2*ECC_BYTES, byte $04 then x and y.
// False for another length or prefix, or a point not on the curve.
function EccImportX963(Input: PByteBuffer; InputLen: Integer; out PublicKey: TEccPublicKey): Boolean;
function EccImportX963FromXY(InputX: PByteBuffer; InputXLen: Integer; InputY: PByteBuffer; InputYLen: Integer; out PublicKey: TEccPublicKey): Boolean;
function EccExportX963(const PublicKey: TEccPublicKey; Output: PByteBuffer; OutputLen: Integer): Boolean;
procedure EccPublicKeyFromHexa(out PublicKey: TEccPublicKey; const Hexa: String); overload;
Function EccPublicKeyFromHexa(const Hexa: String) : TEccPublicKey; overload;

// Major functions
function EccMakeKey(out PublicKey: TEccPublicKey; out PrivateKey: TEccPrivateKey): Boolean;
function EcdhSharedSecret(const PublicKey: TEccPublicKey; const PrivateKey: TEccPrivateKey; out Secret: TEccSecretKey): Boolean;
// ECDSA signature (r, s) of Hash; a new nonce is drawn when r or s is 0. False when no random number is available.
function EcdsaSign(const PrivateKey: TEccPrivateKey; const Hash: TEccHash; out Signature: TSignature): Boolean;
function EcdsaVerify(const PublicKey: TEccPublicKey; const Hash: TEccHash; const Signature: TSignature): Boolean;

var
  EccGetRandomNumber: TEccGetRandomNumber;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.SysUtils, System.Hash.Utils;
{$ELSE FPC_DOTTEDUNITS}
uses sysutils, fphashutils;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrHexaPublicKeyLength = 'EccPublicKeyFromHexa - Invalid length: %d';
  SErrHexaPointNotOnCurve = 'EccPublicKeyFromHexa - Point is not on the curve';

type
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
  Curve_P: TVLI = (UInt64($FFFFFFFFFFFFFFFF), $00000000FFFFFFFF, $0000000000000000, UInt64($FFFFFFFF00000001));
  Curve_B: TVLI = ($3BCE3C3E27D2604B, $651D06B0CC53B0F6, UInt64($B3EBBD55769886BC), $5AC635D8AA3A93E7);
  Curve_G: TEccPoint = (x: (UInt64($F4A13945D898C296), UInt64($77037D812DEB33A0), UInt64($F8BCE6E563A440F2), UInt64($6B17D1F2E12C4247));
                        y: (UInt64($CBB6406837BF51F5), UInt64($2BCE33576B315ECE), UInt64($8EE7EB4A7C0F9E16), UInt64($4FE342E2FE1A7F9B)));
  Curve_N: TVLI = (UInt64($F3B9CAC2FC632551), UInt64($BCE6FAADA7179E84), UInt64($FFFFFFFFFFFFFFFF), UInt64($FFFFFFFF00000000));


procedure vli_mmod_fast(out Output: TVLI; var p_product: TVLI2); forward;

{$i ecccore.inc}

// Computes Result = Product mod p, with the fast reduction for the P-256 prime only
// from http://www.nsa.gov/ia/_files/nist-routines.pdf
procedure vli_mmod_fast(out Output: TVLI; var p_product: TVLI2);
var
  Overflow: Int32;
  l_tmp: TVLI;
begin
  // t
  vli_set(Output, p_product);

  // s1
  l_tmp[0] := 0;
  l_tmp[1] := p_product[5] and $FFFFFFFF00000000;
  l_tmp[2] := p_product[6];
  l_tmp[3] := p_product[7];
  Overflow := vli_lshift(l_tmp, l_tmp, 1);
  Overflow := Overflow + vli_add(Output, Output, l_tmp);

  // s2
  l_tmp[1] := p_product[6] shl 32;
  l_tmp[2] := (p_product[6] shr 32) or (p_product[7] shl 32);
  l_tmp[3] := p_product[7] shr 32;
  Overflow := Overflow + Int32(vli_lshift(l_tmp, l_tmp, 1));
  Overflow := Overflow + vli_add(Output, Output, l_tmp);

  // s3
  l_tmp[0] := p_product[4];
  l_tmp[1] := p_product[5] and $FFFFFFFF;
  l_tmp[2] := 0;
  l_tmp[3] := p_product[7];
  Overflow := Overflow + vli_add(Output, Output, l_tmp);

  // s4
  l_tmp[0] := (p_product[4] shr 32) or (p_product[5] shl 32);
  l_tmp[1] := (p_product[5] shr 32) or (p_product[6] and $FFFFFFFF00000000);
  l_tmp[2] := p_product[7];
  l_tmp[3] := (p_product[6] shr 32) or (p_product[4] shl 32);
  Overflow := Overflow + vli_add(Output, Output, l_tmp);

  // d1
  l_tmp[0] := (p_product[5] shr 32) or (p_product[6] shl 32);
  l_tmp[1] := (p_product[6] shr 32);
  l_tmp[2] := 0;
  l_tmp[3] := (p_product[4] and $FFFFFFFF) or (p_product[5] shl 32);
  Overflow := Overflow - vli_sub(Output, Output, l_tmp);

  // d2
  l_tmp[0] := p_product[6];
  l_tmp[1] := p_product[7];
  l_tmp[2] := 0;
  l_tmp[3] := (p_product[4] shr 32) or (p_product[5] and $FFFFFFFF00000000);
  Overflow := Overflow - vli_sub(Output, Output, l_tmp);

  // d3
  l_tmp[0] := (p_product[6] shr 32) or (p_product[7] shl 32);
  l_tmp[1] := (p_product[7] shr 32) or (p_product[4] shl 32);
  l_tmp[2] := (p_product[4] shr 32) or (p_product[5] shl 32);
  l_tmp[3] := (p_product[6] shl 32);
  Overflow := Overflow - vli_sub(Output, Output, l_tmp);

  // d4
  l_tmp[0] := p_product[7];
  l_tmp[1] := p_product[4] and $FFFFFFFF00000000;
  l_tmp[2] := p_product[5];
  l_tmp[3] := p_product[6] and $FFFFFFFF00000000;
  Overflow := Overflow - vli_sub(Output, Output, l_tmp);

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


Function EccPublicKeyFromHexa(const Hexa: String) : TEccPublicKey;

begin
  EccPublicKeyFromHexa(Result,Hexa);
end;

procedure EccPublicKeyFromHexa(out PublicKey: TEccPublicKey; const Hexa: String);

var
  B: Byte;
  HLength: Integer;
  SHexa: String;
  Buf : TBytes;
  Point: TEccPoint;

begin
  hLength:=Length(Hexa);
  if hLength= 66 then
  begin
    // _XString(S, @PublicKey, SizeOf(PublicKey));
    Buf:=HexStrToBytes(Hexa);
    if Length(Buf)<SizeOf(PublicKey) then
      raise EHashUtil.CreateFmt(SErrHexaPublicKeyLength, [Length(buf)]);
    Move(Buf[0],PublicKey,Sizeof(PublicKey)); // Compressed public key
    if not EccPointDecompress(Point,@PublicKey) then
      raise EHashUtil.Create(SErrHexaPointNotOnCurve);
  end else
  begin // uncompressed public key as stored in PEM ASN.1
    if hLength = 2+2*(2*ECC_BYTES) then
      SHexa:=Copy(Hexa, 3, ECC_BYTES*2) // skip the leading $04 for uncompressed publickey
    else if hLength <> 2*(2*ECC_BYTES) then
      raise EHashUtil.CreateFmt(SErrHexaPublicKeyLength, [hLength])
    else
      SHexa:=Hexa;
    Buf:=HexStrToBytes(Copy(Hexa,hLength-4*ECC_BYTES+1,4*ECC_BYTES));
    EccBytes2Native(Point.x,@Buf[0]);
    EccBytes2Native(Point.y,@Buf[ECC_BYTES]);
    if not EccPointIsOnCurve(Point) then
      raise EHashUtil.Create(SErrHexaPointNotOnCurve);
    Buf:=HexStrToBytes(SHexa);
    B:=StrToInt('$'+Copy(Hexa,hLength-1,2));
    PublicKey[0] := 2 + (B and $01);
    Move(Buf[0],PublicKey[1],SizeOf(TEccPublicKey)-1);
  end;
end;


initialization
  EccGetRandomNumber:=@IntEccGetRandomNumber;

finalization

end.


