# fcl-hash

`fcl-hash` contains hash functions, ciphers, key exchange and signature algorithms written in Object Pascal,
without an external library. `fcl-tls` and the native QUIC backend of `fcl-quic` take all their cryptography
from this package and from `hash`.

## Units

| Unit | Dotted name | Content |
|---|---|---|
| `fpsha256` | `System.Hash.Sha256` | SHA-256, HMAC-SHA256 |
| `fpsha512` | `System.Hash.Sha512` | SHA-512, SHA-384, HMAC-SHA512, HMAC-SHA384 |
| `fpsha3` | `System.Hash.Sha3` | SHA3-224/256/384/512, SHAKE128, SHAKE256, Keccak-f[1600] (FIPS 202) |
| `fptlskdf` | `System.Hash.Tls.Kdf` | HKDF (RFC 5869), HKDF-Expand-Label and Derive-Secret of TLS 1.3 |
| `fpaes` | `System.Hash.Aes` | AES block cipher (FIPS 197), bitsliced S-box |
| `fpaesgcm` | `System.Hash.Aes.Gcm` | AES-GCM (NIST SP 800-38D) |
| `fpchacha20poly1305` | `System.Hash.ChaCha20Poly1305` | ChaCha20, Poly1305, ChaCha20-Poly1305 (RFC 8439) |
| `fpx25519` | `System.Hash.X25519` | X25519 (RFC 7748) |
| `fpecc`, `fpecdsa` | `System.Hash.Ecc`, `System.Hash.Ecdsa` | secp256r1 (P-256): keys, ECDH, ECDSA |
| `fpecc384` | `System.Hash.Ecc384` | secp384r1 (P-384): keys, ECDH, ECDSA |
| `fprsa`, `fptlsbigint` | `System.Hash.Rsa`, `System.Hash.Tls.BigInt` | RSA keys, PKCS#1 v1.5 and PSS signatures |
| `fpmlkem` | `System.Hash.MLKem` | ML-KEM-768 key encapsulation (FIPS 203) |
| `fpasn`, `fppem` | `System.Hash.Asn`, `System.Hash.Pem` | ASN.1/DER encoding and decoding, loading keys from PEM |
| `onetimepass` | `System.Hash.Onetimepass` | HOTP and TOTP one-time passwords |
| `fphashutils` | `System.Hash.Utils` | hex conversion, secure random bytes, constant-time compare |

## SHA-3 and SHAKE

`TSHA3` computes SHA3-224, SHA3-256, SHA3-384 and SHA3-512; `TShake` is the extendable-output function
SHAKE128 or SHAKE256, which returns any number of bytes. Both take data in pieces; `TShake.Squeeze` can be
called repeatedly, but data cannot be added after the first `Squeeze`. `Final` and `Clear` wipe the state.

```pascal
uses
  SysUtils, fpsha3;

var
  lHash: TSHA3;
  lXof: TShake;
  lDigest, lStream: TBytes;

begin
  lDigest:=TSHA3.Digest(sha3_256,TEncoding.UTF8.GetBytes('abc'));

  lHash.Init(sha3_512);
  lHash.Update(TEncoding.UTF8.GetBytes('part 1'));
  lHash.Update(TEncoding.UTF8.GetBytes('part 2'));
  lDigest:=lHash.Final;

  lXof.Init(shake128);
  lXof.Absorb(TEncoding.UTF8.GetBytes('seed'));
  lStream:=lXof.Squeeze(64);
  lStream:=Concat(lStream,lXof.Squeeze(1000));
  lXof.Clear;
end.
```

`TKeccakSponge` is the underlying sponge with a free rate and domain byte, for other Keccak-based
constructions. Errors (negative lengths, absorbing after squeezing, use of a cleared state) raise `ESHA3`.

## ML-KEM-768

`TMLKem768` is the module-lattice key encapsulation mechanism of FIPS 203 with the ML-KEM-768 parameter
set. It is believed to resist attacks with a quantum computer. One side generates a key pair and sends the
encapsulation key; the other side encapsulates against it and returns a ciphertext; both then hold the same
32-byte shared secret.

| Value | Size in bytes |
|---|---|
| Encapsulation key (public) | 1184 (`MLKem768EncapsKeySize`) |
| Decapsulation key (private) | 2400 (`MLKem768DecapsKeySize`) |
| Ciphertext | 1088 (`MLKem768CiphertextSize`) |
| Shared secret | 32 (`MLKemSharedSecretSize`) |

```pascal
uses
  SysUtils, fpmlkem;

var
  lEncapsKey, lDecapsKey, lCiphertext: TBytes;
  lSecretA, lSecretB: TMLKemSharedSecret;

begin
  // Receiver: key pair; lEncapsKey goes to the sender.
  TMLKem768.GenerateKeyPair(lEncapsKey,lDecapsKey);
  // Sender: ciphertext for the receiver and its copy of the secret.
  TMLKem768.Encapsulate(lEncapsKey,lCiphertext,lSecretA);
  // Receiver: the same secret from the ciphertext.
  TMLKem768.Decapsulate(lDecapsKey,lCiphertext,lSecretB);
end.
```

- `Encapsulate` checks the encapsulation key first (length and every coefficient below q = 3329, FIPS 203
  section 7.2); `CheckEncapsKey` does the same check alone. `Decapsulate` checks the length of key and
  ciphertext and the hash of the encapsulation key stored inside the decapsulation key. A failed check raises
  `EMLKem`.
- A ciphertext that was changed or forged does not raise an error: `Decapsulate` returns a pseudorandom
  secret derived from the private key and the ciphertext (implicit rejection), so the protocol fails later,
  when the two secrets do not match.
- `GenerateKeyPair` and `Encapsulate` take their randomness from `CryptoGetRandomBytes`; without a secure
  random source they raise `EMLKem`. `KeyPairFromSeed` and `EncapsulateWithSeed` take the seeds d, z and the
  message m explicitly, for test vectors and for callers with their own random source. The seeds of
  `KeyPairFromSeed` are equivalent to the private key.
- The decapsulation key is a `TBytes` that the caller owns: wipe it with `TMLKem768.WipeKey` when it is no longer needed.

In TLS, ML-KEM-768 is used inside the hybrid group X25519MLKEM768 of `fcl-tls`, which combines it with
X25519; the connection stays secure as long as either of the two is unbroken.

## Security notes

- **Constant time.** AES (bitsliced S-box), GHASH, X25519 (Montgomery ladder), SHA-3/SHAKE and ML-KEM are
  written without branches or table indexes that depend on secret data; SHA-3 and SHAKE branch only on
  lengths and block positions. ML-KEM compresses with multiplications instead of
  divisions (the KyberSlash timing issue) and compares and selects the implicit-rejection secret in constant
  time. On 32-bit CPUs, compression uses 32-bit multiplications only. Nothing stops the compiler from
  changing this; the `-O2` object code of `fpmlkem` for x86_64, i386, arm, mips and sparc64 contains no
  division instruction and no call to a 64-bit arithmetic helper, other targets were not examined.
- **Wiping.** Private keys, seeds and intermediate values are overwritten with zeros when a routine returns
  or a `Clear` is called. A copy made by the caller, by the memory manager or by the operating system (swap) is
  out of reach.
- **Random numbers.** Keys come from the operating system (getrandom, BCryptGenRandom, arc4random) through
  `fphashutils`. On platforms without such a source the key generation routines raise an exception or return
  False instead of falling back to a predictable generator.
- **No validation.** The code has not been audited or certified (no FIPS 140 validation). It has been tested
  against published vectors and against OpenSSL, as listed below.
- **ML-KEM alone.** ML-KEM is a recent standard; protocols combine it with an established key exchange, as the
  X25519MLKEM768 group does. Only the 768 parameter set is implemented (no ML-KEM-512 or ML-KEM-1024).

## Tests

`tests/testhash.pp` runs the unit tests. Tests that hash 4 GiB run only when `FCLHASH_LARGE_TESTS` is set;
`TestECC_Load` reads `private-key.pem` and `public-key.pem` from the current directory.

- SHA-3 and SHAKE (`utestsha3.pp`): FIPS 202 vectors, inputs around the rate of every function, chunked
  absorb and squeeze, long SHAKE outputs equal to OpenSSL, misuse.
- ML-KEM-768 (`utestmlkem.pp`): keys, ciphertexts and secrets byte-identical to OpenSSL 3.5.8 for fixed
  seeds; the accumulated test of Go's `crypto/mlkem` (10 000 key generations, encapsulations and
  decapsulations); the C2SP/CCTV strcmp vector; a seed that needs four SHAKE128 blocks to sample the matrix;
  implicit rejection; every key coefficient from q to 4095 refused; wrong sizes and a changed key hash.
