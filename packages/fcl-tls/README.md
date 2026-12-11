# fcl-tls

`fcl-tls` is a TLS 1.3 server written in Object Pascal. A program that uses it serves HTTPS
without OpenSSL, GnuTLS, Schannel or any other TLS library: all cryptography comes from the
`hash` and `fcl-hash` packages.

## Using it with fphttpserver

Put `FpTls.Sockets` in the uses clause, the same way you would put `opensslsockets` there.
The unit registers its socket handler as the default SSL handler; `fphttpserver` and the other
fcl-web servers need no other change.

```pascal
uses
  {$IFDEF UNIX} cthreads, {$ENDIF}
  FpTls.Sockets, fphttpserver;

...
  Server.UseSSL:=True;
  Server.CertificateData.Certificate.FileName:='cert.pem';
  Server.CertificateData.PrivateKey.FileName:='key.pem';
  Server.Active:=True;
```

Do not put `opensslsockets` or `gnutlssockets` in the same program: the last unit initialized
becomes the default handler.

Examples:

- `packages/fcl-web/examples/httpserver/nativehttpsserver.pas`: a minimal HTTPS server.
- `packages/fcl-web/examples/simpleserver/simpleserver.pas`: compile with `-dUSENATIVETLS`.
- `examples/tlsserver.pp`: the TLS engine without fcl-web, with `SSLKEYLOGFILE` support.

### Certificates

`CertificateData.Certificate` and `CertificateData.PrivateKey` accept:

- a PEM or DER file (`FileName`), or a PEM or DER value (`Value`);
- a chain: several `CERTIFICATE` blocks in one PEM file, server certificate first;
- private keys as PKCS#8, PKCS#1 (RSA) or SEC1 (EC); an encrypted key is decrypted with
  `CertificateData.KeyPassword`: PKCS#8 PBES2 (PBKDF2 with HMAC-SHA1/256/384/512, AES-128/192/256-CBC,
  as written by OpenSSL 1.1 and later) or a PEM key with a `DEK-Info: AES-*-CBC` header.
  When `PrivateKey` is empty, the key is read from the certificate data.

Supported keys are EC P-256 (`ecdsa_secp256r1_sha256`), EC P-384 (`ecdsa_secp384r1_sha384`) and RSA
(`rsa_pss_rsae_sha256/384/512`).
The key is checked against the first certificate when the handler loads it.

Without certificate data, the handler generates a self-signed EC P-256 certificate for
`CertificateData.HostName` (`localhost` adds `127.0.0.1` and `::1` to the subject alternative names).
Clients have to be told to accept it, for example `curl -k`.

`CertificateData.ALPNProtocols` is the server preference list for ALPN (for example `h2,http/1.1`);
`GetSelectedALPNProtocol` returns the result.

## What is supported

| Item | Support |
|---|---|
| Protocol | TLS 1.3 (RFC 8446), server side |
| Cipher suites | `TLS_CHACHA20_POLY1305_SHA256` (preferred), `TLS_AES_128_GCM_SHA256`, `TLS_AES_256_GCM_SHA384` |
| Key exchange | x25519, secp256r1; HelloRetryRequest when the client sends no usable key share |
| Signatures | `ecdsa_secp256r1_sha256`, `ecdsa_secp384r1_sha384`, `rsa_pss_rsae_sha256/384/512` |
| Extensions | SNI acknowledgement, ALPN, KeyUpdate (answered, sent after `KeyUpdateLimit` records, and on demand with `UpdateKeys`) |

All current browsers, curl, wget, Python, Node.js, Java 11 and later, `openssl s_client` and
`gnutls-cli` connect.

## Limitations

- No TLS 1.2 or older: clients that only speak TLS 1.2 fail (old Windows Schannel clients such as
  PowerShell 5, Java 8 before 8u261, Android before 10).
- No client mode: `Connect` raises `ESSLSocketError`.
- No client certificates (`VerifyPeerCert`), no PFX/PKCS#12 data; no DES or 3DES encrypted private keys.
- No session resumption, session tickets or 0-RTT.
- No P-384 key exchange (P-384 certificates are supported); no post-quantum hybrid groups (clients fall
  back to x25519).
- The random source is the OS (getrandom, BCryptGenRandom, arc4random). Without one, handshakes fail.

## Units

| Unit | Content |
|---|---|
| `FpTls.Sockets` | `TTLSSocketHandler`, the `TSSLSocketHandler` for `ssockets` |
| `FpTls.Server` | `TTLSServerConnection`: the handshake and record engine, no sockets |
| `FpTls.Credentials` | `TTLSKeyCredentials`: certificate chain and private key |
| `FpTls.X509` | `TTLSX509Certificate`: self-signed certificate generator |
| `FpTls.RecordLayer` | record protection and sequence numbers |
| `FpTls.Der` | small DER reader and writer |
| `FpTls.Buffers`, `FpTls.Consts`, `FpTls.Types` | message buffers, wire constants, shared types and `ETLSError` |

`TTLSServerConnection` takes bytes from the peer with `Feed` and gives bytes to send with
`ReadOutput`, so it can be used on any transport.

## Tests

The unit tests are in `tests/testtls.pp`:  the RFC 8448 handshake traces, record layer, credentials,
socket handler and a short fuzz run. `tests/tlsfuzz.pp [scenario|all] [iterations] [seed]` runs
the fuzz loop for longer.
