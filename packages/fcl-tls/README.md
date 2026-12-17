# fcl-tls

`fcl-tls` is a TLS 1.3 server and client written in Object Pascal.
A program that uses it serves and fetches HTTPS without OpenSSL, GnuTLS, Schannel or any other TLS
library: all cryptography comes from the `hash` and `fcl-hash` packages.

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

## Using it with fphttpclient

With `FpTls.Sockets` in the uses clause, `TFPHTTPClient` and the other `ssockets` clients connect
over the native handler:

```pascal
uses
  FpTls.Sockets, fphttpclient;

...
  Client.VerifySSLCertificate:=True;
  Body:=Client.Get('https://www.example.org/');
```

In client mode the handler:

- sends the host of the `TInetSocket` as server name when `SendHostAsSNI` is set (the default);
  IP addresses are never sent;
- with `VerifyPeerCert` (`VerifySSLCertificate` in fphttpclient), verifies the server chain with
  `TTLSX509Verifier` and matches the certificate against the host. The trusted certificates are
  those of `CertificateData.CertCA` (`CertCAFileName`), `TrustedCertificate` and `TrustedCertsDir`
  (`TrustedCertsDir`), or the system trust store when none is set;
- calls `OnVerifyCertificate` during the handshake, also without `VerifyPeerCert`;
  `PeerCertificates` holds the server chain then, and `Allow:=False` aborts the handshake;
- offers `CertificateData.ALPNProtocols`.

A failed handshake raises `ESocketError` from `Connect`, with the reason from
`LastSSLErrorString` (for example `No trusted certification path for host`).

## Client engine

`TTLSClientConnection` (`FpTls.Client`) is the client side of the engine. `Start` queues the
ClientHello; like the server it takes received bytes with `Feed` and gives bytes to send with
`ReadOutput`. It offers the same suites and groups as the server, X25519MLKEM768 and x25519 key
shares (HelloRetryRequest for the others), ALPN and SNI, and answers a certificate request with an empty
Certificate message. The CertificateVerify signature is checked against the server certificate;
whether the chain is trusted is decided by `TTLSClientConfig.Verifier`, a
`TTLSCertificateVerifier` descendant.

`TTLSX509Verifier` (`FpTls.X509Verify`) is that verifier for the usual case: it builds a path from
the server certificate through the certificates the server sent to a certificate of its
`TrustStore`, checks validity periods, basicConstraints, path length, keyUsage, extKeyUsage, name
constraints (DNS names and IP addresses) and unknown critical extensions, and matches the host name
against the subjectAltName DNS names (with a left-most wildcard label) and IP addresses.

```pascal
  Verifier:=TTLSX509Verifier.Create;
  Verifier.TrustStore:=TLSSystemTrustStore;
  Config:=TTLSClientConfig.Create;
  Config.Verifier:=Verifier;
  Conn:=TTLSClientConnection.Create(Config,'www.example.org');
```

A `TTLSTrustStore` takes certificates from DER data, PEM bundles (`AddCertificatesFromFile`), a
directory of PEM or DER files (`AddCertificatesFromDirectory`) or the operating system
(`AddSystemCertificates`). `TLSSystemTrustStore` is a shared store with the system certificates,
loaded once. The system certificates are:

| Platform | Source |
|---|---|
| Any | `SSL_CERT_FILE` (a bundle) and `SSL_CERT_DIR` (directories), when set |
| Windows | The ROOT system store (crypt32) |
| macOS | The system anchors of the keychain, else `/etc/ssl/cert.pem` |
| Linux, BSD, Solaris, Haiku, Android | The first bundle found: `/etc/ssl/certs/ca-certificates.crt`, `/etc/pki/tls/certs/ca-bundle.crt`, `/etc/ssl/cert.pem`, `/usr/local/share/certs/ca-root-nss.crt` and others; else a directory such as `/etc/ssl/certs` or `/system/etc/security/cacerts` |

`examples/tlsclient.pp` sends an HTTPS GET; with `--cafile`, `--cadir` or `--system` it verifies
the certificate, `--proxy http://[user:pass@]host:port` tunnels through an HTTP proxy, and
`--keyshare mlkem|x25519|p256|p384` sends only that key share.

The client completes verified handshakes with Google, Cloudflare, GitHub, GitLab, Wikipedia,
Microsoft, Amazon, AWS, Apple, Bing, YouTube, Reddit, Mozilla, Python, Debian, Akamai, Fastly, BBC,
SourceForge, DigiCert, Let's Encrypt, freepascal.org and lazarus-ide.org, with every cipher suite and
classic group, and with HelloRetryRequest when a server prefers another group than the key share.

## QUIC mode

`EnableQuic` (before `Start` on a client, before the first `FeedHandshake` on a server) switches a
connection to the TLS interface of QUIC (RFC 9001). Handshake messages then travel without records:
`FeedHandshake(Level, Data)` takes the CRYPTO data of an encryption level (Initial, Handshake,
Application) and `TakeQuicItem` returns, in order, the handshake data to send at a level and each new
read or write traffic secret. The `quic_transport_parameters` extension sends the parameters given to
`EnableQuic`; `PeerTransportParameters` holds those of the peer. In QUIC mode there is no legacy
session ID, no change_cipher_spec, no alert record (a failure sets `State` and `AlertSent`) and no
KeyUpdate, which is refused with `unexpected_message`. ALPN is required when the configuration lists
protocols. `FpQuic.Native` in `fcl-quic` is a QUIC TLS backend built on this mode.

## Post-quantum key exchange

The group X25519MLKEM768 (code point `0x11EC`, draft-ietf-tls-ecdhe-mlkem) combines X25519 with ML-KEM-768
(FIPS 203, `fpmlkem` in `fcl-hash`). The handshake secret is derived from both shared secrets, so it stays
secret as long as either X25519 or ML-KEM is unbroken. This protects recorded traffic against decryption by
a future quantum computer. It does not change authentication: certificates and CertificateVerify signatures
remain ECDSA or RSA.

X25519MLKEM768 is the default on both sides, also through `FpTls.Sockets` (fphttpserver, fphttpclient):

| Setting | Default |
|---|---|
| `TTLSClientConfig.Groups` | X25519MLKEM768, x25519, secp256r1, secp384r1 |
| `TTLSClientConfig.KeyShareGroups` | X25519MLKEM768, x25519 |
| `TTLSServerConfig.Groups` | X25519MLKEM768, x25519, secp256r1, secp384r1 |

The server takes the first group of its list for which the client sent a key share; it sends a
HelloRetryRequest only when none of the client's key shares is usable. A client that lists X25519MLKEM768
but sends only an x25519 key share therefore gets x25519. Clients that do not know the group are not
affected: they never offer it.

```pascal
  // Client: post-quantum only; a server without X25519MLKEM768 fails the handshake.
  Config.Groups:=[tgX25519MLKEM768];
  Config.KeyShareGroups:=[tgX25519MLKEM768];
  // Client: classic key exchange only, as before.
  Config.Groups:=[tgX25519,tgSecp256r1,tgSecp384r1];
  Config.KeyShareGroups:=[tgX25519];
  // Server: require X25519MLKEM768 (clients without it get handshake_failure).
  ServerConfig.Groups:=[tgX25519MLKEM768];
```

The key shares are larger: the client sends 1216 bytes for X25519MLKEM768 next to 32 for x25519, the server
answers with 1120 bytes. The ClientHello grows to about 1.5 KB; in QUIC it no longer fits one datagram and is
sent in two Initial packets. On x86_64, ML-KEM key generation, encapsulation and decapsulation together take
about 0.3 ms.
A malformed share (wrong length, an encapsulation key with a coefficient of 3329 or more, an all-zero x25519
part) ends the handshake with `illegal_parameter`. The ML-KEM private key and seeds are wiped after use.

Google, Cloudflare and OpenSSL 3.5 servers negotiate X25519MLKEM768 with this client, OpenSSL 3.5 clients
with this server.

## What is supported

| Item | Support |
|---|---|
| Protocol | TLS 1.3 (RFC 8446), server and client |
| Cipher suites | `TLS_CHACHA20_POLY1305_SHA256` (preferred), `TLS_AES_128_GCM_SHA256`, `TLS_AES_256_GCM_SHA384` |
| Key exchange | X25519MLKEM768 (preferred), x25519, secp256r1, secp384r1; HelloRetryRequest when the client sends no usable key share |
| Signatures | `ecdsa_secp256r1_sha256`, `ecdsa_secp384r1_sha384`, `rsa_pss_rsae_sha256/384/512` |
| Extensions | SNI acknowledgement, ALPN, KeyUpdate (answered, sent after `KeyUpdateLimit` records, and on demand with `UpdateKeys`), QUIC transport parameters in QUIC mode |

All current browsers, curl, wget, Python, Node.js, Java 11 and later, `openssl s_client` and
`gnutls-cli` connect.

## Limitations

- No TLS 1.2 or older: clients that only speak TLS 1.2 fail (old Windows Schannel clients such as
  PowerShell 5, Java 8 before 8u261, Android before 10), and the client cannot reach servers that
  only speak TLS 1.2.
- A `TTLSX509Verifier` starts with an empty trust store: the program assigns `TLSSystemTrustStore`
  or loads certificates. The socket handler uses the system store when no trust is configured.
- The client sends no certificate: a server that requires client certificates rejects it.
- fphttpclient sends HTTPS requests through an HTTP proxy without a `CONNECT` tunnel, whatever the
  TLS handler.
- Windows installs root certificates on demand, so its ROOT store can miss roots that the system
  verifier would fetch.
- No revocation checking (CRL, OCSP); name constraints other than DNS names and IP addresses are not
  applied; certificates signed with SHA-1, Ed25519 or P-521 keys are not accepted.
- No client certificate verification on the server (`VerifyPeerCert` in server mode), no PFX/PKCS#12 data; no DES or 3DES encrypted private keys.
- No session resumption, session tickets or 0-RTT.
- No P-521 key exchange; of the post-quantum groups only X25519MLKEM768 (no SecP256r1MLKEM768, SecP384r1MLKEM1024
  or pure ML-KEM).
- The random source is the OS (getrandom, BCryptGenRandom, arc4random). Without one, handshakes fail.

## Units

| Unit | Content |
|---|---|
| `FpTls.Sockets` | `TTLSSocketHandler`, the `TSSLSocketHandler` for `ssockets` |
| `FpTls.Server` | `TTLSServerConnection`: the server handshake, no sockets |
| `FpTls.Client` | `TTLSClientConnection`: the client handshake, no sockets; `TTLSCertificateVerifier` |
| `FpTls.Connection` | `TTLSConnection`: records, alerts, KeyUpdate and application data of both sides; QUIC mode |
| `FpTls.KeyExchange` | x25519, secp256r1, secp384r1 and X25519MLKEM768 key shares |
| `FpTls.Signatures` | certificate public keys and signature verification |
| `FpTls.X509Verify` | `TTLSCertificate`, `TTLSTrustStore`, `TTLSX509Verifier`: certificate parsing and path validation |
| `FpTls.Credentials` | `TTLSKeyCredentials`: certificate chain and private key |
| `FpTls.X509` | `TTLSX509Certificate`: self-signed certificate generator |
| `FpTls.RecordLayer` | record protection and sequence numbers |
| `FpTls.Der` | small DER reader and writer |
| `FpTls.Buffers`, `FpTls.Consts`, `FpTls.Types` | message buffers, wire constants, shared types and `ETLSError` |

`TTLSServerConnection` and `TTLSClientConnection` take bytes from the peer with `Feed` and give
bytes to send with `ReadOutput`, so they can be used on any transport.

## Tests

The unit tests are in `tests/testtls.pp`: the RFC 8448 handshake traces, record layer, server and
client handshakes, key exchange (X25519MLKEM768), QUIC mode, signatures, certificate path validation, credentials, socket handler and a short fuzz run of
both sides. The client scenarios mutate the ServerHello, the HelloRetryRequest, the messages of the encrypted
server flight (decrypted and sealed again), the raw server flight and protected records after the handshake.
`tests/tlsfuzz.pp [scenario|all] [iterations] [seed]` runs the fuzz loop for longer.
