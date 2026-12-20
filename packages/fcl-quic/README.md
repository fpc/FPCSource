# fcl-quic

`fcl-quic` is a Free Pascal package for the **QUIC** network protocol.
With it, a Pascal program can be a QUIC client, a QUIC server, or both.

If you want to know how the package works inside, read [docs/Architecture.md](docs/Architecture.md).

## What is QUIC?

QUIC is a protocol to send data between two computers over the internet.
It does the same job as TCP, but it is newer and it works in a different way:

- QUIC sends its data in **UDP datagrams**. A datagram is one small packet of data.
- QUIC always uses **encryption**. It uses TLS 1.3, the same security as HTTPS.
- One QUIC connection can hold many **streams**. A stream is one flow of bytes, like a file or a message.
  When one stream waits for lost data, the other streams can continue.
- QUIC finds lost packets and sends them again.
- QUIC has **congestion control**:  It slows down when the network is busy. 

HTTP/3, the newest version of the web protocol, works on top of QUIC.

QUIC is described in three RFCs:

- RFC 9000: the QUIC transport protocol.
- RFC 9001: how QUIC uses TLS.
- RFC 9002: how QUIC finds lost packets and controls congestion.

## What does this package give you?

- A **client** (`TQuicClient`) that connects to a QUIC server.
- A **server** (`TQuicServer`) that accepts connections from QUIC clients.
- **Streams** that work like a normal Pascal `TStream`.
  You can use `Read`, `Write`, `ReadBuffer` and `WriteBuffer` on them.
- A low-level connection class (`TQuicConnection`) that does no network work at all.
  You give it data, and it gives you data back. You decide how to send it.
- Session resumption and 0-RTT with OpenSSL and GnuTLS. A client that connected before can connect again faster,
  and it can send data before the handshake is finished.
  **Warning:** an attacker can record 0-RTT data and send it again to another server process,
  or to the same server after a restart. Use 0-RTT only for requests that are safe to repeat.
- Protection for busy servers. A server has limits on the number of connections (`MaxConnections`)
  and on the number of handshakes that are not finished (`MaxHandshakes`).
  When many handshakes are busy (`RetryThreshold`), a new client must first answer a Retry packet.
  This proves that the client really owns its IP address.

These features are **not** in implemented (yet) in this package:

- Connection migration: a connection cannot move to a new IP address.
- Path MTU discovery: all datagrams are at most 1200 bytes.
- ECN and the DATAGRAM extension.
- WinCE: there is no secure random source on WinCE, so creating a client or a server raises an error.

If you need HTTP/3, use the package `fcl-http3`. It is built on top of `fcl-quic`.

## What do you need?

- The package uses the unit `fpsockets`, which older versions do not have.
- A TLS implementation with QUIC support, one of:
  - **The native TLS 1.3 code of `fcl-tls`** (unit `FpQuic.Native`). It needs no external library.
    It has no session resumption and no 0-RTT; see [The native backend](#the-native-backend).
  - **OpenSSL 3.5 or later.** Older OpenSSL versions do not have the QUIC functions that this package needs.
    Many Linux systems still have OpenSSL 3.0, so you may need to install a newer version yourself.
  - **GnuTLS 3.7 or later.** 0-RTT needs GnuTLS 3.7.2 or later. With GnuTLS, a server detects a client that
    sends the same 0-RTT data twice only within one server process.
- The packages `fcl-base`, `fcl-hash`, `fcl-tls`, `fcl-net`, `openssl`, `gnutls` and `rtl-objpas`.

## Units

You normally need only two units:

- `FpQuic.Native`, `FpQuic.OpenSSL` or `FpQuic.GnuTLS`: the TLS implementation to use. Using the unit is enough to
  select it, just like `opensslsockets` and `gnutlssockets` for TCP sockets. When a program uses more than one,
  the unit initialized last is the default; `QuicSetDefaultTLSBackend('Native')` (or `'OpenSSL'`, `'GnuTLS'`)
  chooses another one, and `TQuicClient` and `TQuicServer` also take a backend as an argument.
- `FpQuic.Endpoint`: the client, the server, connections and streams.

The TLS settings (`TQuicTLSConfig`) are the same for all three.

The unit names already contain a dot. They are the same in a normal build and in a namespaced (dotted) build of Free Pascal.

The full list of units is in [docs/Architecture.md](docs/Architecture.md).

## Step 1: load OpenSSL

Call `QuicInitOpenSSL` once, before you create a client or a server.
It returns `False` when it cannot find OpenSSL 3.5 or later.

```pascal
uses
  {$ifdef unix}cthreads,{$endif}
  SysUtils, Classes, FpQuic.OpenSSL, FpQuic.Endpoint;

begin
  // Empty names: use the OpenSSL libraries of the system.
  if not QuicInitOpenSSL('', '') then
    begin
    WriteLn('OpenSSL 3.5 or later is required');
    Halt(1);
    end;
```

If OpenSSL 3.5 is not the default OpenSSL of your system, give the full file names:

```pascal
QuicInitOpenSSL('/opt/openssl-3.5/lib/libssl.so.3', '/opt/openssl-3.5/lib/libcrypto.so.3');
```

To use GnuTLS instead, put `FpQuic.GnuTLS` in the `uses` clause and call `QuicInitGnuTLS` (an empty name
uses the GnuTLS library of the system). Without either call, the library is loaded with its default name when the
first client or server is created.

With `FpQuic.Native` there is nothing to load: skip this step.

On Unix, put `cthreads` first in the `uses` clause. The package uses threads.

## Step 2: write a client

This client opens a stream, sends a text and reads the answer.

```pascal
var
  TLS: TQuicTLSConfig;
  Client: TQuicClient;
  Connection: TQuicEndpointConnection;
  Stream: TQuicStreamAdapter;
  Msg: String;
  Buffer: array[0..4095] of AnsiChar;
  Count: Integer;

begin
  // ... load OpenSSL (step 1) ...
  TLS := Default(TQuicTLSConfig);
  TLS.Alpn := ['echo'];            // the name of the protocol; the server must use the same name
  TLS.ServerName := 'localhost';   // the name in the certificate of the server
  TLS.VerifyPeer := True;          // check the certificate of the server (the default is False!)
  TLS.CAFile := 'ca.pem';          // the certificate that signed the server certificate
  Client := TQuicClient.Create(TLS, QuicDefaultEndpointParams);
  try
    Connection := Client.Connect('127.0.0.1', 4433, 5000);   // wait at most 5000 ms
    if Connection = nil then
      begin
      WriteLn('Connection failed');
      Exit;
      end;
    Stream := Connection.OpenStream;
    try
      Msg := 'Hello';
      Stream.WriteBuffer(Msg[1], Length(Msg));
      Stream.Finish;               // tell the server that we will send no more data
      repeat
        Count := Stream.Read(Buffer[0], SizeOf(Buffer));   // 0 means: the stream has ended
        Write(Copy(Buffer, 0, Count));
      until Count = 0;
      WriteLn;
    finally
      Stream.Free;
    end;
    Connection.Close(0, 'done');
  finally
    Client.Free;                   // this also frees Connection
  end;
end.
```

`VerifyPeer` is `False` by default. Then the client does not check the certificate of the server,
and anybody between the client and the server can read and change the data.
Always set `VerifyPeer` and `ServerName` when the client talks to a real server.

## Step 3: write a server

A server needs a certificate and a private key, as PEM files.
This server answers each stream with the same data that it received (an "echo" server).
To keep the example short, it handles one connection at a time.
The example program `examples/quicechoserver.pp` starts one thread for each connection.

```pascal
var
  TLS: TQuicTLSConfig;
  Server: TQuicServer;
  Connection: TQuicEndpointConnection;
  Stream: TQuicStreamAdapter;
  Buffer: array[0..65535] of Byte;
  Count: Integer;

begin
  // ... load OpenSSL (step 1) ...
  TLS := Default(TQuicTLSConfig);
  TLS.Alpn := ['echo'];
  TLS.CertificateFile := 'server.crt';
  TLS.PrivateKeyFile := 'server.key';
  Server := TQuicServer.Create(TLS, QuicDefaultEndpointParams);
  try
    Server.Listen('0.0.0.0', 4433);      // '::' listens on IPv6 and IPv4
    repeat
      Connection := Server.Accept(1000); // nil when no client came within 1000 ms
      if Connection = nil then
        Continue;
      try
        Stream := Connection.AcceptStream(10000);
        if Stream <> nil then
          try
            repeat
              Count := Stream.Read(Buffer[0], SizeOf(Buffer));
              if Count > 0 then
                Stream.WriteBuffer(Buffer[0], Count);
            until Count = 0;
            Stream.Finish;
          finally
            Stream.Free;
          end;
        Connection.WaitClosed(5000);     // give the client time to read the answer and close
      finally
        Connection.Free;
      end;
    until False;
  finally
    Server.Free;
  end;
end.
```

## The native backend

`FpQuic.Native` runs the TLS 1.3 handshake with the code of the `fcl-tls` package, and protects packets with the
AES-GCM, ChaCha20-Poly1305 and AES code of `fcl-hash`. No external library is loaded.

- Cipher suites: `TLS_AES_128_GCM_SHA256`, `TLS_AES_256_GCM_SHA384` and `TLS_CHACHA20_POLY1305_SHA256`.
- Key exchange: X25519MLKEM768, x25519, P-256 and P-384. Server certificates: ECDSA P-256 and P-384, and RSA.
- Server: the certificate chain and key of `CertificateFile`/`PrivateKeyFile` or `CertificateData`/`PrivateKeyData`,
  in PEM format. A key protected by a password cannot be used: `TQuicTLSConfig` has no password.
- Client: with `VerifyPeer`, the server certificate is checked against `CAFile` and the certificates in `CAPath`.
  When both are empty, the trust store of the operating system is used (`SSL_CERT_FILE` and `SSL_CERT_DIR` replace it).
- Not supported: session tickets, resumption and 0-RTT (`Resume` returns `False`), client certificates,
  and `EnableEarlyData` has no effect.
- `TQuicNativeContext.ServerConfig` and `ClientConfig` give the `fcl-tls` settings, for example the key exchange
  groups, for sessions created afterwards.

## Rules for freeing objects

- You must free each stream that you get from `OpenStream` or `AcceptStream`.
- A server connection from `Accept` belongs to you. Free it **before** you free the server.
- A client connection from `Connect` belongs to the client. `Client.Free` frees it.
- One `TQuicClient` has one connection. Create more clients for more connections.

## Errors

- `Stream.Read` returns 0 when the other side has finished the stream.
- `Stream.Read` and `Stream.Write` raise `EQuicStreamError` when:
  - the other side reset the stream (`IsReset` is then `True`, and `ResetCode` holds the error code),
  - the connection was closed,
  - the time limit (`Stream.Timeout`, in milliseconds) has passed,
  - you write to a stream that cannot send.
- `Client.Connect` returns `nil` when the connection fails.

## Example programs

The directory `examples/` has complete programs:

| Program | What it does |
|---|---|
| `quicechoserver.pp` | Echo server. Each connection gets its own thread. |
| `quicechoclient.pp` | Sends a message to the echo server and prints the answer. |
| `quicfileserver.pp` | Serves the files of one directory. Clients can also upload files. |
| `quicfileclient.pp` | Downloads (`get`) or uploads (`put`) one file. |
| `quicsansio.pp` | A client and a server `TQuicConnection` that talk in memory, without a network. |

Try the echo programs like this (the test certificate is in `tests/data/`):

```sh
fpc -Fusrc examples/quicechoserver.pp
fpc -Fusrc examples/quicechoclient.pp
examples/quicechoserver tests/data/server.crt tests/data/server.key 4433
examples/quicechoclient 127.0.0.1 4433 "Hello QUIC" tests/data/server.crt
```

The last two arguments of each program can give the file names of `libssl` and `libcrypto`.

## Tests

The directory `tests/` has a test program that uses fpcunit:

```sh
fpc -Fusrc -Futests tests/testquic.pp
QUIC_OPENSSL_DIR=/opt/openssl-3.5/lib tests/testquic --all
```

`QUIC_OPENSSL_DIR` is the directory with `libssl.so.3` and `libcrypto.so.3` of OpenSSL 3.5.
You can leave it out when OpenSSL 3.5 is the default OpenSSL of your system.
The tests of the native backend also need OpenSSL and GnuTLS: they compare its ciphers and handshakes with them.

`tests/interop/opensslinterop.pp` checks that this package can talk to the QUIC code of OpenSSL itself.
Its optional fifth argument selects the backend of `TQuicClient` and `TQuicServer`: `OpenSSL` (the default),
`GnuTLS` or `Native`.

## More information

- [docs/Architecture.md](docs/Architecture.md): how the package is built inside.
- The source files in `src/`: each public class, method and property has a short comment.
