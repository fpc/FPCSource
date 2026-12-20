{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 (RFC 8446) protocol constants: wire code points, alerts and size limits.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Consts;

{$mode objfpc}{$H+}

interface

const
  // Record content types
  TLSContentChangeCipherSpec = 20;
  TLSContentAlert = 21;
  TLSContentHandshake = 22;
  TLSContentApplicationData = 23;

  // Handshake message types
  TLSHandshakeClientHello = 1;
  TLSHandshakeServerHello = 2;
  TLSHandshakeNewSessionTicket = 4;
  TLSHandshakeEndOfEarlyData = 5;
  TLSHandshakeEncryptedExtensions = 8;
  TLSHandshakeCertificate = 11;
  TLSHandshakeCertificateRequest = 13;
  TLSHandshakeCertificateVerify = 15;
  TLSHandshakeFinished = 20;
  TLSHandshakeKeyUpdate = 24;
  TLSHandshakeMessageHash = 254;

  // Extension types
  TLSExtServerName = 0;
  TLSExtSupportedGroups = 10;
  TLSExtSignatureAlgorithms = 13;
  TLSExtALPN = 16;
  TLSExtPadding = 21;
  TLSExtRecordSizeLimit = 28;
  TLSExtPreSharedKey = 41;
  TLSExtEarlyData = 42;
  TLSExtSupportedVersions = 43;
  TLSExtCookie = 44;
  TLSExtPskKeyExchangeModes = 45;
  TLSExtSignatureAlgorithmsCert = 50;
  TLSExtKeyShare = 51;
  TLSExtQuicTransportParameters = 57;

  // Protocol versions
  TLSVersionSSL30 = $0300;
  TLSVersion12 = $0303;
  TLSVersion13 = $0304;

  // Cipher suite code points
  TLS_AES_128_GCM_SHA256 = $1301;
  TLS_AES_256_GCM_SHA384 = $1302;
  TLS_CHACHA20_POLY1305_SHA256 = $1303;

  // Named group code points
  TLSGroupSecp256r1 = $0017;
  TLSGroupSecp384r1 = $0018;
  TLSGroupX25519 = $001D;
  TLSGroupX25519MLKEM768 = $11EC;

  // Signature scheme code points
  TLSSigEcdsaSecp256r1Sha256 = $0403;
  TLSSigEcdsaSecp384r1Sha384 = $0503;
  TLSSigRsaPssRsaeSha256 = $0804;
  TLSSigRsaPssRsaeSha384 = $0805;
  TLSSigRsaPssRsaeSha512 = $0806;

  // Alert levels
  TLSAlertLevelWarning = 1;
  TLSAlertLevelFatal = 2;

  // Alert descriptions
  TLSAlertCloseNotify = 0;
  TLSAlertUnexpectedMessage = 10;
  TLSAlertBadRecordMac = 20;
  TLSAlertRecordOverflow = 22;
  TLSAlertHandshakeFailure = 40;
  TLSAlertBadCertificate = 42;
  TLSAlertUnsupportedCertificate = 43;
  TLSAlertCertificateRevoked = 44;
  TLSAlertCertificateExpired = 45;
  TLSAlertCertificateUnknown = 46;
  TLSAlertIllegalParameter = 47;
  TLSAlertUnknownCA = 48;
  TLSAlertAccessDenied = 49;
  TLSAlertDecodeError = 50;
  TLSAlertDecryptError = 51;
  TLSAlertProtocolVersion = 70;
  TLSAlertInsufficientSecurity = 71;
  TLSAlertInternalError = 80;
  TLSAlertUserCanceled = 90;
  TLSAlertMissingExtension = 109;
  TLSAlertUnsupportedExtension = 110;
  TLSAlertUnrecognizedName = 112;
  TLSAlertCertificateRequired = 116;
  TLSAlertNoApplicationProtocol = 120;

  // Record size limits
  TLSRecordHeaderSize = 5;
  TLSMaxPlaintext = 16384;
  TLSMaxCiphertext = TLSMaxPlaintext+256;
  TLSAeadTagSize = 16;
  TLSAeadNonceSize = 12;
  TLSRandomSize = 32;
  // Largest accepted handshake message body
  TLSMaxHandshakeMessage = 65536;

implementation

end.
