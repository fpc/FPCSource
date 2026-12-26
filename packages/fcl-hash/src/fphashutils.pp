{ This file is part of the Free Component Library.

  Hash unit utilities.
  
  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{
  Part of this code is based on earlier work by Wolfgang Erhardt.
}


unit fphashutils;

{$mode ObjFPC}{$H+}
{$modeswitch advancedrecords}

interface

uses
  SysUtils;

Type
  EHashUtil = Class(Exception);

Procedure BytesFromVar(out aBytes : TBytes; aLocation : Pointer; aSize : Integer);
Function BytesFromVar(aLocation : Pointer; aSize : Integer) : TBytes;
Procedure BytesToVar(const aBytes : TBytes; out aLocation; aSize : Integer);
Procedure BytesToVar(const aBytes : TBytes; Out aLocation : Pointer);

Procedure HexStrToBytes(Const aHexStr : String; out aBytes : TBytes); overload;
Function HexStrToBytes(Const aHexStr : String) : TBytes; overload;
Function HexStrToString(Const aHexStr : String) : String; overload;

Function BytesToHexStr(Const aSource : AnsiString) : Ansistring; overload;
Procedure BytesToHexStr(out aHexStr : AnsiString;Const aSource : AnsiString); overload;
Procedure BytesToHexStr(out aHexStr : AnsiString; aBytes : PByte; aSize : Integer); overload;
Procedure BytesToHexStr(out aHexStr : AnsiString; aBytes : TBytes); overload;
Function BytesToHexStr(aBytes : TBytes) : AnsiString; overload;
Procedure BytesToHexStrAppend(aBytes : TBytes;var aHexStr : AnsiString);
Function StringToHex(const s: string): string; overload;

Procedure BytesEncodeBase64(Source: Tbytes; out Dest: AnsiString; const IsURL, MultiLines, Padding: Boolean);
Function BytesEncodeBase64(Source: Tbytes; const IsURL, MultiLines, Padding: Boolean) : AnsiString;
Function BytesToStr(const aBytes: TBytes): string; overload;

Function CryptoGetRandomBytes(Buffer: PByte; const Count: Integer; ZeroBytesAllowed: boolean = true): Boolean;
Function ExtractBetween(const ASource,aStart,aEnd : String) : String;

Type
  TGetRandomBytes = function(aBytes : PByte; aCount: Integer): Boolean;

// Fill aCount bytes at aBytes from the operating system's cryptographic random source:
// BCryptGenRandom or RtlGenRandom on Windows, arc4random_buf on Darwin, /dev/urandom on other Unix systems.
// False if there is no such source.
Function OSGetRandomBytes(aBytes : PByte; aCount: Integer): Boolean;
// True if OSGetRandomBytes is supported on this target.
Function OSRandomBytesAvailable : Boolean;
// Fill aCount bytes at aBytes from the RTL Random. Not cryptographically secure.
Function InsecureRandomBytes(aBytes : PByte; aCount: Integer): Boolean;
// True when GetRandomBytes is set and is not InsecureRandomBytes.
Function CryptoRandomBytesAvailable : Boolean;
// Fill aCount bytes at aBytes from GetRandomBytes. False, with the bytes zeroed, when CryptoRandomBytesAvailable
// is False or the source fails.
Function TrySecureRandomBytes(aBytes : PByte; aCount: Integer) : Boolean;

var
  // Random byte source used by this package (RSA, ECC, one-time passwords).
  // Defaults to OSGetRandomBytes. On targets without a system source it defaults to InsecureRandomBytes,
  // and the routines that need secure random bytes fail.
  GetRandomBytes : TGetRandomBytes;


implementation

{$IF DEFINED(WIN32) or DEFINED(WIN64)}
uses
  windows;
{$ENDIF}

{$IFDEF DARWIN}
procedure arc4random_buf(aBuf: Pointer; aCount: SizeUInt); cdecl; external 'c' name 'arc4random_buf';
{$ENDIF}

Const
  HexDigits: Array[0..15] of AnsiChar = ('0','1','2','3','4','5','6','7','8','9','A','B','C','D','E','F');

procedure BytesFromVar(out aBytes: TBytes; aLocation: Pointer; aSize: Integer);

begin
  aBytes:=[];
  SetLength(aBytes,aSize);
  if aSize>0 then
    Move(aLocation^,aBytes[0],aSize);
end;

function BytesFromVar(aLocation: Pointer; aSize: Integer): TBytes;

begin
  BytesFromVar(Result,aLocation,aSize);
end;

procedure BytesToVar(const aBytes: TBytes; out aLocation; aSize: Integer);

begin
  if aSize>Length(aBytes) then
    aSize:=Length(aBytes);
  Move(aBytes[0],aLocation,aSize);
end;

procedure BytesToVar(const aBytes: TBytes; out aLocation: Pointer);

begin
  BytesToVar(aBytes,aLocation,Length(aBytes));
end;

function HexStrToBytes(const aHexStr: String): TBytes;

begin
  Result:=[];
  HexStrToBytes(aHexStr,Result);
end;

function HexStrToString(const aHexStr: String): String;
var
  aBytes: TBytes;
  l: SizeInt;
begin
  aBytes:=[];
  HexStrToBytes(aHexStr,aBytes);
  l:=length(aBytes);
  if l=0 then exit;
  SetLength(Result{%H-},l);
  Move(aBytes[0],Result[1],l);
end;

procedure HexStrToBytes(const aHexStr: String; out aBytes: TBytes);

const
  Convert: array['0'..'f'] of SmallInt =
    ( 0, 1, 2, 3, 4, 5, 6, 7, 8, 9,-1,-1,-1,-1,-1,-1,
     -1,10,11,12,13,14,15,-1,-1,-1,-1,-1,-1,-1,-1,-1,
     -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
     -1,10,11,12,13,14,15);

Var
  Len : LongInt;
  P: PAnsiChar;
  PResult: PByte;

begin
  Len:=Length(aHexStr);
  aBytes:=[];
  SetLength(aBytes, (Len+1) div 2);
  if Len=0 then Exit;
  P := PAnsiChar(aHexStr);
  PResult := PByte(aBytes);
  while Len > 0 do
  begin
    PResult^ := (Convert[P[0]] shl 4) + Convert[P[1]];
    Inc(PResult);
    Inc(P, 2);
    Dec(Len, 2);
  end;
end;

function BytesToHexStr(const aSource: AnsiString): Ansistring;

begin
  BytesToHexStr(Result,aSource);
end;

procedure BytesToHexStr(out aHexStr: AnsiString; const aSource: AnsiString);

begin
  BytesToHexStr(aHexStr,PByte(PChar(aSource)),Length(aSource))
end;

procedure BytesToHexStr(out aHexStr : AnsiString; aBytes : PByte; aSize : Integer);
var
  I: Integer;
  PB : Pbyte;
  PC : PAnsiChar;

begin
  aHexStr:='';
  if aSize=0 then
    exit;
  SetLength(aHexStr,aSize*2);
  PB:=aBytes;
  PC:=PChar(aHexStr);
  for I:=0 to aSize-1 do
    begin
    PC^:=HexDigits[PB^ shr 4];
    Inc(PC);
    PC^:=HexDigits[PB^ and $f];
    Inc(PC);
    Inc(PB);
    end;
end;

procedure BytesToHexStr(out aHexStr: AnsiString; aBytes: TBytes);

begin
  BytesToHexStr(aHexStr,PByte(aBytes),Length(aBytes));
end;

function BytesToHexStr(aBytes: TBytes): AnsiString;

begin
  BytesToHexStr(Result,aBytes);
end;

procedure BytesToHexStrAppend(aBytes: TBytes; var aHexStr: AnsiString);

begin
  aHexStr:=aHexStr+BytesToHexStr(aBytes);
end;

function StringToHex(const s: string): string;
begin
  Result:='';
  if s='' then exit;
  BytesToHexStr(Result,@s[1],length(s));
end;

function GetBase64EncodedSize(const SourceSize: Int32; const MultiLines: Boolean): Int32;
var
  Lines: Int32;
begin
  Result := (SourceSize div 3) * 4;
  if SourceSize mod 3 > 0 then
    Inc(Result, 4);
  if MultiLines then
  begin
    Lines := Result div 76;
    Inc(Result, Lines*2); // #13#10 for each lines
  end;
end;

procedure BytesEncodeBase64(Source: Tbytes; out Dest: AnsiString; const IsURL, MultiLines, Padding: Boolean);

const
  FCodingTable: string = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/';
  FCodingTableURL: string = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_';

  procedure XBufferEncode64_1(var DestBuf: PByte; const AIn1: Byte; const IsURL: Boolean); inline;
  begin
    if IsURL then
    begin
      DestBuf[0] := Ord(FCodingTableURL[((AIn1 shr 2) and 63) + 1]);
      DestBuf[1] := Ord(FCodingTableURL[((AIn1 shl 4) and 63) + 1]);
    end else begin
      DestBuf[0] := Ord(FCodingTable[((AIn1 shr 2) and 63) + 1]);
      DestBuf[1] := Ord(FCodingTable[((AIn1 shl 4) and 63) + 1]);
    end;
    Inc(DestBuf,2);
  end;

  procedure XBufferEncode64_2(var DestBuf: PByte; const AIn1, AIn2: Byte; const IsURL: Boolean); inline;
  begin
    if IsURL then
    begin
      DestBuf[0] := Ord(FCodingTableURL[((AIn1 shr 2) and 63) + 1]);
      DestBuf[1] := Ord(FCodingTableURL[(((AIn1 shl 4) or (AIn2 shr 4)) and 63) + 1]);
      DestBuf[2] := Ord(FCodingTableURL[((AIn2 shl 2) and 63) + 1]);
    end else begin
      DestBuf[0] := Ord(FCodingTable[((AIn1 shr 2) and 63) + 1]);
      DestBuf[1] := Ord(FCodingTable[(((AIn1 shl 4) or (AIn2 shr 4)) and 63) + 1]);
      DestBuf[2] := Ord(FCodingTable[((AIn2 shl 2) and 63) + 1]);
    end;
    Inc(DestBuf,3);
  end;

  procedure XBufferEncode64_3(var DestBuf: PByte; const AIn1, AIn2, AIn3: Byte; const IsURL: Boolean); inline;
  begin
    if IsURL then
    begin
      DestBuf[0] := Ord(FCodingTableURL[((AIn1 shr 2) and 63) + 1]);
      DestBuf[1] := Ord(FCodingTableURL[(((AIn1 shl 4) or (AIn2 shr 4)) and 63) + 1]);
      DestBuf[2] := Ord(FCodingTableURL[(((AIn2 shl 2) or (AIn3 shr 6)) and 63) + 1]);
      DestBuf[3] := Ord(FCodingTableURL[(Ord(AIn3) and 63) + 1]);
    end else begin
      DestBuf[0] := Ord(FCodingTable[((AIn1 shr 2) and 63) + 1]);
      DestBuf[1] := Ord(FCodingTable[(((AIn1 shl 4) or (AIn2 shr 4)) and 63) + 1]);
      DestBuf[2] := Ord(FCodingTable[(((AIn2 shl 2) or (AIn3 shr 6)) and 63) + 1]);
      DestBuf[3] := Ord(FCodingTable[(Ord(AIn3) and 63) + 1]);
    end;
    Inc(DestBuf,4);
  end;

var
  BufSize, BufSize3: Int32;
  Ch1, Ch2, Ch3: Byte;
  DestBuf, SourceBuf: PByte;
  DestCapacity, DestSize: Int32;
  Index, IndexCRLF : Int32;
begin
  BufSize := Length(Source);
  if BufSize = 0 then
    Exit;
  DestCapacity := GetBase64EncodedSize(BufSize, MultiLines);
  DestSize := 0;
  Dest:='';
  SetLength(Dest, DestCapacity);
  SourceBuf := PByte(Source);
  DestBuf := PByte(Dest);
  IndexCRLF := 0;
  Index := 0;
  BufSize3 := (BufSize div 3)*3;
  while Index < BufSize3 do
  begin // Process the buffer up to the trailing 2 chars
    Ch1 := SourceBuf[0];
    Ch2 := SourceBuf[1];
    Ch3 := SourceBuf[2];
    SourceBuf := Pointer(PtrUInt(SourceBuf)+3);
    Inc(Index, 3);
    XBufferEncode64_3(DestBuf, Ch1, Ch2, Ch3, IsURL);
    Inc(DestSize, 4);
    if MultiLines then
    begin
      if (IndexCRLF = 18) and (Index < BufSize3) then // KW 20170405 BufSize -> BufSize3
      begin
        DestBuf[0] := Ord(#13);
        DestBuf[1] := Ord(#10);
        DestBuf := Pointer(PtrUInt(DestBuf)+2);
        Inc(DestSize, 2);
        IndexCRLF := 0;
      end else
        Inc(IndexCRLF);
    end;
  end;
  if MultiLines and (IndexCRLF = 19) and (Index < BufSize) then  // KW 20170405 IndexCRLF=18 -> 19
  begin
    DestBuf[0] := Ord(#13);
    DestBuf[1] := Ord(#10);
    DestBuf := Pointer(PtrUInt(DestBuf)+2);
    Inc(DestSize, 2);
  end;
  if Index = BufSize-2 then // Last remaining 2 chars
  begin
    Ch1 := SourceBuf[0];
    Ch2 := SourceBuf[1];
    XBufferEncode64_2(DestBuf, Ch1, Ch2, IsURL);
    Inc(DestSize, 3);
    if Padding then
    begin
      DestBuf[0] := Ord('=');
      Inc(DestSize);
    end;
  end else if Index = BufSize-1 then // Last remaining char
  begin
    Ch1 := Source[Index];
    XBufferEncode64_1(DestBuf, Ch1, IsURL);
    Inc(DestSize, 2);
    if Padding then
    begin
      DestBuf[0] := Ord('=');
      DestBuf[1] := Ord('=');
      Inc(DestSize, 2);
    end;
  end;
  SetLength(Dest,DestSize);
end;

function BytesEncodeBase64(Source: Tbytes; const IsURL, MultiLines,
  Padding: Boolean): AnsiString;

begin
  BytesEncodeBase64(Source,Result,IsURL, MultiLines, Padding);
end;

function BytesToStr(const aBytes: TBytes): string;
begin
  SetLength(Result{%H-},length(aBytes));
  if aBytes=nil then exit;
  Move(aBytes[0],Result[1],length(aBytes));
end;

function CryptoGetRandomBytes(Buffer: PByte; const Count: Integer;
  ZeroBytesAllowed: boolean): Boolean;

var
  P, PEnd: PByte;
  B: Byte;

begin
  if Count<=0 then
    Exit(True);
  Result:=TrySecureRandomBytes(Buffer,Count);
  if not (Result and not ZeroBytesAllowed) then
    Exit;
  P:=Buffer;
  PEnd:=Buffer+Count;
  while P<PEnd do
    begin
    while P^=0 do
      begin
      if not TrySecureRandomBytes(@B,1) then
        begin
        FillChar(Buffer^,Count,0);
        Exit(False);
        end;
      P^:=B;
      end;
    Inc(P);
    end;
end;


function ExtractBetween(const ASource, aStart, aEnd: String): String;

Var
  P1,P2 : Integer;

begin
  Result:='';
  P1:=Pos(aStart,ASource);
  if P1<=0 then exit;
  Inc(P1,Length(aStart));
  P2:=Pos(aEnd,ASource,P1);
  if P2<=0 then exit;
  Result:=Copy(aSource,P1,P2-P1);
end;

function InsecureRandomBytes(aBytes : PByte; aCount: Integer): Boolean;

Var
  P, PEnd : PByte;
begin
  P:=aBytes;
  PEnd:=aBytes;
  if aCount>0 then
    PEnd:=aBytes+aCount;
  while P<PEnd do
    begin
    P^:=Random(256);
    Inc(P);
    end;
  Result:=True;
end;

{$IF DEFINED(WIN32) or DEFINED(WIN64)}
type
  TBCryptGenRandom = function(hAlgorithm: Pointer; pbBuffer: PByte; cbBuffer: ULONG; dwFlags: ULONG): LONG; stdcall;
  TRtlGenRandom = function(RandomBuffer: Pointer; RandomBufferLength: ULONG): BOOLEAN; stdcall;

const
  BCRYPT_USE_SYSTEM_PREFERRED_RNG = 2;

var
  WinBCryptGenRandom: TBCryptGenRandom = nil;
  WinRtlGenRandom: TRtlGenRandom = nil;

// Look up BCryptGenRandom and RtlGenRandom (SystemFunction036).
procedure LoadWinRandom;

var
  lLib: HMODULE;

begin
  lLib:=LoadLibrary('bcrypt.dll');
  if lLib<>0 then
    Pointer(WinBCryptGenRandom):=GetProcAddress(lLib,'BCryptGenRandom');
  lLib:=LoadLibrary('advapi32.dll');
  if lLib<>0 then
    Pointer(WinRtlGenRandom):=GetProcAddress(lLib,'SystemFunction036');
end;
{$ENDIF}

{$IF DEFINED(UNIX) and not DEFINED(DARWIN)}
// Fill aCount bytes at aBytes from /dev/urandom.
function DevURandomBytes(aBytes : PByte; aCount: Integer): Boolean;

var
  lHandle: THandle;
  lRead: Longint;

begin
  Result:=False;
  lHandle:=FileOpen('/dev/urandom',fmOpenRead or fmShareDenyNone);
  if lHandle=THandle(-1) then
    Exit;
  try
    while aCount>0 do
      begin
      lRead:=FileRead(lHandle,aBytes^,aCount);
      if lRead<=0 then
        Exit;
      Inc(aBytes,lRead);
      Dec(aCount,lRead);
      end;
    Result:=True;
  finally
    FileClose(lHandle);
  end;
end;
{$ENDIF}


function OSGetRandomBytes(aBytes : PByte; aCount: Integer): Boolean;

begin
  if aCount<=0 then
    Exit(aCount=0);
{$IF DEFINED(WIN32) or DEFINED(WIN64)}
  Result:=Assigned(WinBCryptGenRandom)
          and (WinBCryptGenRandom(Nil,aBytes,aCount,BCRYPT_USE_SYSTEM_PREFERRED_RNG)=0);
  if not Result and Assigned(WinRtlGenRandom) then
    Result:=WinRtlGenRandom(aBytes,aCount);
{$ELSEIF DEFINED(DARWIN)}
  arc4random_buf(aBytes,aCount);
  Result:=True;
{$ELSEIF DEFINED(UNIX)}
  Result:=DevURandomBytes(aBytes,aCount);
{$ELSE}
  Result:=False;
{$ENDIF}
end;


function OSRandomBytesAvailable: Boolean;

begin
{$IF DEFINED(WIN32) or DEFINED(WIN64)}
  Result:=Assigned(WinBCryptGenRandom) or Assigned(WinRtlGenRandom);
{$ELSEIF DEFINED(UNIX)}
  Result:=True;
{$ELSE}
  Result:=False;
{$ENDIF}
end;


function CryptoRandomBytesAvailable: Boolean;

begin
  Result:=Assigned(GetRandomBytes) and (Pointer(GetRandomBytes)<>Pointer(@InsecureRandomBytes));
end;


function TrySecureRandomBytes(aBytes : PByte; aCount: Integer) : Boolean;

begin
  if aCount<=0 then
    Exit(True);
  Result:=CryptoRandomBytesAvailable and GetRandomBytes(aBytes,aCount);
  if not Result then
    FillChar(aBytes^,aCount,0);
end;


initialization
{$IF DEFINED(WIN32) or DEFINED(WIN64)}
  LoadWinRandom;
{$ENDIF}
  if OSRandomBytesAvailable then
    GetRandomBytes:=@OSGetRandomBytes
  else
    begin
    Randomize;
    GetRandomBytes:=@InsecureRandomBytes;
    end;
end.
