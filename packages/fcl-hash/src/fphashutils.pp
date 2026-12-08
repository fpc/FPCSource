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


{$IFNDEF FPC_DOTTEDUNITS}
unit fphashutils;
{$ENDIF FPC_DOTTEDUNITS}

{$mode ObjFPC}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

Type
  EHashUtil = Class(Exception);

Procedure BytesFromVar(out aBytes : TBytes; aLocation : Pointer; aSize : SizeInt);
Function BytesFromVar(aLocation : Pointer; aSize : SizeInt) : TBytes;
// Copy at most aSize bytes of aBytes to aLocation; the rest of the aSize bytes at aLocation is set to zero.
Procedure BytesToVar(const aBytes : TBytes; out aLocation; aSize : SizeInt);
// Copy all bytes of aBytes to the memory at aLocation, which must have room for Length(aBytes) bytes.
Procedure BytesToVar(const aBytes : TBytes; aLocation : Pointer);

// Bytes from a hex string, upper or lower case. EHashUtil for an odd length or a non-hex character.
Procedure HexStrToBytes(Const aHexStr : UnicodeString; out aBytes : TBytes); overload;
Procedure HexStrToBytes(Const aHexStr : AnsiString; out aBytes : TBytes); overload;
Function HexStrToBytes(Const aHexStr : String) : TBytes; overload;
Function HexStrToString(Const aHexStr :  String) : AnsiString; overload;

Function BytesToHexStr(Const aSource : AnsiString) : Ansistring; overload;
Procedure BytesToHexStr(out aHexStr : AnsiString;Const aSource : AnsiString); overload;
Procedure BytesToHexStr(out aHexStr : AnsiString; aBytes : PByte; aSize : SizeInt); overload;
Procedure BytesToHexStr(out aHexStr : AnsiString; const aBytes : TBytes); overload;
Function BytesToHexStr(const aBytes : TBytes) : AnsiString; overload;
Procedure BytesToHexStrAppend(const aBytes : TBytes;var aHexStr : AnsiString);
Function StringToHex(const s: ansistring): ansistring; overload;

Procedure BytesEncodeBase64(const Source: Tbytes; out Dest: AnsiString; const IsURL, MultiLines, Padding: Boolean);
Function BytesEncodeBase64(const Source: Tbytes; const IsURL, MultiLines, Padding: Boolean) : AnsiString;
Function BytesToStr(const aBytes: TBytes): string; overload;

// Fill Count bytes at Buffer with TrySecureRandomBytes; when ZeroBytesAllowed is False, zero bytes are drawn again.
// False with a zeroed buffer when no secure random bytes are available; True without filling for Count <= 0.
Function CryptoGetRandomBytes(Buffer: PByte; const Count: SizeInt; ZeroBytesAllowed: boolean = true): Boolean;
Function ExtractBetween(const ASource,aStart,aEnd : String) : String;
// True when the aSize bytes at A and B are equal. The time taken does not depend on the contents.
Function ConstantTimeEqual(A, B: PByte; aSize : SizeInt): Boolean;

Type
  TGetRandomBytes = function(aBytes : PByte; aCount: SizeInt): Boolean;

// Fill aCount bytes at aBytes from the operating system's cryptographic random source.
// Uses BCryptGenRandom on Windows, getrandom on Linux, arc4random_buf on Darwin,
// random_get on WASI and /dev/urandom on other Unix systems. Returns False if no such source is available.
Function OSGetRandomBytes(aBytes : PByte; aCount: SizeInt): Boolean;

// True if OSGetRandomBytes is supported on this target.
Function OSRandomBytesAvailable : Boolean;

// Fill aCount bytes at aBytes from the RTL Random. Not cryptographically secure.
Function InsecureRandomBytes(aBytes : PByte; aCount: SizeInt): Boolean;

// True when GetRandomBytes is set and is not InsecureRandomBytes.
Function CryptoRandomBytesAvailable : Boolean;

// Fill aCount bytes at aBytes from GetRandomBytes. False, with the bytes zeroed, when CryptoRandomBytesAvailable
// is False or the source fails; True without filling for aCount <= 0.
Function TrySecureRandomBytes(aBytes : PByte; aCount: SizeInt) : Boolean;
// Fill aCount bytes at aBytes from GetRandomBytes. EHashUtil when CryptoRandomBytesAvailable is False or the source fails.
Procedure SecureRandomBytes(aBytes : PByte; aCount: SizeInt); overload;
// aCount bytes from GetRandomBytes. EHashUtil when CryptoRandomBytesAvailable is False or the source fails.
Function SecureRandomBytes(aCount: SizeInt) : TBytes; overload;

var
  // Random byte source used by this package (RSA, ECC, one-time passwords), through TrySecureRandomBytes.
  // Defaults to OSGetRandomBytes. On targets without a system source it defaults to InsecureRandomBytes,
  // which the package refuses: key generation, signing and padding then fail. Install a secure source here.
  GetRandomBytes : TGetRandomBytes;


implementation

{$IF DEFINED(MSWINDOWS) or DEFINED(LINUX)}
uses
{$IFDEF FPC_DOTTEDUNITS}
  {$IFDEF MSWINDOWS}WinApi.BCrypt{$ELSE}LinuxApi, UnixApi.Base{$ENDIF};
{$ELSE FPC_DOTTEDUNITS}
  {$IFDEF MSWINDOWS}bcrypt{$ELSE}linux, baseunix{$ENDIF};
{$ENDIF FPC_DOTTEDUNITS}
{$ENDIF}

{$IFDEF WASI}
uses
{$IFDEF FPC_DOTTEDUNITS}
  WASIApi.WASIApi;
{$ELSE FPC_DOTTEDUNITS}
  wasiapi;
{$ENDIF FPC_DOTTEDUNITS}
{$ENDIF}

{$IFDEF DARWIN}
procedure arc4random_buf(aBuf: Pointer; aCount: SizeUInt); cdecl; external 'c' name 'arc4random_buf';
{$ENDIF}

resourcestring
  SErrRandomCount = 'Invalid random byte count: %d';
  SErrNoSecureRandom = 'No cryptographically secure random source is available';
  SErrSecureRandomFailed = 'The cryptographically secure random source failed';
  SErrHexDigit = 'Invalid hex digit "%s" at position %d';
  SErrHexOddLength = 'Hex string has an odd length: %d';

Const
  HexDigits: Array[0..15] of AnsiChar = ('0','1','2','3','4','5','6','7','8','9','A','B','C','D','E','F');
  // Largest byte count passed to a single OS random call
  RandomChunk = 1 shl 30;

procedure BytesFromVar(out aBytes: TBytes; aLocation: Pointer; aSize : SizeInt);

begin
  aBytes:=[];
  SetLength(aBytes,aSize);
  if aSize>0 then
    Move(aLocation^,aBytes[0],aSize);
end;

function BytesFromVar(aLocation: Pointer; aSize : SizeInt): TBytes;

begin
  BytesFromVar(Result,aLocation,aSize);
end;

procedure BytesToVar(const aBytes: TBytes; out aLocation; aSize : SizeInt);

var
  lCount: SizeInt;

begin
  if aSize<=0 then
    Exit;
  lCount:=Length(aBytes);
  if lCount>aSize then
    lCount:=aSize;
  if lCount>0 then
    Move(aBytes[0],aLocation,lCount);
  if aSize>lCount then
    FillChar(PByte(@aLocation)[lCount],aSize-lCount,0);
end;

procedure BytesToVar(const aBytes: TBytes; aLocation: Pointer);

begin
  if Length(aBytes)>0 then
    Move(aBytes[0],aLocation^,Length(aBytes));
end;

function HexStrToBytes(const aHexStr: String): TBytes;

begin
  Result:=[];
  HexStrToBytes(aHexStr,Result);
end;

function HexStrToString(const aHexStr: String): AnsiString;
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

Procedure HexStrToBytes(Const aHexStr : AnsiString; out aBytes : TBytes); overload;

  // Value of hex digit at position aPos, EHashUtil for any other character.
  function DigitValue(aPos: SizeInt): Byte;
  begin
    case aHexStr[aPos] of
      '0'..'9': Result:=Ord(aHexStr[aPos])-Ord('0');
      'A'..'F': Result:=Ord(aHexStr[aPos])-Ord('A')+10;
      'a'..'f': Result:=Ord(aHexStr[aPos])-Ord('a')+10;
    else
      raise EHashUtil.CreateFmt(SErrHexDigit,[aHexStr[aPos],aPos]);
    end;
  end;

Var
  lPos : SizeInt;
  lOut : PByte;

begin
  aBytes:=[];
  if Odd(Length(aHexStr)) then
    raise EHashUtil.CreateFmt(SErrHexOddLength,[Length(aHexStr)]);
  SetLength(aBytes, Length(aHexStr) div 2);
  lOut:=PByte(aBytes);
  lPos:=1;
  while lPos<Length(aHexStr) do
    begin
    lOut^:=(DigitValue(lPos) shl 4) or DigitValue(lPos+1);
    Inc(lOut);
    Inc(lPos,2);
    end;
end;


procedure HexStrToBytes(const aHexStr: UnicodeString; out aBytes: TBytes);

var
  lChar, lEnd: PWideChar;
  lAnsi: AnsiString;
  lOut: PAnsiChar;

begin
  lAnsi:='';
  SetLength(lAnsi,Length(aHexStr));
  lChar:=PWideChar(aHexStr);
  lEnd:=lChar+Length(aHexStr);
  lOut:=PAnsiChar(lAnsi);
  while lChar<lEnd do
    begin
    if Ord(lChar^)>127 then
      raise EHashUtil.CreateFmt(SErrHexDigit,['U+'+IntToHex(Ord(lChar^),4),lChar-PWideChar(aHexStr)+1]);
    lOut^:=AnsiChar(Ord(lChar^));
    Inc(lChar);
    Inc(lOut);
    end;
  HexStrToBytes(lAnsi,aBytes);
end;

function BytesToHexStr(const aSource: AnsiString): Ansistring;

begin
  BytesToHexStr(Result,aSource);
end;

procedure BytesToHexStr(out aHexStr: AnsiString; const aSource: AnsiString);

begin
  BytesToHexStr(aHexStr,PByte(PAnsiChar(aSource)),Length(aSource))
end;

procedure BytesToHexStr(out aHexStr : AnsiString; aBytes : PByte; aSize : SizeInt);
var
  PB, PEnd : Pbyte;
  PC : PAnsiChar;

begin
  aHexStr:='';
  if aSize<=0 then
    exit;
  SetLength(aHexStr,aSize*2);
  PB:=aBytes;
  PEnd:=aBytes+aSize;
  PC:=PAnsiChar(aHexStr);
  while PB<PEnd do
    begin
    PC^:=HexDigits[PB^ shr 4];
    Inc(PC);
    PC^:=HexDigits[PB^ and $f];
    Inc(PC);
    Inc(PB);
    end;
end;

procedure BytesToHexStr(out aHexStr: AnsiString; const aBytes: TBytes);

begin
  BytesToHexStr(aHexStr,PByte(aBytes),Length(aBytes));
end;

function BytesToHexStr(const aBytes: TBytes): AnsiString;

begin
  BytesToHexStr(Result,aBytes);
end;

procedure BytesToHexStrAppend(const aBytes: TBytes; var aHexStr: AnsiString);

begin
  aHexStr:=aHexStr+BytesToHexStr(aBytes);
end;

function StringToHex(const s: ansistring): ansistring;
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

procedure BytesEncodeBase64(const Source: Tbytes; out Dest: AnsiString; const IsURL, MultiLines, Padding: Boolean);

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
  end else if Index = BufSize-1 then // Last remaining AnsiChar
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

function BytesEncodeBase64(const Source: Tbytes; const IsURL, MultiLines,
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

function CryptoGetRandomBytes(Buffer: PByte; const Count: SizeInt;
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


function ConstantTimeEqual(A, B: PByte; aSize : SizeInt): Boolean;

var
  AEnd: PByte;
  Diff: Byte;

begin
  Diff:=0;
  AEnd:=A;
  if aSize>0 then
    AEnd:=A+aSize;
  while A<AEnd do
    begin
    Diff:=Diff or (A^ xor B^);
    Inc(A);
    Inc(B);
    end;
  Result:=Diff=0;
end;

function ExtractBetween(const ASource, aStart, aEnd: String): String;

Var
  P1,P2 : SizeInt;

begin
  Result:='';
  P1:=Pos(aStart,ASource);
  if P1<=0 then exit;
  Inc(P1,Length(aStart));
  P2:=Pos(aEnd,ASource,P1);
  if P2<=0 then exit;
  Result:=Copy(aSource,P1,P2-P1);
end;

function InsecureRandomBytes(aBytes : PByte; aCount: SizeInt): Boolean;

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

{$IF DEFINED(UNIX) and not DEFINED(DARWIN)}
// Fill aCount bytes at aBytes from /dev/urandom.
function DevURandomBytes(aBytes : PByte; aCount: SizeInt): Boolean;

var
  lHandle: THandle;
  lRead, lChunk: Longint;

begin
  Result:=False;
{$IFDEF LINUX}
  repeat
    lHandle:=fpOpen('/dev/urandom',O_RDONLY or O_CLOEXEC);
  until (lHandle<>-1) or (fpgeterrno<>ESysEINTR);
  if lHandle=-1 then
    Exit;
{$ELSE}
  lHandle:=FileOpen('/dev/urandom',fmOpenRead or fmShareDenyNone);
  if lHandle=THandle(-1) then
    Exit;
{$ENDIF}
  try
    while aCount>0 do
      begin
      if aCount>RandomChunk then
        lChunk:=RandomChunk
      else
        lChunk:=aCount;
      lRead:=FileRead(lHandle,aBytes^,lChunk);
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


function OSGetRandomBytes(aBytes : PByte; aCount: SizeInt): Boolean;

{$IFDEF LINUX}
var
  lRead: ssize_t;
{$ENDIF}
{$IFDEF MSWINDOWS}
var
  lChunk: Longint;
{$ENDIF}

begin
  if aCount<=0 then
    Exit(aCount=0);
{$IF DEFINED(MSWINDOWS)}
  Result:=True;
  while Result and (aCount>0) do
    begin
    if aCount>RandomChunk then
      lChunk:=RandomChunk
    else
      lChunk:=aCount;
    Result:=BCryptGenRandom(Nil,aBytes,lChunk,BCRYPT_USE_SYSTEM_PREFERRED_RNG)=0;
    Inc(aBytes,lChunk);
    Dec(aCount,lChunk);
    end;
{$ELSEIF DEFINED(DARWIN)}
  arc4random_buf(aBytes,aCount);
  Result:=True;
{$ELSEIF DEFINED(LINUX)}
  Result:=True;
  while aCount>0 do
    begin
    lRead:=getrandom(aBytes,aCount,0);
    if lRead<=0 then
      begin
      if (lRead<0) and (fpgeterrno=ESysEINTR) then
        Continue;
      // Kernels before 3.17 have no getrandom.
      Exit(DevURandomBytes(aBytes,aCount));
      end;
    Inc(aBytes,lRead);
    Dec(aCount,lRead);
    end;
{$ELSEIF DEFINED(UNIX)}
  Result:=DevURandomBytes(aBytes,aCount);
{$ELSEIF DEFINED(WASI)}
  Result:=__wasi_random_get(PUInt8(aBytes),aCount)=__WASI_ERRNO_SUCCESS;
{$ELSE}
  Result:=False;
{$ENDIF}
end;


function OSRandomBytesAvailable: Boolean;

begin
{$IF DEFINED(MSWINDOWS) or DEFINED(UNIX) or DEFINED(WASI)}
  Result:=True;
{$ELSE}
  Result:=False;
{$ENDIF}
end;


function CryptoRandomBytesAvailable: Boolean;

begin
  Result:=Assigned(GetRandomBytes) and (Pointer(GetRandomBytes)<>Pointer(@InsecureRandomBytes));
end;


function TrySecureRandomBytes(aBytes : PByte; aCount: SizeInt) : Boolean;

begin
  if aCount<=0 then
    Exit(True);
  Result:=CryptoRandomBytesAvailable and GetRandomBytes(aBytes,aCount);
  if not Result then
    FillChar(aBytes^,aCount,0);
end;


procedure SecureRandomBytes(aBytes : PByte; aCount: SizeInt);

begin
  if aCount<0 then
    Raise EHashUtil.CreateFmt(SErrRandomCount,[aCount]);
  if aCount=0 then
    Exit;
  if not CryptoRandomBytesAvailable then
    Raise EHashUtil.Create(SErrNoSecureRandom);
  if not TrySecureRandomBytes(aBytes,aCount) then
    Raise EHashUtil.Create(SErrSecureRandomFailed);
end;


function SecureRandomBytes(aCount: SizeInt) : TBytes;

begin
  Result:=[];
  if aCount<0 then
    Raise EHashUtil.CreateFmt(SErrRandomCount,[aCount]);
  SetLength(Result,aCount);
  SecureRandomBytes(PByte(Result),aCount);
end;


initialization
  if OSRandomBytesAvailable then
    GetRandomBytes:=@OSGetRandomBytes
  else
    begin
    Randomize;
    GetRandomBytes:=@InsecureRandomBytes;
    end;
end.

