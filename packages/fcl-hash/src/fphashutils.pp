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

Procedure BytesFromVar(out aBytes : TBytes; aLocation : Pointer; aSize : Integer);
Function BytesFromVar(aLocation : Pointer; aSize : Integer) : TBytes;
// Copy at most aSize bytes of aBytes to aLocation; the rest of the aSize bytes at aLocation is set to zero.
Procedure BytesToVar(const aBytes : TBytes; out aLocation; aSize : Integer);
// Copy all bytes of aBytes to the memory at aLocation, which must have room for Length(aBytes) bytes.
Procedure BytesToVar(const aBytes : TBytes; aLocation : Pointer);

// Bytes from a hex string, upper or lower case. EHashUtil for an odd length or a non-hex character.
Procedure HexStrToBytes(Const aHexStr : UnicodeString; out aBytes : TBytes); overload;
Procedure HexStrToBytes(Const aHexStr : AnsiString; out aBytes : TBytes); overload;
Function HexStrToBytes(Const aHexStr : String) : TBytes; overload;
Function HexStrToString(Const aHexStr :  String) : AnsiString; overload;

Function BytesToHexStr(Const aSource : AnsiString) : Ansistring; overload;
Procedure BytesToHexStr(out aHexStr : AnsiString;Const aSource : AnsiString); overload;
Procedure BytesToHexStr(out aHexStr : AnsiString; aBytes : PByte; aSize : Integer); overload;
Procedure BytesToHexStr(out aHexStr : AnsiString; aBytes : TBytes); overload;
Function BytesToHexStr(aBytes : TBytes) : AnsiString; overload;
Procedure BytesToHexStrAppend(aBytes : TBytes;var aHexStr : AnsiString);
Function StringToHex(const s: ansistring): ansistring; overload;

Procedure BytesEncodeBase64(Source: Tbytes; out Dest: AnsiString; const IsURL, MultiLines, Padding: Boolean);
Function BytesEncodeBase64(Source: Tbytes; const IsURL, MultiLines, Padding: Boolean) : AnsiString;
Function BytesToStr(const aBytes: TBytes): string; overload;

// Fill Count bytes at Buffer from GetRandomBytes, or from a generator seeded by it when it fails.
// False with a zeroed buffer when no random bytes are available; True without filling for Count <= 0.
Function CryptoGetRandomBytes(Buffer: PByte; const Count: Integer; ZeroBytesAllowed: boolean = true): Boolean;
Function ExtractBetween(const ASource,aStart,aEnd : String) : String;
// True when the aSize bytes at A and B are equal. The time taken does not depend on the contents.
Function ConstantTimeEqual(A, B: PByte; aSize: Integer): Boolean;

Type
  TGetRandomBytes = function(aBytes : PByte; aCount: Integer): Boolean;

// Fill aCount bytes at aBytes from the operating system's cryptographic random source.
// Uses BCryptGenRandom on Windows, getrandom on Linux, arc4random_buf on Darwin,
// random_get on WASI and /dev/urandom on other Unix systems. Returns False if no such source is available.
Function OSGetRandomBytes(aBytes : PByte; aCount: Integer): Boolean;

// True if OSGetRandomBytes is supported on this target.
Function OSRandomBytesAvailable : Boolean;

// Fill aCount bytes at aBytes from the RTL Random. Not cryptographically secure.
Function InsecureRandomBytes(aBytes : PByte; aCount: Integer): Boolean;

// True when GetRandomBytes is set and is not InsecureRandomBytes.
Function CryptoRandomBytesAvailable : Boolean;

// Fill aCount bytes at aBytes from GetRandomBytes. EHashUtil when CryptoRandomBytesAvailable is False or the source fails.
Procedure SecureRandomBytes(aBytes : PByte; aCount: Integer); overload;
// aCount bytes from GetRandomBytes. EHashUtil when CryptoRandomBytesAvailable is False or the source fails.
Function SecureRandomBytes(aCount: Integer) : TBytes; overload;

var
  // Random byte source used by this package (RSA, ECC, one-time passwords).
  // Defaults to OSGetRandomBytes. On targets without a system source it defaults to InsecureRandomBytes:
  // keys, padding and secrets are then predictable. Check CryptoRandomBytesAvailable, or install a secure source here.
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

var
  lCount: Integer;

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
  function DigitValue(aPos: Integer): Byte;
  begin
    case aHexStr[aPos] of
      '0'..'9': Result:=Ord(aHexStr[aPos])-Ord('0');
      'A'..'F': Result:=Ord(aHexStr[aPos])-Ord('A')+10;
      'a'..'f': Result:=Ord(aHexStr[aPos])-Ord('a')+10;
    else
      raise EHashUtil.CreateFmt('Invalid hex digit "%s" at position %d',[aHexStr[aPos],aPos]);
    end;
  end;

Var
  I : Integer;

begin
  aBytes:=[];
  if Odd(Length(aHexStr)) then
    raise EHashUtil.CreateFmt('Hex string has an odd length: %d',[Length(aHexStr)]);
  SetLength(aBytes, Length(aHexStr) div 2);
  for I:=0 to Length(aBytes)-1 do
    aBytes[I]:=(DigitValue(2*I+1) shl 4) or DigitValue(2*I+2);
end;


procedure HexStrToBytes(const aHexStr: UnicodeString; out aBytes: TBytes);

begin
  // Hex digits are ASCII
  HexStrToBytes(AnsiString(aHexStr),aBytes);
end;

function BytesToHexStr(const aSource: AnsiString): Ansistring;

begin
  BytesToHexStr(Result,aSource);
end;

procedure BytesToHexStr(out aHexStr: AnsiString; const aSource: AnsiString);

begin
  BytesToHexStr(aHexStr,PByte(PAnsiChar(aSource)),Length(aSource))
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
  PC:=PAnsiChar(aHexStr);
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

type
  TLecuyer = record
    rs1, rs2, rs3: UInt32;
    SeedCount: UInt32;
    ZeroBytesAllowed: boolean;
    procedure Seed;
    function Next: UInt32;
  end;


procedure TLecuyer.Seed;
var
  VLI: Array[0..2] of UInt32;
  I : Integer;

begin
  I:=0;
  Repeat
    Inc(I);
    if (Pointer(GetRandomBytes)=Nil) or not GetRandomBytes(@VLI,Sizeof(VLI)) then
       Raise EHashUtil.Create('Cannot seed Lecuyer: no random bytes');
    rs1 := VLI[0];
    rs2 := VLI[1];
    rs3 := VLI[2];
  Until ((rs1>1) and (rs2>7) and (rs3>15)) or (I>100);
  FillChar(VLI,SizeOf(VLI),0);
  if I>100 then
    Raise EHashUtil.Create('Cannot seed Lecuyer: no suitable random bytes');
  SeedCount := 1;
end;

function TLecuyer.Next: UInt32;
begin
  repeat
    if SeedCount and $FFFF = 0 then // reseed after 256KB of output
      Seed
    else
      Inc(SeedCount);
    Result := rs1;
    rs1 := ((Result and -2) shl 12) xor (((Result shl 13) xor Result) shr 19);
    Result := rs2;
    rs2 := ((Result and -8) shl 4) xor (((Result shl 2) xor Result) shr 25);
    Result := rs3;
    rs3 := ((Result and -16) shl 17) xor (((Result shl 3) xor Result) shr 11);
    Result := rs1 xor rs2 xor Result;
    if ZeroBytesAllowed then exit;
    if ((Result and $ff)<>0)
        and ((Result and $ff00)<>0)
        and ((Result and $ff0000)<>0)
        and ((Result and $ff000000)<>0) then
      exit;
  until false;
end;

function CryptoGetRandomBytes(Buffer: PByte; const Count: Integer;
  ZeroBytesAllowed: boolean): Boolean;
var
  I, Remainder, Rounds: Integer;
  Lecuyer: TLecuyer;
  R: UInt32;
  B: Byte;
begin
  if Count<=0 then
    Exit(True);
  // Use the random source directly when it works; the Lecuyer generator is the fallback.
  if (Pointer(GetRandomBytes)<>Nil) and GetRandomBytes(Buffer,Count) then
    begin
    Result:=True;
    if not ZeroBytesAllowed then
      for I:=0 to Count-1 do
        while Buffer[I]=0 do
          begin
          if not GetRandomBytes(@B,1) then
            Exit(False);
          Buffer[I]:=B;
          end;
    Exit;
    end;
  Result := True;
  Lecuyer.ZeroBytesAllowed:=ZeroBytesAllowed;
  try
    Lecuyer.Seed;
    Rounds := Count div SizeOf(UInt32);
    for I := 0 to Rounds-1 do
    begin
      R := Lecuyer.Next;
      Move(R, Buffer[I*SizeOf(UInt32)], SizeOf(UInt32));
    end;
    Remainder := Count mod SizeOf(UInt32);
    if Remainder > 0 then
    begin
      R := Lecuyer.Next;
      Move(R, Buffer[Rounds*SizeOf(UInt32)], Remainder);
      R:=R-R;// Silence compiler warning
    end;
  except
    // Seeding failed
    on EHashUtil do
    begin
      FillChar(Buffer^, Count, 0);
      Result := False;
    end;
  end;
end;

function ConstantTimeEqual(A, B: PByte; aSize: Integer): Boolean;

var
  I: Integer;
  Diff: Byte;

begin
  Diff:=0;
  for I:=0 to aSize-1 do
    Diff:=Diff or (A[I] xor B[I]);
  Result:=Diff=0;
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
  i: Integer;
  P : PByte;
begin
  P:=aBytes;
  i:=0;
  while i<aCount do
    begin
    P^:=Random(256);
    Inc(P);
    inc(i);
    end;
  Result:=True;
end;

{$IF DEFINED(UNIX) and not DEFINED(DARWIN)}
// Fill aCount bytes at aBytes from /dev/urandom.
function DevURandomBytes(aBytes : PByte; aCount: Integer): Boolean;

var
  lHandle: THandle;
  lRead: Integer;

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

{$IFDEF LINUX}
var
  lRead: ssize_t;
{$ENDIF}

begin
  if aCount<=0 then
    Exit(aCount=0);
{$IF DEFINED(MSWINDOWS)}
  Result:=BCryptGenRandom(Nil,aBytes,aCount,BCRYPT_USE_SYSTEM_PREFERRED_RNG)=0;
{$ELSEIF DEFINED(DARWIN)}
  arc4random_buf(aBytes,aCount);
  Result:=True;
{$ELSEIF DEFINED(LINUX)}
  Result:=True;
  while aCount>0 do
    begin
    lRead:=getrandom(aBytes,aCount,0);
    if lRead<0 then
      begin
      if fpgeterrno=ESysEINTR then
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


procedure SecureRandomBytes(aBytes : PByte; aCount: Integer);

begin
  if aCount<0 then
    Raise EHashUtil.CreateFmt(SErrRandomCount,[aCount]);
  if aCount=0 then
    Exit;
  if not CryptoRandomBytesAvailable then
    Raise EHashUtil.Create(SErrNoSecureRandom);
  if not GetRandomBytes(aBytes,aCount) then
    begin
    FillChar(aBytes^,aCount,0);
    Raise EHashUtil.Create(SErrSecureRandomFailed);
    end;
end;


function SecureRandomBytes(aCount: Integer) : TBytes;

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

