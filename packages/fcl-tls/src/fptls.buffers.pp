{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 (RFC 8446) message reader and writer, and the byte queue for records and data.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Buffers;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, FpTls.Consts, FpTls.Types;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, FpTls.Consts, FpTls.Types;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Bounds-checked reader over a byte range; raises ETLSError (decode_error) when reading past the end.
  TTLSReader = record
  private
    FData: PByte;
    FSize: Integer;
    FPos: Integer;
    procedure Need(aCount: Integer);
  public
    // Reader over aSize bytes at aData.
    procedure Init(aData: PByte; aSize: Integer);
    // Next byte.
    function ReadU8: Byte;
    // Next big-endian 16-bit value.
    function ReadU16: Word;
    // Next big-endian 24-bit value.
    function ReadU24: Integer;
    // Next aCount bytes.
    function ReadBytes(aCount: Integer): TBytes;
    // Reader over a vector with a length prefix of aLenSize (1, 2 or 3) bytes; skips the vector.
    function ReadVector(aLenSize: Integer): TTLSReader;
    // Raises ETLSError (decode_error) when bytes are left.
    procedure ExpectEnd;
    // Number of unread bytes.
    function Remaining: Integer;
    // True when all bytes are read.
    function AtEnd: Boolean;
    // Pointer to the next unread byte.
    function Current: PByte;
  end;

  // Growing byte buffer with big-endian integer and length-prefixed vector writers.
  TTLSWriter = record
  private
    FData: TBytes;
    FLen: SizeInt;
    procedure Grow(aCount: SizeInt);
  public
    // Empty buffer.
    procedure Init;
    // Append one byte.
    procedure AddU8(aValue: Byte);
    // Append a big-endian 16-bit value.
    procedure AddU16(aValue: Word);
    // Append a big-endian 24-bit value.
    procedure AddU24(aValue: Integer);
    // Append aCount bytes at aData.
    procedure AddBytes(aData: PByte; aCount: SizeInt); overload;
    // Append aData.
    procedure AddBytes(const aData: TBytes); overload;
    // Reserve a length prefix of aLenSize bytes; returns the position to pass to EndVector.
    function BeginVector(aLenSize: Integer): SizeInt;
    // Fill in the length prefix reserved at aPos by BeginVector.
    procedure EndVector(aPos: SizeInt; aLenSize: Integer);
    // Contents written so far.
    function Data: TBytes;
    // Number of bytes written.
    property Length: SizeInt read FLen;
  end;

  // FIFO byte queue.
  TTLSByteQueue = class
  private
    FData: TBytes;
    FHead: SizeInt;
    FTail: SizeInt;
    function GetCount: SizeInt;
  public
    // Append aCount bytes at aData.
    procedure Append(aData: PByte; aCount: SizeInt); overload;
    // Append aData.
    procedure Append(const aData: TBytes); overload;
    // Pointer to the first queued byte; valid until the next Append.
    function Peek: PByte;
    // Remove aCount bytes from the front.
    procedure Consume(aCount: SizeInt);
    // Move up to aCount bytes to aBuffer; returns the number moved.
    function Read(aBuffer: PByte; aCount: SizeInt): SizeInt;
    // Remove and return all queued bytes.
    function TakeAll: TBytes;
    // Remove all bytes and wipe the buffer.
    procedure Clear;
    // Wipe and release the buffer.
    destructor Destroy; override;
    // Number of queued bytes.
    property Count: SizeInt read GetCount;
  end;

implementation

resourcestring
  SErrDecode = 'Malformed message: %d bytes needed, %d left';
  SErrTrailing = 'Malformed message: %d unexpected trailing bytes';
  SErrVectorTooLong = 'Vector of %d bytes does not fit in a %d-byte length';

{ TTLSReader }

procedure TTLSReader.Init(aData: PByte; aSize: Integer);

begin
  FData:=aData;
  FSize:=aSize;
  FPos:=0;
end;


procedure TTLSReader.Need(aCount: Integer);

begin
  if (aCount<0) or (aCount>FSize-FPos) then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrDecode,[aCount,FSize-FPos]);
end;


function TTLSReader.ReadU8: Byte;

begin
  Need(1);
  Result:=FData[FPos];
  Inc(FPos);
end;


function TTLSReader.ReadU16: Word;

begin
  Need(2);
  Result:=(Word(FData[FPos]) shl 8) or FData[FPos+1];
  Inc(FPos,2);
end;


function TTLSReader.ReadU24: Integer;

begin
  Need(3);
  Result:=(Integer(FData[FPos]) shl 16) or (Integer(FData[FPos+1]) shl 8) or FData[FPos+2];
  Inc(FPos,3);
end;


function TTLSReader.ReadBytes(aCount: Integer): TBytes;

begin
  Need(aCount);
  Result:=nil;
  SetLength(Result,aCount);
  if aCount>0 then
    Move(FData[FPos],Result[0],aCount);
  Inc(FPos,aCount);
end;


function TTLSReader.ReadVector(aLenSize: Integer): TTLSReader;

var
  lLen: Integer;

begin
  case aLenSize of
    1: lLen:=ReadU8;
    2: lLen:=ReadU16;
  else
    lLen:=ReadU24;
  end;
  Need(lLen);
  Result.Init(FData+FPos,lLen);
  Inc(FPos,lLen);
end;


procedure TTLSReader.ExpectEnd;

begin
  if FPos<>FSize then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrTrailing,[FSize-FPos]);
end;


function TTLSReader.Remaining: Integer;

begin
  Result:=FSize-FPos;
end;


function TTLSReader.AtEnd: Boolean;

begin
  Result:=FPos>=FSize;
end;


function TTLSReader.Current: PByte;

begin
  Result:=FData+FPos;
end;


{ TTLSWriter }

procedure TTLSWriter.Init;

begin
  FData:=nil;
  FLen:=0;
end;


procedure TTLSWriter.Grow(aCount: SizeInt);

var
  lCap: SizeInt;

begin
  if FLen+aCount<=System.Length(FData) then
    Exit;
  lCap:=System.Length(FData)*2;
  if lCap<64 then
    lCap:=64;
  if lCap<FLen+aCount then
    lCap:=FLen+aCount;
  SetLength(FData,lCap);
end;


procedure TTLSWriter.AddU8(aValue: Byte);

begin
  Grow(1);
  FData[FLen]:=aValue;
  Inc(FLen);
end;


procedure TTLSWriter.AddU16(aValue: Word);

begin
  Grow(2);
  FData[FLen]:=Byte(aValue shr 8);
  FData[FLen+1]:=Byte(aValue);
  Inc(FLen,2);
end;


procedure TTLSWriter.AddU24(aValue: Integer);

begin
  Grow(3);
  FData[FLen]:=Byte(aValue shr 16);
  FData[FLen+1]:=Byte(aValue shr 8);
  FData[FLen+2]:=Byte(aValue);
  Inc(FLen,3);
end;


procedure TTLSWriter.AddBytes(aData: PByte; aCount: SizeInt);

begin
  if aCount<=0 then
    Exit;
  Grow(aCount);
  Move(aData^,FData[FLen],aCount);
  Inc(FLen,aCount);
end;


procedure TTLSWriter.AddBytes(const aData: TBytes);

begin
  AddBytes(PByte(aData),System.Length(aData));
end;


function TTLSWriter.BeginVector(aLenSize: Integer): SizeInt;

begin
  Result:=FLen;
  Grow(aLenSize);
  FillChar(FData[FLen],aLenSize,0);
  Inc(FLen,aLenSize);
end;


procedure TTLSWriter.EndVector(aPos: SizeInt; aLenSize: Integer);

var
  lLen: SizeInt;

begin
  lLen:=FLen-aPos-aLenSize;
  if lLen>=(1 shl (8*aLenSize)) then
    raise ETLSError.CreateAlertFmt(TLSAlertInternalError,SErrVectorTooLong,[lLen,aLenSize]);
  case aLenSize of
    1: FData[aPos]:=Byte(lLen);
    2:
      begin
      FData[aPos]:=Byte(lLen shr 8);
      FData[aPos+1]:=Byte(lLen);
      end;
  else
    FData[aPos]:=Byte(lLen shr 16);
    FData[aPos+1]:=Byte(lLen shr 8);
    FData[aPos+2]:=Byte(lLen);
  end;
end;


function TTLSWriter.Data: TBytes;

begin
  Result:=Copy(FData,0,FLen);
end;


{ TTLSByteQueue }

function TTLSByteQueue.GetCount: SizeInt;

begin
  Result:=FTail-FHead;
end;


procedure TTLSByteQueue.Append(aData: PByte; aCount: SizeInt);

var
  lCount, lCap: SizeInt;
  lNew: TBytes;

begin
  if aCount<=0 then
    Exit;
  lCount:=FTail-FHead;
  if FTail+aCount>Length(FData) then
    begin
    if FHead>0 then
      begin
      if lCount>0 then
        Move(FData[FHead],FData[0],lCount);
      FillChar(FData[lCount],FTail-lCount,0);
      FHead:=0;
      FTail:=lCount;
      end;
    if FTail+aCount>Length(FData) then
      begin
      lCap:=Length(FData)*2;
      if lCap<FTail+aCount then
        lCap:=FTail+aCount;
      lNew:=nil;
      SetLength(lNew,lCap);
      if FTail>0 then
        Move(FData[0],lNew[0],FTail);
      if Length(FData)>0 then
        FillChar(FData[0],Length(FData),0);
      FData:=lNew;
      end;
    end;
  Move(aData^,FData[FTail],aCount);
  Inc(FTail,aCount);
end;


procedure TTLSByteQueue.Append(const aData: TBytes);

begin
  Append(PByte(aData),Length(aData));
end;


function TTLSByteQueue.Peek: PByte;

begin
  if FTail>FHead then
    Result:=@FData[FHead]
  else
    Result:=nil;
end;


procedure TTLSByteQueue.Consume(aCount: SizeInt);

begin
  if aCount>FTail-FHead then
    aCount:=FTail-FHead;
  if aCount<=0 then
    Exit;
  FillChar(FData[FHead],aCount,0);
  Inc(FHead,aCount);
  if FHead=FTail then
    begin
    FHead:=0;
    FTail:=0;
    end;
end;


function TTLSByteQueue.Read(aBuffer: PByte; aCount: SizeInt): SizeInt;

begin
  Result:=FTail-FHead;
  if Result>aCount then
    Result:=aCount;
  if Result<=0 then
    Exit(0);
  Move(FData[FHead],aBuffer^,Result);
  Consume(Result);
end;


function TTLSByteQueue.TakeAll: TBytes;

begin
  Result:=Copy(FData,FHead,FTail-FHead);
  Consume(FTail-FHead);
end;


procedure TTLSByteQueue.Clear;

begin
  if Length(FData)>0 then
    FillChar(FData[0],Length(FData),0);
  FHead:=0;
  FTail:=0;
end;


destructor TTLSByteQueue.Destroy;

begin
  Clear;
  inherited Destroy;
end;


end.