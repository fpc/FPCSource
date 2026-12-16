{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    QPACK field section coding (RFC 9204) with the static table only; the dynamic table capacity is always 0.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit Http3.Qpack;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, FpWeb.UhpackImp, Http3.Consts;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, uhpackimp, Http3.Consts;
{$ENDIF FPC_DOTTEDUNITS}

type
  // One field line: a lowercase name and its value.
  TH3Field = record
    Name: RawByteString;
    Value: RawByteString;
  end;
  TH3Fields = array of TH3Field;

// Returns a field line.
function H3Field(const aName, aValue: RawByteString): TH3Field;

// Encodes aFields as a field section that refers to the static table only.
function QpackEncodeFieldSection(const aFields: TH3Fields): TBytes;

// Decodes a field section. Raises EHTTP3Error with QPACK_DECOMPRESSION_FAILED for malformed input or a
// reference to the dynamic table, and with H3_EXCESSIVE_LOAD when the section is larger than aMaxSize
// (each field counts its name and value length plus 32).
function QpackDecodeFieldSection(const aData: TBytes; aMaxSize: QWord): TH3Fields;

implementation

type
  TStaticEntry = record
    Name: RawByteString;
    Value: RawByteString;
  end;

const
  StaticTable: array[0..98] of TStaticEntry = (
    (Name: ':authority'; Value: ''),
    (Name: ':path'; Value: '/'),
    (Name: 'age'; Value: '0'),
    (Name: 'content-disposition'; Value: ''),
    (Name: 'content-length'; Value: '0'),
    (Name: 'cookie'; Value: ''),
    (Name: 'date'; Value: ''),
    (Name: 'etag'; Value: ''),
    (Name: 'if-modified-since'; Value: ''),
    (Name: 'if-none-match'; Value: ''),
    (Name: 'last-modified'; Value: ''),
    (Name: 'link'; Value: ''),
    (Name: 'location'; Value: ''),
    (Name: 'referer'; Value: ''),
    (Name: 'set-cookie'; Value: ''),
    (Name: ':method'; Value: 'CONNECT'),
    (Name: ':method'; Value: 'DELETE'),
    (Name: ':method'; Value: 'GET'),
    (Name: ':method'; Value: 'HEAD'),
    (Name: ':method'; Value: 'OPTIONS'),
    (Name: ':method'; Value: 'POST'),
    (Name: ':method'; Value: 'PUT'),
    (Name: ':scheme'; Value: 'http'),
    (Name: ':scheme'; Value: 'https'),
    (Name: ':status'; Value: '103'),
    (Name: ':status'; Value: '200'),
    (Name: ':status'; Value: '304'),
    (Name: ':status'; Value: '404'),
    (Name: ':status'; Value: '503'),
    (Name: 'accept'; Value: '*/*'),
    (Name: 'accept'; Value: 'application/dns-message'),
    (Name: 'accept-encoding'; Value: 'gzip, deflate, br'),
    (Name: 'accept-ranges'; Value: 'bytes'),
    (Name: 'access-control-allow-headers'; Value: 'cache-control'),
    (Name: 'access-control-allow-headers'; Value: 'content-type'),
    (Name: 'access-control-allow-origin'; Value: '*'),
    (Name: 'cache-control'; Value: 'max-age=0'),
    (Name: 'cache-control'; Value: 'max-age=2592000'),
    (Name: 'cache-control'; Value: 'max-age=604800'),
    (Name: 'cache-control'; Value: 'no-cache'),
    (Name: 'cache-control'; Value: 'no-store'),
    (Name: 'cache-control'; Value: 'public, max-age=31536000'),
    (Name: 'content-encoding'; Value: 'br'),
    (Name: 'content-encoding'; Value: 'gzip'),
    (Name: 'content-type'; Value: 'application/dns-message'),
    (Name: 'content-type'; Value: 'application/javascript'),
    (Name: 'content-type'; Value: 'application/json'),
    (Name: 'content-type'; Value: 'application/x-www-form-urlencoded'),
    (Name: 'content-type'; Value: 'image/gif'),
    (Name: 'content-type'; Value: 'image/jpeg'),
    (Name: 'content-type'; Value: 'image/png'),
    (Name: 'content-type'; Value: 'text/css'),
    (Name: 'content-type'; Value: 'text/html; charset=utf-8'),
    (Name: 'content-type'; Value: 'text/plain'),
    (Name: 'content-type'; Value: 'text/plain;charset=utf-8'),
    (Name: 'range'; Value: 'bytes=0-'),
    (Name: 'strict-transport-security'; Value: 'max-age=31536000'),
    (Name: 'strict-transport-security'; Value: 'max-age=31536000; includesubdomains'),
    (Name: 'strict-transport-security'; Value: 'max-age=31536000; includesubdomains; preload'),
    (Name: 'vary'; Value: 'accept-encoding'),
    (Name: 'vary'; Value: 'origin'),
    (Name: 'x-content-type-options'; Value: 'nosniff'),
    (Name: 'x-xss-protection'; Value: '1; mode=block'),
    (Name: ':status'; Value: '100'),
    (Name: ':status'; Value: '204'),
    (Name: ':status'; Value: '206'),
    (Name: ':status'; Value: '302'),
    (Name: ':status'; Value: '400'),
    (Name: ':status'; Value: '403'),
    (Name: ':status'; Value: '421'),
    (Name: ':status'; Value: '425'),
    (Name: ':status'; Value: '500'),
    (Name: 'accept-language'; Value: ''),
    (Name: 'access-control-allow-credentials'; Value: 'FALSE'),
    (Name: 'access-control-allow-credentials'; Value: 'TRUE'),
    (Name: 'access-control-allow-headers'; Value: '*'),
    (Name: 'access-control-allow-methods'; Value: 'get'),
    (Name: 'access-control-allow-methods'; Value: 'get, post, options'),
    (Name: 'access-control-allow-methods'; Value: 'options'),
    (Name: 'access-control-expose-headers'; Value: 'content-length'),
    (Name: 'access-control-request-headers'; Value: 'content-type'),
    (Name: 'access-control-request-method'; Value: 'get'),
    (Name: 'access-control-request-method'; Value: 'post'),
    (Name: 'alt-svc'; Value: 'clear'),
    (Name: 'authorization'; Value: ''),
    (Name: 'content-security-policy'; Value: 'script-src ''none''; object-src ''none''; base-uri ''none'''),
    (Name: 'early-data'; Value: '1'),
    (Name: 'expect-ct'; Value: ''),
    (Name: 'forwarded'; Value: ''),
    (Name: 'if-range'; Value: ''),
    (Name: 'origin'; Value: ''),
    (Name: 'purpose'; Value: 'prefetch'),
    (Name: 'server'; Value: ''),
    (Name: 'timing-allow-origin'; Value: '*'),
    (Name: 'upgrade-insecure-requests'; Value: '1'),
    (Name: 'user-agent'; Value: ''),
    (Name: 'x-forwarded-for'; Value: ''),
    (Name: 'x-frame-options'; Value: 'deny'),
    (Name: 'x-frame-options'; Value: 'sameorigin')
  );

var
  GHuffman: THPackHuffman;

function H3Field(const aName, aValue: RawByteString): TH3Field;

begin
  Result.Name:=aName;
  Result.Value:=aValue;
end;


// Returns a QPACK_DECOMPRESSION_FAILED exception with aMessage.
function Fail(const aMessage: String): EHTTP3Error;

begin
  Result:=EHTTP3Error.CreateCode(QPACK_DECOMPRESSION_FAILED,aMessage);
end;


// Writes aValue as an integer with an aBits-bit prefix (RFC 7541 section 5.1); aFirst holds the other bits.
procedure WriteInteger(aStream: TStream; aFirst: Byte; aBits: Integer; aValue: QWord);

var
  lMax: QWord;

begin
  lMax:=(QWord(1) shl aBits)-1;
  if aValue<lMax then
    begin
    aStream.WriteByte(aFirst or aValue);
    Exit;
    end;
  aStream.WriteByte(aFirst or lMax);
  Dec(aValue,lMax);
  while aValue>=128 do
    begin
    aStream.WriteByte((aValue and $7F) or $80);
    aValue:=aValue shr 7;
    end;
  aStream.WriteByte(aValue);
end;


// Writes a string literal whose length has an aBits-bit prefix preceded by the Huffman flag aHuffmanBit.
procedure WriteString(aStream: TStream; aFirst, aHuffmanBit: Byte; aBits: Integer; const aValue: RawByteString);

var
  lLength: Integer;

begin
  if aValue<>'' then
    lLength:=GHuffman.Encoder.GetEncodedLength(aValue)
  else
    lLength:=0;
  if (lLength>0) and (lLength<Length(aValue)) then
    begin
    WriteInteger(aStream,aFirst or aHuffmanBit,aBits,lLength);
    GHuffman.Encoder.Encode(aStream,aValue);
    end
  else
    begin
    WriteInteger(aStream,aFirst,aBits,Length(aValue));
    if aValue<>'' then
      aStream.WriteBuffer(aValue[1],Length(aValue));
    end;
end;


// Finds aField in the static table: the index of an exact match, or of a name match with aNameOnly set; -1 if none.
function FindStatic(const aField: TH3Field; out aNameOnly: Boolean): Integer;

var
  I: Integer;

begin
  Result:=-1;
  aNameOnly:=False;
  for I:=Low(StaticTable) to High(StaticTable) do
    if StaticTable[I].Name=aField.Name then
      begin
      if StaticTable[I].Value=aField.Value then
        begin
        aNameOnly:=False;
        Exit(I);
        end;
      if Result<0 then
        begin
        Result:=I;
        aNameOnly:=True;
        end;
      end;
end;


function QpackEncodeFieldSection(const aFields: TH3Fields): TBytes;

var
  lStream: TBytesStream;
  lField: TH3Field;
  lIndex: Integer;
  lNameOnly: Boolean;

begin
  lStream:=TBytesStream.Create;
  try
    lStream.WriteByte(0);
    lStream.WriteByte(0);
    for lField in aFields do
      begin
      lIndex:=FindStatic(lField,lNameOnly);
      if lIndex<0 then
        begin
        WriteString(lStream,$20,$08,3,lField.Name);
        WriteString(lStream,$00,$80,7,lField.Value);
        end
      else if lNameOnly then
        begin
        WriteInteger(lStream,$50,4,lIndex);
        WriteString(lStream,$00,$80,7,lField.Value);
        end
      else
        WriteInteger(lStream,$C0,6,lIndex);
      end;
    Result:=Copy(lStream.Bytes,0,lStream.Size);
  finally
    lStream.Free;
  end;
end;


type
  // Reads the integers and strings of a field section.
  TSectionReader = record
    Data: TBytes;
    Position: Integer;
    function ReadByte: Byte;
    function PeekByte: Byte;
    function ReadInteger(aBits: Integer): QWord;
    function ReadString(aHuffmanBit: Byte; aBits: Integer): RawByteString;
  end;

function TSectionReader.PeekByte: Byte;

begin
  if Position>=Length(Data) then
    raise Fail('Truncated field section');
  Result:=Data[Position];
end;


function TSectionReader.ReadByte: Byte;

begin
  Result:=PeekByte;
  Inc(Position);
end;


function TSectionReader.ReadInteger(aBits: Integer): QWord;

var
  lMax: QWord;
  lByte: Byte;
  lShift: Integer;

begin
  lMax:=(QWord(1) shl aBits)-1;
  Result:=ReadByte and lMax;
  if Result<lMax then
    Exit;
  lShift:=0;
  repeat
    lByte:=ReadByte;
    if lShift>56 then
      raise Fail('Integer too large');
    Inc(Result,QWord(lByte and $7F) shl lShift);
    Inc(lShift,7);
  until lByte and $80=0;
end;


function TSectionReader.ReadString(aHuffmanBit: Byte; aBits: Integer): RawByteString;

var
  lHuffman: Boolean;
  lLength: QWord;

begin
  lHuffman:=(PeekByte and aHuffmanBit)<>0;
  lLength:=ReadInteger(aBits);
  if lLength>QWord(Length(Data)-Position) then
    raise Fail('Truncated string');
  Result:='';
  SetLength(Result,lLength);
  if lLength>0 then
    Move(Data[Position],Result[1],lLength);
  Inc(Position,lLength);
  if lHuffman then
    try
      Result:=GHuffman.Decoder.Decode(Result);
    except
      on THPACKException do
        raise Fail('Invalid Huffman code');
    end;
end;


function QpackDecodeFieldSection(const aData: TBytes; aMaxSize: QWord): TH3Fields;

var
  lReader: TSectionReader;
  lFirst: Byte;
  lIndex, lSize: QWord;
  lField: TH3Field;

begin
  Result:=nil;
  lReader.Data:=aData;
  lReader.Position:=0;
  if lReader.ReadInteger(8)<>0 then
    raise Fail('Dynamic table reference');
  lReader.ReadInteger(7);
  lSize:=0;
  while lReader.Position<Length(aData) do
    begin
    lFirst:=lReader.PeekByte;
    if lFirst and $80<>0 then
      begin
      if lFirst and $40=0 then
        raise Fail('Dynamic table reference');
      lIndex:=lReader.ReadInteger(6);
      if lIndex>High(StaticTable) then
        raise Fail('Invalid static index');
      lField:=H3Field(StaticTable[lIndex].Name,StaticTable[lIndex].Value);
      end
    else if lFirst and $40<>0 then
      begin
      if lFirst and $10=0 then
        raise Fail('Dynamic table reference');
      lIndex:=lReader.ReadInteger(4);
      if lIndex>High(StaticTable) then
        raise Fail('Invalid static index');
      lField.Name:=StaticTable[lIndex].Name;
      lField.Value:=lReader.ReadString($80,7);
      end
    else if lFirst and $20<>0 then
      begin
      lField.Name:=lReader.ReadString($08,3);
      lField.Value:=lReader.ReadString($80,7);
      end
    else
      raise Fail('Dynamic table reference');
    Inc(lSize,Length(lField.Name)+Length(lField.Value)+32);
    if lSize>aMaxSize then
      raise EHTTP3Error.CreateCode(H3_EXCESSIVE_LOAD,'Field section too large');
    Insert(lField,Result,Length(Result));
    end;
end;


initialization
  GHuffman:=THPackHuffman.Create;
finalization
  GHuffman.Free;
end.
