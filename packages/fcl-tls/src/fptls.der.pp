{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Minimal ASN.1 DER reader and writer for keys and X.509 certificates.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Der;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

const
  DerBoolean = $01;
  DerInteger = $02;
  DerBitString = $03;
  DerOctetString = $04;
  DerNull = $05;
  DerOID = $06;
  DerUTF8String = $0C;
  DerPrintableString = $13;
  DerIA5String = $16;
  DerUTCTime = $17;
  DerGeneralizedTime = $18;
  DerSequence = $30;
  DerSet = $31;
  // Context-specific constructed tag [n] is DerContext+n; primitive [n] is DerContextPrimitive+n.
  DerContext = $A0;
  DerContextPrimitive = $80;

  OIDRSAEncryption = '1.2.840.113549.1.1.1';
  OIDECPublicKey = '1.2.840.10045.2.1';
  OIDSecp256r1 = '1.2.840.10045.3.1.7';
  OIDSecp384r1 = '1.3.132.0.34';
  OIDECDSAWithSHA256 = '1.2.840.10045.4.3.2';
  OIDCommonName = '2.5.4.3';
  OIDCountryName = '2.5.4.6';
  OIDOrganizationName = '2.5.4.10';
  OIDKeyUsage = '2.5.29.15';
  OIDSubjectAltName = '2.5.29.17';
  OIDBasicConstraints = '2.5.29.19';
  OIDExtKeyUsage = '2.5.29.37';
  OIDServerAuth = '1.3.6.1.5.5.7.3.1';

type
  EDerError = class(Exception);

  // Reader over a sequence of DER elements; raises EDerError for malformed input.
  TDerReader = record
  private
    FBytes: TBytes;
    FData: PByte;
    FSize: Integer;
    FPos: Integer;
  public
    // Reader over aSize bytes at aData, which stays valid while the reader is used.
    procedure Init(aData: PByte; aSize: Integer); overload;
    // Reader over aData; the reader and readers obtained from it keep aData alive.
    procedure Init(const aData: TBytes); overload;
    // True when all elements are read.
    function AtEnd: Boolean;
    // Tag of the next element; EDerError at the end.
    function PeekTag: Byte;
    // Next element: its tag and a reader over its contents.
    function Next(out aTag: Byte): TDerReader;
    // Next element, which must have tag aTag.
    function Expect(aTag: Byte): TDerReader;
    // Complete encoding (tag, length and contents) of the next element.
    function NextElement: TBytes;
    // Next element when its tag is aTag; False and nothing read otherwise.
    function Optional(aTag: Byte; out aContent: TDerReader): Boolean;
    // All remaining bytes.
    function Bytes: TBytes;
    // Next element, which must be an OBJECT IDENTIFIER, in dotted form.
    function ReadOID: String;
    // Next element, which must be an INTEGER, as a small non-negative value; EDerError above 2^31-1.
    function ReadSmallInt: Integer;
    // Raises EDerError when elements are left.
    procedure ExpectEnd;
  end;

// Element with tag aTag and contents aContent.
function DerEncode(aTag: Byte; const aContent: TBytes): TBytes;
// SEQUENCE of the concatenated aParts.
function DerSeq(const aParts: array of TBytes): TBytes;
// Element with tag aTag and the concatenated aParts as contents.
function DerConstructed(aTag: Byte; const aParts: array of TBytes): TBytes;
// OBJECT IDENTIFIER for the dotted form aOID.
function DerEncodeOID(const aOID: String): TBytes;
// Dotted form of the OBJECT IDENTIFIER contents aContent.
function DerDecodeOID(const aContent: TBytes): String;
// INTEGER for the unsigned big-endian value aValue.
function DerUnsigned(const aValue: TBytes): TBytes;
// INTEGER for the small non-negative value aValue.
function DerSmallInt(aValue: Integer): TBytes;
// String element with tag aTag for the single-byte text aText.
function DerString(aTag: Byte; const aText: AnsiString): TBytes;
// UTCTime for years 1950 to 2049, GeneralizedTime otherwise, for the UTC time aTime.
function DerTime(aTime: TDateTime): TBytes;
// BIT STRING with no unused bits for aData.
function DerBits(const aData: TBytes): TBytes;
// aValue without leading zero bytes; one zero byte for zero.
function DerStripZeros(const aValue: TBytes): TBytes;

implementation

resourcestring
  SErrTruncated = 'Malformed DER: element of %d bytes, %d left';
  SErrLength = 'Malformed DER: unsupported length encoding';
  SErrUnexpectedTag = 'Malformed DER: tag $%.2x found, $%.2x expected';
  SErrTrailing = 'Malformed DER: %d unexpected trailing bytes';
  SErrEnd = 'Malformed DER: element expected';
  SErrOID = 'Invalid object identifier "%s"';
  SErrInteger = 'Malformed DER: integer out of range';


{ TDerReader }

procedure TDerReader.Init(aData: PByte; aSize: Integer);

begin
  FBytes:=nil;
  FData:=aData;
  FSize:=aSize;
  FPos:=0;
end;


procedure TDerReader.Init(const aData: TBytes);

begin
  Init(PByte(aData),Length(aData));
  FBytes:=aData;
end;


function TDerReader.AtEnd: Boolean;

begin
  Result:=FPos>=FSize;
end;


function TDerReader.PeekTag: Byte;

begin
  if AtEnd then
    raise EDerError.Create(SErrEnd);
  Result:=FData[FPos];
end;


function TDerReader.Next(out aTag: Byte): TDerReader;

var
  lLen, lCount, I: Integer;

begin
  if FSize-FPos<2 then
    raise EDerError.Create(SErrEnd);
  aTag:=FData[FPos];
  lLen:=FData[FPos+1];
  Inc(FPos,2);
  if lLen>=$80 then
    begin
    lCount:=lLen and $7F;
    if (lCount<1) or (lCount>3) or (FSize-FPos<lCount) then
      raise EDerError.Create(SErrLength);
    lLen:=0;
    for I:=0 to lCount-1 do
      lLen:=(lLen shl 8) or FData[FPos+I];
    Inc(FPos,lCount);
    end;
  if lLen>FSize-FPos then
    raise EDerError.CreateFmt(SErrTruncated,[lLen,FSize-FPos]);
  Result.Init(FData+FPos,lLen);
  Result.FBytes:=FBytes;
  Inc(FPos,lLen);
end;


function TDerReader.Expect(aTag: Byte): TDerReader;

var
  lTag: Byte;

begin
  Result:=Next(lTag);
  if lTag<>aTag then
    raise EDerError.CreateFmt(SErrUnexpectedTag,[lTag,aTag]);
end;


function TDerReader.NextElement: TBytes;

var
  lStart: Integer;
  lTag: Byte;

begin
  lStart:=FPos;
  Next(lTag);
  Result:=nil;
  SetLength(Result,FPos-lStart);
  Move(FData[lStart],Result[0],FPos-lStart);
end;


function TDerReader.Optional(aTag: Byte; out aContent: TDerReader): Boolean;

begin
  Result:=not AtEnd and (PeekTag=aTag);
  if Result then
    aContent:=Expect(aTag)
  else
    aContent.Init(nil,0);
end;


function TDerReader.Bytes: TBytes;

begin
  Result:=nil;
  SetLength(Result,FSize-FPos);
  if Length(Result)>0 then
    Move(FData[FPos],Result[0],Length(Result));
  FPos:=FSize;
end;


function TDerReader.ReadOID: String;

begin
  Result:=DerDecodeOID(Expect(DerOID).Bytes);
end;


function TDerReader.ReadSmallInt: Integer;

var
  lValue: TBytes;
  I: Integer;

begin
  lValue:=Expect(DerInteger).Bytes;
  if (Length(lValue)=0) or (Length(lValue)>4) or (lValue[0]>=$80) then
    raise EDerError.Create(SErrInteger);
  Result:=0;
  for I:=0 to Length(lValue)-1 do
    Result:=(Result shl 8) or lValue[I];
end;


procedure TDerReader.ExpectEnd;

begin
  if FPos<>FSize then
    raise EDerError.CreateFmt(SErrTrailing,[FSize-FPos]);
end;


// Element with tag aTag and contents of aLen bytes, allocated in full; aPos is set to the contents offset.
function DerAllocate(aTag: Byte; aLen: Integer; out aPos: Integer): TBytes;

begin
  if aLen<$80 then
    aPos:=2
  else if aLen<$100 then
    aPos:=3
  else if aLen<$10000 then
    aPos:=4
  else
    aPos:=5;
  Result:=nil;
  SetLength(Result,aPos+aLen);
  Result[0]:=aTag;
  case aPos of
    2: Result[1]:=Byte(aLen);
    3:
      begin
      Result[1]:=$81;
      Result[2]:=Byte(aLen);
      end;
    4:
      begin
      Result[1]:=$82;
      Result[2]:=Byte(aLen shr 8);
      Result[3]:=Byte(aLen);
      end;
  else
    Result[1]:=$83;
    Result[2]:=Byte(aLen shr 16);
    Result[3]:=Byte(aLen shr 8);
    Result[4]:=Byte(aLen);
  end;
end;


function DerEncode(aTag: Byte; const aContent: TBytes): TBytes;

var
  lPos: Integer;

begin
  Result:=DerAllocate(aTag,Length(aContent),lPos);
  if Length(aContent)>0 then
    Move(aContent[0],Result[lPos],Length(aContent));
end;


function DerConstructed(aTag: Byte; const aParts: array of TBytes): TBytes;

var
  lLen, lPos, I: Integer;

begin
  lLen:=0;
  for I:=0 to High(aParts) do
    Inc(lLen,Length(aParts[I]));
  Result:=DerAllocate(aTag,lLen,lPos);
  for I:=0 to High(aParts) do
    if Length(aParts[I])>0 then
      begin
      Move(aParts[I][0],Result[lPos],Length(aParts[I]));
      Inc(lPos,Length(aParts[I]));
      end;
end;


function DerSeq(const aParts: array of TBytes): TBytes;

begin
  Result:=DerConstructed(DerSequence,aParts);
end;


function DerEncodeOID(const aOID: String): TBytes;

var
  lArcs: TStringArray;
  lValues: array of QWord;
  lContent: TBytes;
  lValue: QWord;
  lByte: array[0..9] of Byte;
  I, lCount: Integer;

begin
  lArcs:=aOID.Split(['.']);
  if Length(lArcs)<2 then
    raise EDerError.CreateFmt(SErrOID,[aOID]);
  lValues:=nil;
  SetLength(lValues,Length(lArcs));
  for I:=0 to Length(lArcs)-1 do
    if not TryStrToQWord(lArcs[I],lValues[I]) or (lValues[I]>High(DWord)) then
      raise EDerError.CreateFmt(SErrOID,[aOID]);
  if (lValues[0]>2) or ((lValues[0]<2) and (lValues[1]>39)) then
    raise EDerError.CreateFmt(SErrOID,[aOID]);
  lContent:=nil;
  for I:=1 to Length(lValues)-1 do
    begin
    lValue:=lValues[I];
    if I=1 then
      lValue:=lValue+40*lValues[0];
    lCount:=0;
    repeat
      lByte[lCount]:=Byte(lValue and $7F);
      lValue:=lValue shr 7;
      Inc(lCount);
    until lValue=0;
    while lCount>0 do
      begin
      Dec(lCount);
      if lCount>0 then
        lContent:=Concat(lContent,[lByte[lCount] or $80])
      else
        lContent:=Concat(lContent,[lByte[lCount]]);
      end;
    end;
  Result:=DerEncode(DerOID,lContent);
end;


function DerDecodeOID(const aContent: TBytes): String;

var
  lValue: QWord;
  I: Integer;
  lFirst: Boolean;

begin
  Result:='';
  lValue:=0;
  lFirst:=True;
  for I:=0 to Length(aContent)-1 do
    begin
    if lValue>(High(QWord) shr 7) then
      raise EDerError.CreateFmt(SErrOID,['']);
    lValue:=(lValue shl 7) or (aContent[I] and $7F);
    if (aContent[I] and $80)=0 then
      begin
      if lFirst then
        begin
        if lValue<80 then
          Result:=IntToStr(lValue div 40)+'.'+IntToStr(lValue mod 40)
        else
          Result:='2.'+IntToStr(lValue-80);
        lFirst:=False;
        end
      else
        Result:=Result+'.'+IntToStr(lValue);
      lValue:=0;
      end;
    end;
  if (Result='') or ((Length(aContent)>0) and ((aContent[Length(aContent)-1] and $80)<>0)) then
    raise EDerError.CreateFmt(SErrOID,['']);
end;


function DerStripZeros(const aValue: TBytes): TBytes;

var
  lStart: Integer;

begin
  lStart:=0;
  while (lStart<Length(aValue)-1) and (aValue[lStart]=0) do
    Inc(lStart);
  Result:=Copy(aValue,lStart,Length(aValue)-lStart);
  if Length(Result)=0 then
    Result:=[0];
end;


function DerUnsigned(const aValue: TBytes): TBytes;

var
  lValue: TBytes;

begin
  lValue:=DerStripZeros(aValue);
  if lValue[0]>=$80 then
    lValue:=Concat([0],lValue);
  Result:=DerEncode(DerInteger,lValue);
end;


function DerSmallInt(aValue: Integer): TBytes;

begin
  Result:=DerUnsigned([Byte(aValue shr 24),Byte(aValue shr 16),Byte(aValue shr 8),Byte(aValue)]);
end;


function DerString(aTag: Byte; const aText: AnsiString): TBytes;

var
  lContent: TBytes;

begin
  lContent:=nil;
  SetLength(lContent,Length(aText));
  if Length(aText)>0 then
    Move(aText[1],lContent[0],Length(aText));
  Result:=DerEncode(aTag,lContent);
end;


function DerTime(aTime: TDateTime): TBytes;

var
  lYear, lMonth, lDay, lHour, lMinute, lSecond, lMSec: Word;
  lText: AnsiString;

begin
  DecodeDate(aTime,lYear,lMonth,lDay);
  DecodeTime(aTime,lHour,lMinute,lSecond,lMSec);
  lText:=Format('%.2d%.2d%.2d%.2d%.2dZ',[lMonth,lDay,lHour,lMinute,lSecond]);
  if (lYear>=1950) and (lYear<2050) then
    Result:=DerString(DerUTCTime,Format('%.2d',[lYear mod 100])+lText)
  else
    Result:=DerString(DerGeneralizedTime,Format('%.4d',[lYear])+lText);
end;


function DerBits(const aData: TBytes): TBytes;

begin
  Result:=DerEncode(DerBitString,Concat([0],aData));
end;


end.
