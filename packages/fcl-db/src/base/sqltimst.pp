{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by the Free Pascal development team

    SQL time stamps, with and without a time zone offset, as records and in variants

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit SqlTimSt;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}
{$h+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses System.SysUtils, System.Variants;
{$ELSE FPC_DOTTEDUNITS}
uses SysUtils, Variants;
{$ENDIF FPC_DOTTEDUNITS}

type
  PSQLTimeStamp = ^TSQLTimeStamp;
  TSQLTimeStamp = record
    Year: Word;
    Month: Word;
    Day: Word;
    Hour: Word;
    Minute: Word;
    Second: Word;
    // Milliseconds
    Fractions: Cardinal;
  end;

  // Starts with the fields of a TSQLTimeStamp, which hold the time in the zone of the offset
  PSQLTimeStampOffset = ^TSQLTimeStampOffset;
  TSQLTimeStampOffset = record
    Year: Word;
    Month: Word;
    Day: Word;
    Hour: Word;
    Minute: Word;
    Second: Word;
    // Milliseconds
    Fractions: Cardinal;
    // The offset is west of UTC if one of these is negative; the sign of the other one does not matter
    TimeZoneHour: SmallInt;
    TimeZoneMinute: SmallInt;
  end;

const
  NullSQLTimeStamp: TSQLTimeStamp = (Year: 0; Month: 0; Day: 0; Hour: 0; Minute: 0; Second: 0; Fractions: 0);
  NullSQLTimeStampOffset: TSQLTimeStampOffset = (Year: 0; Month: 0; Day: 0; Hour: 0; Minute: 0; Second: 0; Fractions: 0;
    TimeZoneHour: 0; TimeZoneMinute: 0);

// Variants that hold a TSQLTimeStamp

procedure VarSQLTimeStampCreate(var aDest: Variant; const ASQLTimeStamp: TSQLTimeStamp); overload;
function VarSQLTimeStampCreate: Variant; overload;
function VarSQLTimeStampCreate(const AValue: string): Variant; overload;
function VarSQLTimeStampCreate(const AValue: string; const aFormatSettings: TFormatSettings): Variant; overload;
function VarSQLTimeStampCreate(const AValue: TDateTime): Variant; overload;
function VarSQLTimeStampCreate(const ASQLTimeStamp: TSQLTimeStamp): Variant; overload;
function VarSQLTimeStamp: TVarType;
function VarIsSQLTimeStamp(const aValue: Variant): Boolean; overload;
// Null and Unassigned give NullSQLTimeStamp
function VarToSQLTimeStamp(const aValue: Variant): TSQLTimeStamp;

// Variants that hold a TSQLTimeStampOffset

procedure VarSQLTimeStampOffsetCreate(var aDest: Variant; const ASQLTimeStampOffset: TSQLTimeStampOffset); overload;
function VarSQLTimeStampOffsetCreate: Variant; overload;
function VarSQLTimeStampOffsetCreate(const AValue: string): Variant; overload;
function VarSQLTimeStampOffsetCreate(const AValue: string; const aFormatSettings: TFormatSettings): Variant; overload;
function VarSQLTimeStampOffsetCreate(const AValue: TDateTime): Variant; overload;
function VarSQLTimeStampOffsetCreate(const ASQLTimeStampOffset: TSQLTimeStampOffset): Variant; overload;
function VarSQLTimeStampOffset: TVarType;
function VarIsSQLTimeStampOffset(const aValue: Variant): Boolean; overload;
// Null and Unassigned give NullSQLTimeStampOffset
function VarToSQLTimeStampOffset(const aValue: Variant): TSQLTimeStampOffset;

// Conversions of TSQLTimeStamp

// An empty format gives the date and the time in the default format
function SQLTimeStampToStr(const aFormat: string; DateTime: TSQLTimeStamp): string; overload;
function SQLTimeStampToStr(const aFormat: string; DateTime: TSQLTimeStamp; const aFormatSettings: TFormatSettings): string; overload;
function SQLDayOfWeek(const DateTime: TSQLTimeStamp): Integer;
function DateTimeToSQLTimeStamp(const DateTime: TDateTime): TSQLTimeStamp;
function SQLTimeStampToDateTime(const DateTime: TSQLTimeStamp): TDateTime;
// The text is a date, a time, or a date and a time. A number alone is an hour
function TryStrToSQLTimeStamp(const S: string; var TimeStamp: TSQLTimeStamp): Boolean; overload;
function TryStrToSQLTimeStamp(const S: string; var TimeStamp: TSQLTimeStamp; const aFormatSettings: TFormatSettings): Boolean; overload;
function StrToSQLTimeStamp(const S: string): TSQLTimeStamp; overload;
function StrToSQLTimeStamp(const S: string; const aFormatSettings: TFormatSettings): TSQLTimeStamp; overload;
function LocalToUTC(var Value: TSQLTimeStamp): TSQLTimeStamp;
function UTCToLocal(var Value: TSQLTimeStamp): TSQLTimeStamp;

// Conversions of TSQLTimeStampOffset

// The offset follows the text of SQLTimeStampToStr, as in ' +02:00'
function SQLTimeStampOffsetToStr(const aFormat: string; DateTime: TSQLTimeStampOffset): string; overload;
function SQLTimeStampOffsetToStr(const aFormat: string; DateTime: TSQLTimeStampOffset; const aFormatSettings: TFormatSettings): string; overload;
// Without an offset, DateTime is a local time and gets the offset of the local time zone on that day
function DateTimeToSQLTimeStampOffset(const DateTime: TDateTime): TSQLTimeStampOffset; overload;
function DateTimeToSQLTimeStampOffset(const DateTime: TDateTime; const TZOffsetHour: Integer; const TZOffsetMinute: Integer = 0): TSQLTimeStampOffset; overload;
// Gives the local time
function SQLTimeStampOffsetToDateTime(const DateTimeOffset: TSQLTimeStampOffset): TDateTime;
// The text must end in an offset of the form +hh:nn or -hh:nn
function TryStrToSQLTimeStampOffset(const S: string; var TimeStampOffset: TSQLTimeStampOffset): Boolean; overload;
function TryStrToSQLTimeStampOffset(const S: string; var TimeStampOffset: TSQLTimeStampOffset; const aFormatSettings: TFormatSettings): Boolean; overload;
function StrToSQLTimeStampOffset(const S: string): TSQLTimeStampOffset; overload;
function StrToSQLTimeStampOffset(const S: string; const aFormatSettings: TFormatSettings): TSQLTimeStampOffset; overload;
function OffsetToUTC(const Value: TSQLTimeStampOffset): TSQLTimeStamp;
function UTCToOffset(const Value: TSQLTimeStamp): TSQLTimeStampOffset;
function OffsetToLocal(const Value: TSQLTimeStampOffset): TSQLTimeStamp;
function LocalToOffset(const Value: TSQLTimeStamp): TSQLTimeStampOffset;

// These raise an EConvertError if the value is not valid. A time without a date and a null time stamp are valid

procedure CheckSqlTimeStamp(const ASQLTimeStamp: TSQLTimeStamp);
procedure CheckSqlTimeStampOffset(const ASQLTimeStampOffset: TSQLTimeStampOffset);

// These are not in Delphi. The result is below 0 if aLeft is earlier, and above 0 if it is later.
// Values with an offset are compared by their moment. A time without a date is on 1899-12-30, as in a TDateTime.
// A value that is not valid has some place in the order, and raises no error

function CompareSQLTimeStamp(const aLeft, aRight: TSQLTimeStamp): Integer;
function CompareSQLTimeStampOffset(const aLeft, aRight: TSQLTimeStampOffset): Integer;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.DateUtils;
{$ELSE FPC_DOTTEDUNITS}
uses DateUtils;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrInvalidSQLTimeStamp = 'Invalid SQL date/time values';
  SErrCouldNotParseTimeStamp = 'Could not parse SQL TimeStamp string';

type
  { TSQLTimeStampVariantType }

  // VPointer of a variant of this type or of its descendant points to a TSQLTimeStampOffset of its own.
  // In a variant without an offset, the time zone fields are 0
  TSQLTimeStampVariantType = class(TCustomVariantType)
  protected
    function FromDateTime(aValue: TDateTime): TSQLTimeStampOffset; virtual;
    function FromText(const aValue: string): TSQLTimeStampOffset; virtual;
    function ToDateTime(const aValue: TSQLTimeStampOffset): TDateTime; virtual;
    function ToText(const aValue: TSQLTimeStampOffset): string; virtual;
    procedure Store(var aDest: TVarData; const aValue: TSQLTimeStampOffset);
  public
    procedure Clear(var V: TVarData); override;
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
    procedure Cast(var Dest: TVarData; const Source: TVarData); override;
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const AVarType: TVarType); override;
    function CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean; override;
  end;

  { TSQLTimeStampOffsetVariantType }

  TSQLTimeStampOffsetVariantType = class(TSQLTimeStampVariantType)
  protected
    function FromDateTime(aValue: TDateTime): TSQLTimeStampOffset; override;
    function FromText(const aValue: string): TSQLTimeStampOffset; override;
    function ToDateTime(const aValue: TSQLTimeStampOffset): TDateTime; override;
    function ToText(const aValue: TSQLTimeStampOffset): string; override;
  end;

var
  SQLTimeStampType: TSQLTimeStampVariantType;
  SQLTimeStampOffsetType: TSQLTimeStampOffsetVariantType;

function WithoutOffset(const aValue: TSQLTimeStampOffset): TSQLTimeStamp;

begin
  Result:=PSQLTimeStamp(@aValue)^;
end;

function WithOffset(const aValue: TSQLTimeStamp; aHour, aMinute: Integer): TSQLTimeStampOffset;

begin
  PSQLTimeStamp(@Result)^:=aValue;
  Result.TimeZoneHour:=aHour;
  Result.TimeZoneMinute:=aMinute;
end;

// The offset in minutes, positive east of UTC
function OffsetInMinutes(const aValue: TSQLTimeStampOffset): Integer;

begin
  Result:=Abs(aValue.TimeZoneHour)*60+Abs(aValue.TimeZoneMinute);
  if (aValue.TimeZoneHour<0) or (aValue.TimeZoneMinute<0) then
    Result:=-Result;
end;

function HasDate(const aValue: TSQLTimeStamp): Boolean;

begin
  Result:=(aValue.Year<>0) or (aValue.Month<>0) or (aValue.Day<>0);
end;

// The time stamp in milliseconds, less an offset in minutes. Unlike a TDateTime, it also grows with the time of a day before 1899-12-30
function ToMSecs(const aValue: TSQLTimeStamp; aOffset: Integer): Int64;

var
  lDate: TDateTime;

begin
  lDate:=0;
  with aValue do
    begin
    if HasDate(aValue) and not TryEncodeDate(Year,Month,Day,lDate) then
      lDate:=-DateDelta;
    Result:=(Round(lDate)+DateDelta)*Int64(MinsPerDay)+Hour*MinsPerHour+Minute-aOffset;
    Result:=(Result*SecsPerMin+Second)*MSecsPerSec+Fractions;
    end;
end;

function AddMinutes(const aValue: TSQLTimeStamp; aMinutes: Integer): TSQLTimeStamp;

begin
  Result:=DateTimeToSQLTimeStamp(IncMinute(SQLTimeStampToDateTime(aValue),aMinutes));
end;

{ ---------------------------------------------------------------------
    TSQLTimeStamp
  ---------------------------------------------------------------------}

procedure CheckSqlTimeStamp(const ASQLTimeStamp: TSQLTimeStamp);

begin
  SQLTimeStampToDateTime(ASQLTimeStamp);
end;

function CompareSQLTimeStamp(const aLeft, aRight: TSQLTimeStamp): Integer;

begin
  Result:=CompareSQLTimeStampOffset(UTCToOffset(aLeft),UTCToOffset(aRight));
end;

function DateTimeToSQLTimeStamp(const DateTime: TDateTime): TSQLTimeStamp;

var
  lMSec: Word;

begin
  DecodeDate(DateTime,Result.Year,Result.Month,Result.Day);
  DecodeTime(DateTime,Result.Hour,Result.Minute,Result.Second,lMSec);
  Result.Fractions:=lMSec;
end;

function SQLTimeStampToDateTime(const DateTime: TSQLTimeStamp): TDateTime;

var
  lDate,lTime: TDateTime;

begin
  lDate:=0;
  with DateTime do
    // TryEncodeTime gives 1 and more for the leap second 23:59:60
    if (HasDate(DateTime) and not TryEncodeDate(Year,Month,Day,lDate)) or (Fractions>=MSecsPerSec) or
       not TryEncodeTime(Hour,Minute,Second,Fractions,lTime) or (lTime>=1) then
      raise EConvertError.Create(SErrInvalidSQLTimeStamp);
  Result:=ComposeDateTime(lDate,lTime);
end;

function SQLDayOfWeek(const DateTime: TSQLTimeStamp): Integer;

begin
  Result:=DayOfWeek(SQLTimeStampToDateTime(DateTime));
end;

function SQLTimeStampToStr(const aFormat: string; DateTime: TSQLTimeStamp): string;

begin
  Result:=SQLTimeStampToStr(aFormat,DateTime,DefaultFormatSettings);
end;

function SQLTimeStampToStr(const aFormat: string; DateTime: TSQLTimeStamp; const aFormatSettings: TFormatSettings): string;

begin
  Result:=FormatDateTime(aFormat,SQLTimeStampToDateTime(DateTime),aFormatSettings);
end;

function TryStrToSQLTimeStamp(const S: string; var TimeStamp: TSQLTimeStamp): Boolean;

begin
  Result:=TryStrToSQLTimeStamp(S,TimeStamp,DefaultFormatSettings);
end;

function TryStrToSQLTimeStamp(const S: string; var TimeStamp: TSQLTimeStamp; const aFormatSettings: TFormatSettings): Boolean;

var
  lDate,lTime: TDateTime;
  lText: string;
  lEnd: Integer;

begin
  TimeStamp:=NullSQLTimeStamp;
  lDate:=0;
  lTime:=0;
  lText:=Trim(S);
  Result:=lText<>'';
  lEnd:=Pos(' ',lText+' ')-1;
  // The separator of the date can also be in a time, as its own separator or in front of the milliseconds. So the first part is
  // a date only if it can be read as one. TryStrToDate also reads a number alone, and a date that ends in the separator
  if (Pos(aFormatSettings.DateSeparator,Copy(lText,1,lEnd))>0) and (lText[lEnd]<>aFormatSettings.DateSeparator) and
     TryStrToDate(Copy(lText,1,lEnd),lDate,aFormatSettings) then
    lText:=Trim(Copy(lText,lEnd+1,Length(lText)))
  else
    lDate:=0;
  // TryStrToTime gives 1 for the leap second 23:59:60
  if lText<>'' then
    Result:=TryStrToTime(lText,lTime,aFormatSettings) and (lTime<1);
  if Result then
    TimeStamp:=DateTimeToSQLTimeStamp(ComposeDateTime(lDate,lTime));
end;

function StrToSQLTimeStamp(const S: string): TSQLTimeStamp;

begin
  Result:=StrToSQLTimeStamp(S,DefaultFormatSettings);
end;

function StrToSQLTimeStamp(const S: string; const aFormatSettings: TFormatSettings): TSQLTimeStamp;

begin
  if not TryStrToSQLTimeStamp(S,Result,aFormatSettings) then
    raise EConvertError.Create(SErrCouldNotParseTimeStamp);
end;

function LocalToUTC(var Value: TSQLTimeStamp): TSQLTimeStamp;

begin
  Result:=AddMinutes(Value,GetLocalTimeOffset(SQLTimeStampToDateTime(Value),False));
end;

function UTCToLocal(var Value: TSQLTimeStamp): TSQLTimeStamp;

begin
  Result:=AddMinutes(Value,-GetLocalTimeOffset(SQLTimeStampToDateTime(Value),True));
end;

{ ---------------------------------------------------------------------
    TSQLTimeStampOffset
  ---------------------------------------------------------------------}

procedure CheckSqlTimeStampOffset(const ASQLTimeStampOffset: TSQLTimeStampOffset);

begin
  CheckSqlTimeStamp(WithoutOffset(ASQLTimeStampOffset));
  if (Abs(OffsetInMinutes(ASQLTimeStampOffset))>14*60) or (Abs(ASQLTimeStampOffset.TimeZoneMinute)>59) then
    raise EConvertError.Create(SErrInvalidSQLTimeStamp);
end;

function CompareSQLTimeStampOffset(const aLeft, aRight: TSQLTimeStampOffset): Integer;

var
  lLeft,lRight: Int64;

begin
  lLeft:=ToMSecs(WithoutOffset(aLeft),OffsetInMinutes(aLeft));
  lRight:=ToMSecs(WithoutOffset(aRight),OffsetInMinutes(aRight));
  Result:=Ord(lLeft>lRight)-Ord(lLeft<lRight);
end;

function SQLTimeStampOffsetToStr(const aFormat: string; DateTime: TSQLTimeStampOffset): string;

begin
  Result:=SQLTimeStampOffsetToStr(aFormat,DateTime,DefaultFormatSettings);
end;

function SQLTimeStampOffsetToStr(const aFormat: string; DateTime: TSQLTimeStampOffset; const aFormatSettings: TFormatSettings): string;

const
  Signs: array[Boolean] of string = (' +',' -');

begin
  Result:=SQLTimeStampToStr(aFormat,WithoutOffset(DateTime),aFormatSettings)+Signs[OffsetInMinutes(DateTime)<0]+
    Format('%.2d:%.2d',[Abs(DateTime.TimeZoneHour),Abs(DateTime.TimeZoneMinute)]);
end;

function DateTimeToSQLTimeStampOffset(const DateTime: TDateTime): TSQLTimeStampOffset;

begin
  Result:=LocalToOffset(DateTimeToSQLTimeStamp(DateTime));
end;

function DateTimeToSQLTimeStampOffset(const DateTime: TDateTime; const TZOffsetHour: Integer; const TZOffsetMinute: Integer): TSQLTimeStampOffset;

begin
  Result:=WithOffset(DateTimeToSQLTimeStamp(DateTime),TZOffsetHour,TZOffsetMinute);
end;

function SQLTimeStampOffsetToDateTime(const DateTimeOffset: TSQLTimeStampOffset): TDateTime;

begin
  Result:=SQLTimeStampToDateTime(OffsetToLocal(DateTimeOffset));
end;

function TryStrToSQLTimeStampOffset(const S: string; var TimeStampOffset: TSQLTimeStampOffset): Boolean;

begin
  Result:=TryStrToSQLTimeStampOffset(S,TimeStampOffset,DefaultFormatSettings);
end;

function TryStrToSQLTimeStampOffset(const S: string; var TimeStampOffset: TSQLTimeStampOffset; const aFormatSettings: TFormatSettings): Boolean;

var
  lSign,lHour,lMinute: Integer;
  lStamp: TSQLTimeStamp;
  lText: string;

  // The number of two digits at aIndex
  function GetNumber(aIndex: Integer; out aValue: Integer): Boolean;

  begin
    Result:=(lText[aIndex] in ['0'..'9']) and (lText[aIndex+1] in ['0'..'9']);
    if Result then
      aValue:=StrToInt(Copy(lText,aIndex,2));
  end;

begin
  TimeStampOffset:=NullSQLTimeStampOffset;
  lText:=Trim(S);
  lSign:=Length(lText)-5;
  Result:=(lSign>1) and (lText[lSign] in ['+','-']) and GetNumber(lSign+1,lHour) and (lText[lSign+3]=':') and
    GetNumber(lSign+4,lMinute) and (lMinute<60) and (lHour*60+lMinute<=14*60) and
    TryStrToSQLTimeStamp(Copy(lText,1,lSign-1),lStamp,aFormatSettings);
  if not Result then
    exit;
  if lText[lSign]='-' then
    if lHour<>0 then
      lHour:=-lHour
    else
      lMinute:=-lMinute;
  TimeStampOffset:=WithOffset(lStamp,lHour,lMinute);
end;

function StrToSQLTimeStampOffset(const S: string): TSQLTimeStampOffset;

begin
  Result:=StrToSQLTimeStampOffset(S,DefaultFormatSettings);
end;

function StrToSQLTimeStampOffset(const S: string; const aFormatSettings: TFormatSettings): TSQLTimeStampOffset;

begin
  if not TryStrToSQLTimeStampOffset(S,Result,aFormatSettings) then
    raise EConvertError.Create(SErrCouldNotParseTimeStamp);
end;

function OffsetToUTC(const Value: TSQLTimeStampOffset): TSQLTimeStamp;

begin
  Result:=AddMinutes(WithoutOffset(Value),-OffsetInMinutes(Value));
end;

function UTCToOffset(const Value: TSQLTimeStamp): TSQLTimeStampOffset;

begin
  Result:=WithOffset(Value,0,0);
end;

function OffsetToLocal(const Value: TSQLTimeStampOffset): TSQLTimeStamp;

var
  lUTC: TSQLTimeStamp;

begin
  lUTC:=OffsetToUTC(Value);
  Result:=UTCToLocal(lUTC);
end;

function LocalToOffset(const Value: TSQLTimeStamp): TSQLTimeStampOffset;

var
  lOffset: Integer;

begin
  lOffset:=-GetLocalTimeOffset(SQLTimeStampToDateTime(Value),False);
  Result:=WithOffset(Value,lOffset div 60,lOffset mod 60);
end;

{ ---------------------------------------------------------------------
    TSQLTimeStampVariantType
  ---------------------------------------------------------------------}

function TSQLTimeStampVariantType.FromDateTime(aValue: TDateTime): TSQLTimeStampOffset;

begin
  Result:=UTCToOffset(DateTimeToSQLTimeStamp(aValue));
end;

function TSQLTimeStampVariantType.FromText(const aValue: string): TSQLTimeStampOffset;

begin
  Result:=UTCToOffset(StrToSQLTimeStamp(aValue));
end;

function TSQLTimeStampVariantType.ToDateTime(const aValue: TSQLTimeStampOffset): TDateTime;

begin
  Result:=SQLTimeStampToDateTime(WithoutOffset(aValue));
end;

function TSQLTimeStampVariantType.ToText(const aValue: TSQLTimeStampOffset): string;

begin
  Result:=SQLTimeStampToStr('',WithoutOffset(aValue));
end;

procedure TSQLTimeStampVariantType.Store(var aDest: TVarData; const aValue: TSQLTimeStampOffset);

var
  lValue: TSQLTimeStampOffset;
  lStored: PSQLTimeStampOffset;

begin
  // aValue may be in aDest, so it is copied before aDest is cleared
  lValue:=aValue;
  VarDataClear(aDest);
  New(lStored);
  lStored^:=lValue;
  aDest.vType:=VarType;
  aDest.vPointer:=lStored;
end;

procedure TSQLTimeStampVariantType.Clear(var V: TVarData);

begin
  V.vType:=varEmpty;
  Dispose(PSQLTimeStampOffset(V.vPointer));
  V.vPointer:=nil;
end;

procedure TSQLTimeStampVariantType.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);

begin
  Store(Dest,PSQLTimeStampOffset(Source.vPointer)^);
end;

procedure TSQLTimeStampVariantType.Cast(var Dest: TVarData; const Source: TVarData);

begin
  case Source.vType and varTypeMask of
    varDate,varDouble:
      Store(Dest,FromDateTime(VarToDateTime(Variant(Source))));
    varOleStr,varString,varUString:
      Store(Dest,FromText(VarToStr(Variant(Source))));
  else
    RaiseCastError;
  end;
end;

procedure TSQLTimeStampVariantType.CastTo(var Dest: TVarData; const Source: TVarData; const AVarType: TVarType);

var
  lValue: TSQLTimeStampOffset;
  lResult: Variant;

begin
  lValue:=PSQLTimeStampOffset(Source.vPointer)^;
  if AVarType=VarSQLTimeStamp then
    SQLTimeStampType.Store(Dest,SQLTimeStampType.FromDateTime(ToDateTime(lValue)))
  else if AVarType=VarSQLTimeStampOffset then
    SQLTimeStampOffsetType.Store(Dest,SQLTimeStampOffsetType.FromDateTime(ToDateTime(lValue)))
  else
    begin
    case AVarType of
      varOleStr,varString,varUString:
        lResult:=ToText(lValue);
    else
      lResult:=VarFromDateTime(ToDateTime(lValue));
    end;
    VarDataCastTo(Dest,TVarData(lResult),AVarType);
    end;
end;

function TSQLTimeStampVariantType.CompareOp(const Left, Right: TVarData; const Operation: TVarOp): Boolean;

var
  lOrder: Integer;

begin
  lOrder:=CompareSQLTimeStampOffset(PSQLTimeStampOffset(Left.vPointer)^,PSQLTimeStampOffset(Right.vPointer)^);
  case Operation of
    opCmpEq: Result:=lOrder=0;
    opCmpNe: Result:=lOrder<>0;
    opCmpLt: Result:=lOrder<0;
    opCmpLe: Result:=lOrder<=0;
    opCmpGt: Result:=lOrder>0;
    opCmpGe: Result:=lOrder>=0;
  else
    Result:=False;
    RaiseInvalidOp;
  end;
end;

{ ---------------------------------------------------------------------
    TSQLTimeStampOffsetVariantType
  ---------------------------------------------------------------------}

function TSQLTimeStampOffsetVariantType.FromDateTime(aValue: TDateTime): TSQLTimeStampOffset;

begin
  Result:=DateTimeToSQLTimeStampOffset(aValue);
end;

function TSQLTimeStampOffsetVariantType.FromText(const aValue: string): TSQLTimeStampOffset;

begin
  Result:=StrToSQLTimeStampOffset(aValue);
end;

function TSQLTimeStampOffsetVariantType.ToDateTime(const aValue: TSQLTimeStampOffset): TDateTime;

begin
  Result:=SQLTimeStampOffsetToDateTime(aValue);
end;

function TSQLTimeStampOffsetVariantType.ToText(const aValue: TSQLTimeStampOffset): string;

begin
  Result:=SQLTimeStampOffsetToStr('',aValue);
end;

{ ---------------------------------------------------------------------
    Variant routines
  ---------------------------------------------------------------------}

procedure VarSQLTimeStampCreate(var aDest: Variant; const ASQLTimeStamp: TSQLTimeStamp);

begin
  SQLTimeStampType.Store(TVarData(aDest),UTCToOffset(ASQLTimeStamp));
end;

function VarSQLTimeStampCreate: Variant;

begin
  Result:=VarSQLTimeStampCreate(NullSQLTimeStamp);
end;

function VarSQLTimeStampCreate(const AValue: string): Variant;

begin
  Result:=VarSQLTimeStampCreate(StrToSQLTimeStamp(AValue));
end;

function VarSQLTimeStampCreate(const AValue: string; const aFormatSettings: TFormatSettings): Variant;

begin
  Result:=VarSQLTimeStampCreate(StrToSQLTimeStamp(AValue,aFormatSettings));
end;

function VarSQLTimeStampCreate(const AValue: TDateTime): Variant;

begin
  Result:=VarSQLTimeStampCreate(DateTimeToSQLTimeStamp(AValue));
end;

function VarSQLTimeStampCreate(const ASQLTimeStamp: TSQLTimeStamp): Variant;

begin
  VarSQLTimeStampCreate(Result,ASQLTimeStamp);
end;

function VarSQLTimeStamp: TVarType;

begin
  Result:=SQLTimeStampType.VarType;
end;

function VarIsSQLTimeStamp(const aValue: Variant): Boolean;

begin
  Result:=VarType(aValue)=VarSQLTimeStamp;
end;

function VarToSQLTimeStamp(const aValue: Variant): TSQLTimeStamp;

var
  lValue: Variant;

begin
  if VarIsNull(aValue) or VarIsEmpty(aValue) then
    exit(NullSQLTimeStamp);
  lValue:=VarAsType(aValue,VarSQLTimeStamp);
  Result:=PSQLTimeStamp(TVarData(lValue).vPointer)^;
end;

procedure VarSQLTimeStampOffsetCreate(var aDest: Variant; const ASQLTimeStampOffset: TSQLTimeStampOffset);

begin
  SQLTimeStampOffsetType.Store(TVarData(aDest),ASQLTimeStampOffset);
end;

function VarSQLTimeStampOffsetCreate: Variant;

begin
  Result:=VarSQLTimeStampOffsetCreate(NullSQLTimeStampOffset);
end;

function VarSQLTimeStampOffsetCreate(const AValue: string): Variant;

begin
  Result:=VarSQLTimeStampOffsetCreate(StrToSQLTimeStampOffset(AValue));
end;

function VarSQLTimeStampOffsetCreate(const AValue: string; const aFormatSettings: TFormatSettings): Variant;

begin
  Result:=VarSQLTimeStampOffsetCreate(StrToSQLTimeStampOffset(AValue,aFormatSettings));
end;

function VarSQLTimeStampOffsetCreate(const AValue: TDateTime): Variant;

begin
  Result:=VarSQLTimeStampOffsetCreate(DateTimeToSQLTimeStampOffset(AValue));
end;

function VarSQLTimeStampOffsetCreate(const ASQLTimeStampOffset: TSQLTimeStampOffset): Variant;

begin
  VarSQLTimeStampOffsetCreate(Result,ASQLTimeStampOffset);
end;

function VarSQLTimeStampOffset: TVarType;

begin
  Result:=SQLTimeStampOffsetType.VarType;
end;

function VarIsSQLTimeStampOffset(const aValue: Variant): Boolean;

begin
  Result:=VarType(aValue)=VarSQLTimeStampOffset;
end;

function VarToSQLTimeStampOffset(const aValue: Variant): TSQLTimeStampOffset;

var
  lValue: Variant;

begin
  if VarIsNull(aValue) or VarIsEmpty(aValue) then
    exit(NullSQLTimeStampOffset);
  lValue:=VarAsType(aValue,VarSQLTimeStampOffset);
  Result:=PSQLTimeStampOffset(TVarData(lValue).vPointer)^;
end;

initialization
  SQLTimeStampType:=TSQLTimeStampVariantType.Create;
  SQLTimeStampOffsetType:=TSQLTimeStampOffsetVariantType.Create;
finalization
  FreeAndNil(SQLTimeStampOffsetType);
  FreeAndNil(SQLTimeStampType);
end.
