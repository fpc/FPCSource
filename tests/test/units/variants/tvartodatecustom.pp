{ VarToDateTime asks a custom variant's own type for the date, and does not depend on
  what the installed variant manager makes of a cast or an assignment to a TDateTime. }
program tvartodatecustom;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants;

type
  { a day number that casts itself to a date, answers with an integer from 50000 on, and
    refuses when it is negative }
  TDayVariantType = class(TCustomVariantType)
    procedure Clear(var V: TVarData); override;
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

{ hooks of a variant manager that reads a text as a number when it is assigned to a
  TDateTime, and refuses every cast }
function NumberToDateTime(const V: Variant): TDateTime;
begin
  Result := Double(V);
end;

procedure RefuseCast(var Dest: Variant; const Source: Variant; aVarType: LongInt);
begin
  raise EVariantTypeCastError.Create('cast refused');
end;

var
  Manager, NewManager: TVariantManager;
  DayType: TDayVariantType;
  Errors: LongInt = 0;

procedure TDayVariantType.Clear(var V: TVarData);
begin
  V.vType := varEmpty;
end;

procedure TDayVariantType.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);
begin
  Dest.vType := Source.vType;
  Dest.vInteger := Source.vInteger;
end;

procedure TDayVariantType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);
begin
  if (aVarType <> varDate) or (Source.vInteger < 0) then
    RaiseCastError;
  if Source.vInteger >= 50000 then
  begin
    Dest.vType := varInteger;
    Dest.vInteger := Source.vInteger;
    exit;
  end;
  Dest.vType := varDate;
  Dest.vDate := Source.vInteger;
end;

procedure Check(const V: Variant; aExpected: TDateTime; const aName: string);
var
  d: TDateTime;
begin
  try
    d := VarToDateTime(V);
    if d <> aExpected then
    begin
      writeln(aName, ': ', d:0:4);
      Inc(Errors);
    end;
  except
    on E: Exception do
    begin
      writeln(aName, ' raised ', E.ClassName);
      Inc(Errors);
    end;
  end;
end;

procedure CheckRefused(const V: Variant; aClass: ExceptClass; const aName: string);
var
  d: TDateTime;
begin
  try
    d := VarToDateTime(V);
    writeln(aName, ': ', d:0:4);
    Inc(Errors);
  except
    on E: Exception do
      if E.ClassType <> aClass then
      begin
        writeln(aName, ' raised ', E.ClassName);
        Inc(Errors);
      end;
  end;
end;

var
  V, R: Variant;
  d: TDateTime;
begin
  DefaultFormatSettings.ShortDateFormat := 'yyyy/mm/dd';
  DefaultFormatSettings.DateSeparator := '/';
  DayType := TDayVariantType.Create;
  try
    TVarData(V).vType := DayType.VarType;
    TVarData(V).vInteger := 45000;
    d := V;
    if d <> 45000 then
      Inc(Errors);
    Check(V, 45000, 'a custom variant');
    TVarData(V).vInteger := 50001;
    Check(V, 50001, 'a custom variant that answers with an integer');
    TVarData(V).vInteger := -1;
    CheckRefused(V, EVariantTypeCastError, 'a custom variant that refuses');

    Check(45001.5, 45001.5, 'a floating point number');
    Check(-1.25, -1.25, 'a date before day 0');
    Check(45002, 45002, 'an integer');
    Check(VarFromDateTime(45002.5), 45002.5, 'a date');
    CheckRefused(VarFromDateTime(MaxDateTime + 1), EVariantError, 'a date out of range');
    R := 45003;
    TVarData(V).vType := varVariant or varByRef;
    TVarData(V).vPointer := @R;
    Check(V, 45003, 'a reference to a variant');
    TVarData(V).vType := varEmpty;
    Check(V, 0, 'an empty variant');
    Check(DateToStr(45004), 45004, 'a text');
    GetVariantManager(Manager);
    NewManager := Manager;
    NewManager.vartotdatetime := @NumberToDateTime;
    NewManager.varcast := @RefuseCast;
    SetVariantManager(NewManager);
    try
      Check(DateToStr(45004), 45004, 'a text, with another manager');
      Check(45001.5, 45001.5, 'a number, with another manager');
      TVarData(V).vType := DayType.VarType;
      TVarData(V).vInteger := 45000;
      Check(V, 45000, 'a custom variant, with another manager');
    finally
      SetVariantManager(Manager);
    end;

    NullStrictConvert := False;
    Check(Null, 0, 'Null');
    NullStrictConvert := True;
    CheckRefused(Null, EVariantTypeCastError, 'Null, strict');
  finally
    TVarData(V).vType := varEmpty;
    DayType.Free;
  end;
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.
