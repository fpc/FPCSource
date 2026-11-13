{ %target=win32,win64 }
{ TParam.AsFMTBCD binds the parameter, as every other AsXxx setter does: a
  master dataset then leaves a value set that way in place }
program tdbparamfmtbcd1;

{$mode delphi}{$h+}

uses
  SysUtils, DB, FmtBCD;

procedure Check(aOk: Boolean; const aWhat: string);
begin
  if not aOk then begin
    Writeln('failed: ', aWhat);
    Halt(1);
  end;
end;

var
  lParams: TParams;
  lParam: TParam;
begin
  lParams := TParams.Create(nil);
  try
    lParam := lParams.CreateParam(ftUnknown, 'p', ptInput);
    Check(not lParam.Bound, 'a new parameter is not bound');
    lParam.AsFMTBCD := StrToBCD('1.5', DefaultFormatSettings);
    Check(lParam.Bound, 'AsFMTBCD binds');
    Check(lParam.DataType = ftFMTBcd, 'AsFMTBCD sets ftFMTBcd');
    Check(BCDToStr(lParam.AsFMTBCD, DefaultFormatSettings) = BCDToStr(StrToBCD('1.5', DefaultFormatSettings), DefaultFormatSettings), 'AsFMTBCD reads back');
    lParam.Bound := False;
    lParam.AsBCD := 2.5;
    Check(lParam.Bound, 'AsBCD binds');
  finally
    lParams.Free;
  end;
  Writeln('ok');
end.
