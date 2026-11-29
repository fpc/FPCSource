{ Val and StrToCurr into Currency are exact, also with the x87 at 53-bit precision }

program tw42108;

{$mode objfpc}{$H+}

uses
  SysUtils;

type
  TCase = record
    Text: string;
    Value: Int64;
  end;

const
  cCases: array[0..4] of TCase = (
    (Text: '900000000000000.1234'; Value: 9000000000000001234),
    (Text: '922337203685477.5807'; Value: 9223372036854775807),
    (Text: '-922337203685477.5808'; Value: -9223372036854775807-1),
    (Text: '900719925474.0993'; Value: 9007199254740993),
    (Text: '0.0001'; Value: 1)
  );
  cOverflow: array[0..2] of string = ('922337203685477.5808', '-922337203685477.5809', '1e400');

var
  gFailures: Integer;


// Reports a failed check
procedure Fail(const aMessage: string);

begin
  Writeln('FAIL ', aMessage);
  Inc(gFailures);
end;


// Checks Val and TryStrToCurr for every case; aLabel names the FPU setting
procedure CheckAll(const aLabel: string);

var
  lFormat: TFormatSettings;
  lValue: Currency;
  lCode: Integer;
  lIndex: Integer;
begin
  lFormat := DefaultFormatSettings;
  lFormat.DecimalSeparator := '.';
  lFormat.ThousandSeparator := ',';
  for lIndex := Low(cCases) to High(cCases) do
    with cCases[lIndex] do
      begin
      lValue := 0;
      Val(Text, lValue, lCode);
      if (lCode <> 0) or (PInt64(@lValue)^ <> Value) then
        Fail(Format('%s: Val(%s) gives %d, code %d, expected %d', [aLabel, Text, PInt64(@lValue)^, lCode, Value]));
      lValue := 0;
      if not TryStrToCurr(Text, lValue, lFormat) or (PInt64(@lValue)^ <> Value) then
        Fail(Format('%s: TryStrToCurr(%s) gives %d, expected %d', [aLabel, Text, PInt64(@lValue)^, Value]));
      end;
  for lIndex := Low(cOverflow) to High(cOverflow) do
    begin
    Val(cOverflow[lIndex], lValue, lCode);
    if lCode = 0 then
      Fail(Format('%s: Val(%s) overflow gives code 0', [aLabel, cOverflow[lIndex]]));
    end;
end;


{$if defined(cpui386) or (defined(cpux86_64) and not defined(win64))}
var
  lControlWord: Word;
{$endif}
begin
  CheckAll('default precision');
{$if defined(cpui386) or (defined(cpux86_64) and not defined(win64))}
  lControlWord := Get8087CW;
  Set8087CW((lControlWord and not $300) or $200);
  try
    CheckAll('53-bit precision');
  finally
    Set8087CW(lControlWord);
  end;
{$endif}
  if gFailures > 0 then
    begin
    Writeln(gFailures, ' check(s) failed');
    Halt(1);
    end;
  Writeln('ok');
end.
