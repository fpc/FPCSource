program tissurrogatepair2;

{$ifdef FPC}
  {$mode objfpc}
  {$H+}
  {$PACKENUM 1}
{$endif fpc}

{$ifndef FPC}
  {$APPTYPE CONSOLE}
{$endif}

uses
  SysUtils,
  unicodedata,character;

{$ifndef FPC}
  type UnicodeChar = WideChar;
{$endif}

const
  { test only a spare grid, else the test runs too long (testing all combinations means dist=1) }
  dist = 64;
  boundaries : array[0..15] of Word = (
    $0000, $0001, $D7FE, $D7FF,
    $D800, $D801, $DBFE, $DBFF,
    $DC00, $DC01, $DFFE, $DFFF,
    $E000, $E001, $FFFE, $FFFF
  );

procedure DoError(ACode : Integer; ACodePoint1, ACodePoint2 : Integer); overload;
begin
  WriteLn(
    'Error #',ACode,
    ' ; CodePoint1 = ',IntToHex(ACodePoint1,4),
    ' ; CodePoint2 = ',IntToHex(ACodePoint2,4)
  );
  Halt(Acode);
end;

var
  e, i , j: Integer;
  count : int64;
  s : UnicodeString;
begin
  s := 'azerty12345';
  e := 1;
  count:=0;
  for i := HIGH_SURROGATE_BEGIN to HIGH_SURROGATE_END do begin
    s[3] := UnicodeChar(i);
    for j := LOW_SURROGATE_BEGIN to LOW_SURROGATE_END do begin
      s[4] := UnicodeChar(j);
      if not TCharacter.IsSurrogatePair(s,3) then
        DoError(e,i,j);
      inc(count);
    end;
  end;

  Inc(e);
  for i := Low(Word) to High(Word) div dist do begin
    if (i*dist < HIGH_SURROGATE_BEGIN) or (i*dist > HIGH_SURROGATE_END) then begin
      s[5] := UnicodeChar(i*dist);
      for j := Low(Word) to High(Word) div dist do begin
        if (j*dist < LOW_SURROGATE_BEGIN) or (j*dist > LOW_SURROGATE_END) then begin
          s[6] := UnicodeChar(j*dist);
          if TCharacter.IsSurrogatePair(s,5) then
            DoError(e,i*dist,j*dist);
          inc(count);
        end;
      end;
    end;
  end;

  Inc(e);
  for i := Low(boundaries) to High(boundaries) do begin
    s[5] := UnicodeChar(boundaries[i]);
    for j := Low(boundaries) to High(boundaries) do begin
      s[6] := UnicodeChar(boundaries[j]);
      if TCharacter.IsSurrogatePair(s,5) <>
         ((boundaries[i] >= HIGH_SURROGATE_BEGIN) and (boundaries[i] <= HIGH_SURROGATE_END) and
          (boundaries[j] >= LOW_SURROGATE_BEGIN) and (boundaries[j] <= LOW_SURROGATE_END)) then
        DoError(e,boundaries[i],boundaries[j]);
      inc(count);
    end;
  end;

  WriteLn('ok, count=',count);
end.
