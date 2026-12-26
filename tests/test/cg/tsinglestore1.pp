{ A Double that is stored as a Single is rounded to the nearest one. }

program tsinglestore1;

{$mode objfpc}

type
  TRec = record
    S: Single;
  end;

var
  Failed: Boolean;
  Global: Single;
  Values: array[0..3] of Single;

procedure Check(const Name: ShortString; const S: Single; Expected: LongWord);
begin
  if PLongWord(@S)^ <> Expected then
    begin
      writeln(Name, ': ', HexStr(PLongWord(@S)^, 8), ', expected ', HexStr(Expected, 8));
      Failed := True;
    end;
end;

procedure Test(D: Double; I: LongInt; var V: Single; var R: TRec; Expected, Negative: LongWord);
var
  L: Single;
begin
  Global := D;
  Check('global', Global, Expected);
  L := D;
  Check('local', L, Expected);
  V := D;
  Check('var parameter', V, Expected);
  R.S := D;
  Check('field', R.S, Expected);
  Values[I and 3] := D;
  Check('element', Values[I and 3], Expected);
  Global := -D;
  Check('negative', Global, Negative);
end;

var
  V: Single;
  R: TRec;
begin
  Test(0.05, 1, V, R, $3D4CCCCD, $BD4CCCCD);
  Test(0.1, 2, V, R, $3DCCCCCD, $BDCCCCCD);
  Test(0.3, 3, V, R, $3E99999A, $BE99999A);
  Test(1.5, 0, V, R, $3FC00000, $BFC00000);
  { the next Single is 16777218 }
  Test(16777217.5, 0, V, R, $4B800001, $CB800001);
  if Failed then
    halt(1);
  writeln('ok');
end.
