{ %NORUN }
{ %OPT=-vn }
{ %SCANMESSAGES=5027 }

{ mode delphiunicode: an inline variable can be the single statement of a branch or a loop body;
  nothing can read it, so it is reported as assigned but never used }
program tinlvar61;

{$mode delphiunicode}
{$modeswitch inlinevars}

uses
  SysUtils;

type
  TRec = record
    X: Integer;
  end;

function F: Integer;
begin
  Result := 1;
end;

procedure Test(aCond: Boolean; aRec: TRec);
var
  I: Integer;
  Arr: array[0..1] of Integer;
begin
  if aCond then var A := 1 else Writeln; { @msg=5027 }
  if aCond then Writeln else var B := 1; { @msg=5027 }
  if aCond then
    var C := 1 { @msg=5027 }
  else
    var D := 'abc'; { @msg=5027 }
  while aCond do var E := F; { @msg=5027 }
  for I := 0 to 1 do var G := I; { @msg=5027 }
  Arr[0] := 1;
  Arr[1] := 2;
  for I in Arr do var H := I; { @msg=5027 }
  with aRec do var J := X; { @msg=5027 }
  case aRec.X of
    0: var K := 1; { @msg=5027 }
  end;
  try
    Abort;
  except
    on Ex: Exception do var L := Ex.Message; { @msg=5027 }
  end;
  if aCond then var M: Integer := 1; { @msg=5027 }
end;

var
  R: TRec;

begin
  R.X := 0;
  Test(False, R);
end.
