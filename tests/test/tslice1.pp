program Test;

{$Mode ObjFPC}{$H+}

type
  TIntArray = array of Integer;

function sumafter1(arr: Array of Integer): Integer;
var
  i: Integer;
begin
  Result:=0;
  for i in arr[1..High(arr)] do
    Result:=Result+i;
end;

{ the by-value parameter must get a copy of the whole slice }
function sumvalue(arr: Array of Integer): Integer;
var
  i: Integer;
begin
  Result:=0;
  for i:=0 to High(arr) do
    begin
      Result:=Result+arr[i];
      arr[i]:=0;
    end;
end;

function sumvalueafter1(arr: Array of Integer): Integer;
begin
  Result:=sumvalue(arr[1..High(arr)]);
end;

var
  sa: array[0..3] of Integer = (1,2,3,4);
  da: TIntArray;
begin
  if sumafter1([1,2,3,4]) <> 2+3+4 then
    Halt(1);
  if sumvalue(sa[1..3]) <> 2+3+4 then
    Halt(2);
  if sumvalueafter1([1,2,3,4]) <> 2+3+4 then
    Halt(3);
  if sumvalueafter1(sa) <> 2+3+4 then
    Halt(4);
  da:=[1,2,3,4];
  if sumvalue(da[0..2]) <> 1+2+3 then
    Halt(5);
  if sumvalue(da[2..2]) <> 3 then
    Halt(6);
  if (sa[0]<>1) or (sa[1]<>2) or (sa[2]<>3) or (sa[3]<>4) or
     (da[0]<>1) or (da[1]<>2) or (da[2]<>3) or (da[3]<>4) then
    Halt(7);
  WriteLn('ok');
end.
