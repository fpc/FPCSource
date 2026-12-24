unit cycle_ppuwait_crc1_ant;

{$mode objfpc}

interface

function Get: integer;

implementation

uses cycle_ppuwait_crc1_cat;

var
  Ant: specialize TCat<integer>;

function Get: integer;
begin
  Result:=2;
end;

end.
