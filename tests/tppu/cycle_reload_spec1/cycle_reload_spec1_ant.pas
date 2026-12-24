unit cycle_reload_spec1_ant;

{$mode objfpc}

interface

type
  generic TAnt<T> = class
    function Id(x: T): T;
  end;

function Crawl(x: integer): integer;

implementation

uses cycle_reload_spec1_bird;

generic function TAnt<T>.Id(x: T): T;
begin
  Result:=x;
end;

function Crawl(x: integer): integer;
begin
  Result:=Fly(x);
end;

end.
