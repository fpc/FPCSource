{ %target=linux }
{ %skiptarget=$nosharedlib }
{ %norun }

{ library part of tlibauxv1b }
library tlibauxv1a;

{$mode objfpc}{$H+}

uses
  SysUtils;

function LibProcessID: longint; cdecl;

begin
  LibProcessID:=GetProcessID;
end;

exports
  LibProcessID;

end.
