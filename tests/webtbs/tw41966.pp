{ %CPU=x86_64 }
{ %OPT=-CfX86-64-V2 }

{ the LLVM backend passed -mx86-64-v2 to clang for -CfX86-64-V2, which clang
  rejects }

program tw41966;

{$mode objfpc}{$inline off}

function divide(x: longint): longint;
begin
  result:=x div 7;
end;

begin
  if divide(-100)<>-14 then
    halt(1);
end.
