{ %cpu=i386,x86_64 }

{ inline variables can be read and written by an asm block }
program tinlvar67;

{$mode objfpc}
{$modeswitch inlinevars}
{$asmmode intel}

function Test(a: longint): longint;
begin
  var x: longint := a+1;
  var y := a*2;
  begin
    var z: longint;
    asm
      mov eax, x
      add eax, y
      mov z, eax
    end ['eax'];
    Result:=z;
  end;
  asm
    inc dword ptr x
  end;
  Result:=Result*100+x;
end;

var
  r: longint;
begin
  r:=Test(5);
  if r<>1607 then
    begin
      writeln('expected 1607, but got ',r);
      halt(1);
    end;
end.
