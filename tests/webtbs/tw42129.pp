{ %OPT=-O2 -OoREGVAR }

program tw42129;
{$mode objfpc}

function bswap16(a: Cardinal): Cardinal; inline;
begin
  result := Byte(a);
  result := (result shl 8) or (a shr 8);
end;

function bswap16_noinline(p: PWord): Cardinal; noinline;
var
  a: Cardinal;
begin
  a := p^;
  result := Byte(a);
  result := (result shl 8) or (a shr 8);
end;

var
  v, r: Cardinal;
  w: Word;
begin
  v := $0100;
  r := bswap16(PWord(@v)^);
  if r <> 1 then
    begin
      WriteLn('FAIL 1: got ', r, ', expected 1');
      Halt(1);
    end;

  w := $0100;
  r := bswap16_noinline(@w);
  if r <> 1 then
    begin
      WriteLn('FAIL 2: got ', r, ', expected 1');
      Halt(2);
    end;

  WriteLn('ok');
end.  