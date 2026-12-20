{ %OPT=-O2 }
{ tests the avr OpCp2Op peephole optimization }
program tw42197;

{$mode objfpc}
{$R-}
{$Q-}

type
  tf = function(a, b: byte): boolean;

{ sub sets C and V according to a-b, not according to the result compared with 0 }
function sub_s_gt(a, b: byte): boolean; noinline;
  var
    n: int8;
  begin
    n:=a-b;
    if n>0 then
      result:=true
    else
      result:=false;
  end;


function sub_s_le(a, b: byte): boolean; noinline;
  var
    n: int8;
  begin
    n:=a-b;
    if n<=0 then
      result:=true
    else
      result:=false;
  end;


function sub_s_lt(a, b: byte): boolean; noinline;
  var
    n: int8;
  begin
    n:=a-b;
    if n<0 then
      result:=true
    else
      result:=false;
  end;


function sub_s_ge(a, b: byte): boolean; noinline;
  var
    n: int8;
  begin
    n:=a-b;
    if n>=0 then
      result:=true
    else
      result:=false;
  end;


function sub_u_gt(a, b: byte): boolean; noinline;
  var
    n: uint8;
  begin
    n:=a-b;
    if n>0 then
      result:=true
    else
      result:=false;
  end;


function sub_eq(a, b: byte): boolean; noinline;
  var
    n: uint8;
  begin
    n:=a-b;
    if n=0 then
      result:=true
    else
      result:=false;
  end;


{ cp r1,reg after sub: the condition must not be inverted }
function sub_not(a, b: byte): boolean; noinline;
  var
    n: uint8;
  begin
    n:=a-b;
    if not(boolean(n)) then
      result:=true
    else
      result:=false;
  end;


{ sbc leaves Z unchanged if the result is zero }
function sbc_eq(a, b: byte): boolean; noinline;
  var
    w: word;
  begin
    w:=word(a)-word(b);
    if hi(w)=0 then
      result:=true
    else
      result:=false;
  end;


const
  funcs: array[0..7] of tf = (@sub_s_gt,@sub_s_le,@sub_s_lt,@sub_s_ge,@sub_u_gt,@sub_eq,@sub_not,@sbc_eq);
  { number of pairs (a,b) for which funcs[i] returns true }
  expected: array[0..7] of word = (32512,33024,32768,32768,65280,256,256,32896);

var
  i: longint;
  a, b: byte;
  cnt: longword;
begin
  { the original test case }
  if sub_s_gt(2,2) then
    halt(1);
  for i:=low(funcs) to high(funcs) do
    begin
      cnt:=0;
      for a:=0 to 255 do
        for b:=0 to 255 do
          if funcs[i](a,b) then
            inc(cnt);
      if cnt<>expected[i] then
        begin
          writeln('Error in test ',i,': ',cnt,' instead of ',expected[i]);
          halt(2+i);
        end;
    end;
  writeln('ok');
end.
