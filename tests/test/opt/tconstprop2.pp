{ %opt=-O3 }

{ a constant may not be propagated through a variable of an inlined routine if
  the address of the variable has been taken }

{$mode objfpc}

type
  tchars = array[0..3] of char;

var
  k : longint;

{ a parameter }
function param(v: longint): longint; inline;
  var
    p : plongint;
  begin
    p:=@v;
    v:=3;
    p[k]:=5;
    result:=v;
  end;

{ a local variable that is read again in a loop }
function loop: longint; inline;
  var
    p : plongint;
    i, v : longint;
  begin
    p:=@v;
    v:=3;
    result:=0;
    for i:=1 to 3 do
      begin
        result:=result+v;
        p[k]:=5;
      end;
  end;

{ the array must not be replaced by the constant, which cannot be written to }
function chars: char; inline;
  var
    v : tchars;
    p : pchar;
  begin
    v:='abcd';
    p:=v;
    p[k]:='x';
    result:=v[0];
  end;

var
  i : longint;
  c : char;
begin
  i:=param(1);
  if i<>5 then
    halt(1);
  i:=loop;
  if i<>13 then
    halt(2);
  c:=chars;
  if c<>'x' then
    halt(3);
end.
