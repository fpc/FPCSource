{ %OPT=-Sew -vw -Oodfa}

{$mode objfpc}

procedure do_halt;noreturn;
  begin
    halt(0);
  end;

function f : longint;
  begin
    do_halt;
  end;

{ an exception that is raised by the last call of a noreturn routine }
procedure do_raise(a: longint);
  begin
    raise tobject.create;
  end;

procedure dont_return(a: longint);noreturn;
  var
    buf: array[0..7] of longint;
    i: longint;
  begin
    for i:=0 to 7 do
      buf[i]:=a+i;
    do_raise(buf[a]);
  end;

begin
  try
    dont_return(1);
  except
    f;
  end;
  halt(1);
end.

