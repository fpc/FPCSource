{ %opt=-O3 }

{ a constant may not be propagated into a loop if a routine that is called there,
  or a pointer, changes the variable }

{$mode objfpc}

var
  four : longint = 4;
  global : longint;
  flag : boolean;
  p : plongint;

procedure change;
  begin
    inc(global);
    flag:=true;
  end;

function globalvariable: longint;
  var
    i : longint;
  begin
    result:=0;
    global:=0;
    for i:=1 to four do
      begin
        result:=result*10+global;
        change;
      end;
  end;

function globalflag: longint;
  var
    i : longint;
  begin
    result:=0;
    flag:=false;
    for i:=1 to four do
      begin
        if not flag then
          inc(result);
        change;
      end;
  end;

function bypointer: longint;
  var
    i : longint;
  begin
    result:=0;
    global:=0;
    for i:=1 to four do
      begin
        result:=result*10+global;
        p^:=p^+1;
      end;
  end;

function localvariable: longint;
  var
    i, local : longint;

  procedure changelocal;
    begin
      inc(local);
    end;

  begin
    result:=0;
    local:=0;
    for i:=1 to four do
      begin
        result:=result*10+local;
        changelocal;
      end;
  end;

begin
  if globalvariable<>123 then
    halt(1);
  if globalflag<>1 then
    halt(2);
  if localvariable<>123 then
    halt(3);
  p:=@global;
  if bypointer<>123 then
    halt(4);
end.
