{ A try..finally that is never reached is removed together with its finally
  part (was: internal error 200309201 on Win64). }
{$mode objfpc}

var
  g: longint;

procedure AfterExit;
begin
  exit;
  try
    inc(g);
  finally
    inc(g);
  end;
end;

procedure AfterExitNested;
begin
  exit;
  try
    inc(g);
    try
      inc(g);
    finally
      inc(g);
    end;
  finally
    inc(g);
  end;
end;

{ the first finally block has to stay }
procedure ReachedAndUnreached;
begin
  try
    inc(g);
  finally
    inc(g,10);
  end;
  exit;
  try
    inc(g,100);
  finally
    inc(g,1000);
  end;
end;

begin
  AfterExit;
  if g<>0 then
    halt(1);
  AfterExitNested;
  if g<>0 then
    halt(2);
  ReachedAndUnreached;
  if g<>11 then
    halt(3);
end.
