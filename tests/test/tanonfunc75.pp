{ %OPT=-Ootailrec }

program tanonfunc75;

{$mode objfpc}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

{ tail recursion elimination must not be applied to a routine with a capturer:
  the capturer is allocated and populated with captured parameters once at
  entry, so looping back would leave captured parameters unchanged and reuse
  the same capturer across recursive invocations for captured locals }

type
  TProc = reference to procedure;

var
  Keep: TProc;
  Procs: array[1..5] of TProc;
  Total, N, Calls, LocalSum, idx: Integer;

function Pos1(i: Integer): Integer;
begin
  Result := i;
end;

procedure Rec(i, s: Integer);
var
  v: Integer;
begin
  inc(Calls);
  { do not hang if the optimization is wrong }
  if Calls > N + 10 then
    begin
      writeln('too many calls');
      halt(1);
    end;
  if i > N then
    begin
      Total := s;
      exit;
    end;
  v := Pos1(i);
  if v > 0 then
    Rec(i + 1, s + v)
  else
    Keep := procedure begin Rec(i + 1, s + v) end;
end;

procedure RecLocal(i: Integer);
var
  v: Integer;
begin
  if i > 5 then
    exit;
  v := i * 10;
  Procs[i] := procedure begin inc(LocalSum, v); end;
  RecLocal(i + 1);
end;

begin
  N := 10;
  Rec(1, 0);
  if Total <> 55 then
    begin
      writeln('wrong sum: ', Total);
      halt(2);
    end;

  RecLocal(1);
  for idx := 1 to 5 do
    Procs[idx]();
  if LocalSum <> 150 then
    begin
      writeln('wrong local sum: ', LocalSum);
      halt(3);
    end;

  writeln('ok');
end.
