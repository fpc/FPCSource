{ %TIMEOUT=20 }

type
{$if defined(CPU8) or defined(CPU16)}
  tmoveint = integer;
{$else}
  tmoveint = longint;
{$endif}

const
  err: boolean = false;

var
  a, b: array[0..512] of byte;

procedure test_forward_move;
var
  i, j, k: tmoveint;
  l, hi: tmoveint;
begin
  for i := 0 to 512 do
    begin
      a[i] := byte(i);
      b[i] := 0;
    end;
  for i := 0 to 256 do
    for j := 0 to 31 do
      for k := 0 to 31 do
        begin
          move(a[j],b[k+4],i);
          { check whether we didn't write a byte too early }
          for l := 0 to k+3 do
            begin
              if b[l] <> 0 then
                begin
                  writeln('Forward test error 1');
                  err := true;
                  halt(1);
                end;
              b[l] := 0;
            end;
          { check whether the actual values were copied correctly }
          for l := k+4 to k+i+3 do
            begin
              if b[l] <> a[j+l-(k+4)] then
                begin
                  writeln('Forward test error 2');
                  err := true;
                  halt(1);
                end;
              b[l] := 0;
            end;
          { check whether we didn't write past the end (guard margin) }
          hi := k+i+35;
          if hi > 512 then
            hi := 512;
          for l := k+i+4 to hi do
            begin
              if b[l] <> 0 then
                begin
                  writeln('Forward test error 3');
                  err := true;
                  halt(1);
                end;
            end;
        end;
  { final sweep to catch any write outside the guard margin }
  for l := 0 to 512 do
    if b[l] <> 0 then
      begin
        writeln('Forward test error 3');
        err := true;
        halt(1);
      end;
end;


procedure test_backward_move;
var
  i, j, k: tmoveint;
  l, lo, hi: tmoveint;
begin
  for l := 0 to 255 do
    a[l] := l;
  for i := 0 to 128 do
    begin
      for j := 0 to 31 do
        for k := 0 to 31 do
          begin
            lo := 127-j-k-32;
            if lo < 0 then
              lo := 0;
            hi := 127-j-k+i+31;
            if hi > 255 then
              hi := 255;

            move(a[127-j],a[127-j-k],i);
            { check whether we didn't write a byte too early }
            for l := lo to 127-j-k-1 do
              begin
                if a[l] <> l then
                  begin
                    writeln('Backward test error 1');
                    err := true;
                    halt(1);
                  end;
              end;
            { check whether the actual values were copied correctly }
            for l := 127-j-k to 127-j-k+i-1 do
              begin
                if a[l] <> l+k then
                  begin
                    writeln('Backward test error 2');
                    err := true;
                    halt(1);
                 end;
                a[l] := l;
              end;
            { check whether we didn't write past the end }
            for l := 127-j-k+i to hi do
              begin
                if a[l] <> l then
                  begin
                    writeln('Backward test error 3');
                    err := true;
                    halt(1);
                  end;
              end;
          end;
    end;
  for l := 0 to 255 do
    if a[l] <> l then
      begin
        writeln('Backward test error 3');
        err := true;
        halt(1);
      end;
end;


begin
  test_forward_move;
  test_backward_move;
  if err then
    halt(1);
  writeln('ok');
end.
