{ %NORUN }
{ %CPU=aarch64 }
{ %TARGET=win64 }
{ the largest frame allocation the one unwind code can describe, 256 MB - 16, still compiles }
program tbigframea64w2;

procedure p;
var
  l: array[0..256*1024*1024-16-1] of byte;
begin
  l[0]:=1;
end;

begin
  p;
end.
