{ %FAIL }
{ %CPU=aarch64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=6043 }
{ the unwind data describes a frame allocation with one code, which holds less than 256 MB }
program tbigframea64w1;

procedure p;
var
  l: array[0..256*1024*1024-1] of byte;
begin
  l[0]:=1;
end;

begin
  p;
end.
