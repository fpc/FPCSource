{ %RESULT=201 }
{ variable set elements are range checked against the element type of the
  context, also if it has the same size as the native integer (16 bit targets) }
program tset22;

type
  t1000 = set of 0..1000;

var
  s: t1000;
  i: longint;

function get: longint;
  begin
    get:=1001;
  end;

begin
{$R+}
  i:=get;
  s:=[i];
  writeln('no range check error');
end.
