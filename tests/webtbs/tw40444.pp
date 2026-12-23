{$mode iso}
program tw40444;
{
  Test eof, eoln, get and the buffer variable in ISO mode, also on text files whose
  last line has no line end.
}
var
  f: text;
  c: char;
  i: integer;
  n: integer;

procedure check(cond: boolean; code: integer);
begin
  if not cond then
    begin
      writeln('failed: ', code);
      halt(code);
    end;
end;

procedure makefile(s: integer);
begin
  rewrite(f);
  case s of
    1: write(f,'abc');
    2: write(f,'12');
    3: writeln(f,'ab');
    4: ;
    5: begin writeln(f,'l1'); write(f,'l2'); end;
    6: write(f,'ab',chr(13),chr(10),'c',chr(13),chr(10));
    { line ends next to the end of the text buffer }
    7: for i:=1 to 256 do write(f,'x');
    8: begin for i:=1 to 255 do write(f,'x'); writeln(f); write(f,'x'); end;
  end;
  close(f);
  reset(f);
end;

{ read file s by get, it must have the given number of components, including the line ends, and lines }
procedure checkget(s, components, lines, code: integer);
begin
  makefile(s);
  n:=0;
  i:=0;
  { do not loop endlessly if get does not advance }
  while not eof(f) and (n<1000) do
    begin
      if eoln(f) then
        begin
          check(f^=' ',code);
          i:=i+1;
        end
      else
        check(f^<>' ',code+1);
      get(f);
      n:=n+1;
    end;
  check(n=components,code+2);
  check(i=lines,code+3);
  close(f);
end;

begin
  assign(f,'tw40444.tmp');

  makefile(1);
  read(f,c); check(c='a',1);
  read(f,c); check(c='b',2);
  read(f,c); check(c='c',3);
  check(eoln(f),4);
  check(not eof(f),5);
  check(f^=' ',8);
  check(eoln(f),9);
  read(f,c); check(c=' ',6);
  check(eof(f),7);
  close(f);

  makefile(1);
  readln(f);
  check(eof(f),10);
  close(f);

  makefile(2);
  read(f,i); check(i=12,20);
  check(eoln(f),21);
  check(not eof(f),22);
  readln(f);
  check(eof(f),23);
  close(f);

  makefile(3);
  read(f,c); read(f,c); check(c='b',30);
  check(eoln(f),31);
  check(f^=' ',34);
  check(not eof(f),32);
  readln(f);
  check(eof(f),33);
  close(f);

  makefile(4);
  check(eof(f),40);
  close(f);

  makefile(5);
  n:=0;
  while not eof(f) do
    begin
      readln(f);
      n:=n+1;
    end;
  check(n=2,50);
  close(f);

  makefile(5);
  n:=0;
  while not eof(f) do
    begin
      while not eoln(f) do
        read(f,c);
      readln(f);
      n:=n+1;
    end;
  check(n=2,60);
  close(f);

  checkget(1,4,1,80);
  checkget(3,3,1,90);
  checkget(4,0,0,100);
  checkget(5,6,2,110);
  checkget(6,5,2,120);
  checkget(7,257,1,130);
  checkget(8,258,2,140);

  rewrite(f);
  write(f,'xy');
  reset(f);
  read(f,c); check(c='x',70);
  read(f,c); check(c='y',71);
  check(eoln(f),72);
  check(not eof(f),73);
  check(f^=' ',76);
  read(f,c); check(c=' ',74);
  check(eof(f),75);
  close(f);

  erase(f);
  writeln('ok');
end.
