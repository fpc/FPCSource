{ %target=darwin,ios,iphonesim }
{ cwstring converts to and from the code page a program sets as
  DefaultSystemCodePage, as on the other Unix targets }
uses
  cwstring;

procedure check(ok : boolean; err : longint);
  begin
    if not ok then
      begin
        writeln('check ',err,' failed');
        halt(err);
      end;
  end;

var
  u : unicodestring;
  a : ansistring;
begin
  DefaultSystemCodePage:=1251;
  u:=widechar($042F);
  a:=ansistring(u);
  check(stringcodepage(a)=1251,1);
  check(length(a)=1,2);
  check(ord(a[1])=$DF,3);
  { and back: the byte is read in that code page }
  u:='';
  u:=unicodestring(a);
  check(length(u)=1,4);
  check(ord(u[1])=$042F,5);
  { another code page set later is followed too, reading first: $80 is
    the euro sign in code page 1252 ($88 in 1251) }
  DefaultSystemCodePage:=1252;
  a:='';
  setlength(a,1);
  a[1]:=#$80;
  setcodepage(rawbytestring(a),1252,false);
  u:=unicodestring(a);
  check(length(u)=1,6);
  check(ord(u[1])=$20AC,7);
  { and writing }
  a:=ansistring(u);
  check(stringcodepage(a)=1252,8);
  check(length(a)=1,9);
  check(ord(a[1])=$80,10);
  writeln('ok');
end.
