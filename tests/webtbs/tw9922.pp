{ sets of WideChar and set constructors with WideChar elements }
program tw9922;
{$mode objfpc}{$H+}
type
  TWideCharSet = set of WideChar;
const
  cs: TWideCharSet = ['a'..'c', #$4E2D, #$FFFF];
  N: WideChar = #0;
var
  s, t: TWideCharSet;
  w, w2, c: WideChar;
  a: AnsiChar;
  p: PWideChar;
  cnt: longint;
  errors: longint;

procedure check(b: boolean; nr: longint);
begin
  if not b then
    begin
      writeln('error ', nr);
      inc(errors);
    end;
end;

function count(const x: TWideCharSet): longint;
var
  e: WideChar;
begin
  result:=0;
  for e in x do
    inc(result);
end;

function isletter(ch: WideChar): boolean; noinline;
begin
  result:=ch in ['a'..'z','A'..'Z'];
end;

begin
  errors:=0;
  { issue 9922 }
  w:=#0;
  p:=@w;
  check(p^ in [N], 1);
  w:=#1;
  check(not(p^ in [N]), 2);

  check(SizeOf(TWideCharSet)=8192, 3);
  check('b' in cs, 4);
  check(WideChar($4E2D) in cs, 5);
  check(WideChar($FFFF) in cs, 6);
  check(not(WideChar($4E2E) in cs), 7);
  check(not('d' in cs), 8);
  check(count(cs)=5, 9);

  w:=WideChar($1234);
  w2:=WideChar($1240);
  s:=[w..w2];
  check(count(s)=13, 10);
  check(WideChar($1238) in s, 11);
  check(not(WideChar($1241) in s), 12);

  include(s, WideChar($ABCD));
  check(WideChar($ABCD) in s, 13);
  exclude(s, WideChar($1234));
  check(not(WideChar($1234) in s), 14);
  check(count(s)=13, 15);

  t:=s*cs;
  check(t=[], 16);
  t:=s+cs;
  check(count(t)=18, 17);
  t:=t-['a'];
  check(count(t)=17, 18);
  check(cs<=cs+s, 19);

  { mixed AnsiChar and WideChar elements }
  a:='x';
  c:=WideChar($263A);
  s:=[a, c, 'y'];
  check(('x' in s) and (c in s) and ('y' in s) and (count(s)=3), 20);
  s:=['y', c, a];
  check(('x' in s) and (c in s) and ('y' in s) and (count(s)=3), 21);

  { WideChar against constant char sets }
  check(isletter('q'), 22);
  check(isletter('Q'), 23);
  check(not isletter('1'), 24);
  check(not isletter(WideChar($161)), 25);
  check(not isletter(WideChar($171)), 26);
  check(not isletter(WideChar($4171)), 27);

  { WideChar variable against a variable element set }
  w:=WideChar($4E2D);
  check(w in [c, w], 28);
  check(not(WideChar($4E2E) in [c, w]), 29);

  { AnsiChar in set of WideChar }
  a:='b';
  check(a in cs, 30);
  a:='z';
  check(not(a in cs), 31);

  cnt:=0;
  for w in [WideChar($100), WideChar($200)..WideChar($202)] do
    inc(cnt);
  check(cnt=4, 32);

  if errors=0 then
    writeln('ok')
  else
    halt(1);
end.
