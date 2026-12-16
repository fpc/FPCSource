{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ a variant that holds a longint by reference converts the whole longint,
  and an array of longint converts to and from a variant array element by
  element, also where integer is a 16-bit type }
program tvarreflong;

{$mode objfpc}{$H+}

uses
  sysutils, variants, varutils, fmtbcd;

type
  TLongIntArray = array of longint;

var
  errors: longint = 0;

procedure check(const what, got, want: string);
begin
  if got = want then
    writeln('ok   ', what, ' = ', got)
  else
    begin
      writeln('FAIL ', what, ' = ', got, ', expected ', want);
      inc(errors);
    end;
end;

function outcome(const v: variant): string;
begin
  result := IntToStr(VarType(v)) + ' ' + VarToStr(v);
end;

procedure checkRef(value: longint);
var
  v, r: variant;
  l: longint;
  i: int64;
  q: qword;
  name: string;
begin
  name := 'longint ' + IntToStr(value) + ' by reference';
  TVarData(v).vType := varInteger or varByRef;
  TVarData(v).vPointer := @value;
  l := v;
  check('longint := ' + name, IntToStr(l), IntToStr(value));
  i := v;
  check('int64 := ' + name, IntToStr(i), IntToStr(value));
  q := v;
  check('qword := ' + name, IntToStr(q), IntToStr(qword(int64(value))));
  check('VarToStr(' + name + ')', VarToStr(v), IntToStr(value));
  check('VarToWideStr(' + name + ')', VarToWideStr(v), IntToStr(value));
  check('VarToUnicodeStr(' + name + ')', VarToUnicodeStr(v), IntToStr(value));
  check('VarAsType(' + name + ', unicodestring)', outcome(VarAsType(v, varUString)), IntToStr(varUString) + ' ' + IntToStr(value));
  check('VarAsType(' + name + ', boolean)', BoolToStr(VarAsType(v, varBoolean), true), BoolToStr(value <> 0, true));
  check('VarAsType(' + name + ', int64)', outcome(VarAsType(v, varInt64)), IntToStr(varInt64) + ' ' + IntToStr(value));
  if value >= 0 then
    check('VarAsType(' + name + ', longword)', outcome(VarAsType(v, varLongWord)), IntToStr(varLongWord) + ' ' + IntToStr(value));
{$ifndef FPUNONE}
  check('VarAsType(' + name + ', double)', outcome(VarAsType(v, varDouble)), IntToStr(varDouble) + ' ' + IntToStr(value));
  check('VarAsType(' + name + ', currency)', outcome(VarAsType(v, varCurrency)), IntToStr(varCurrency) + ' ' + IntToStr(value));
  check('VarToBcd(' + name + ')', BcdToStr(VarToBcd(v)), IntToStr(value));
  { a single holds these values exactly, and they are valid dates }
  if abs(value) < 16777216 then
    begin
      r := VarAsType(v, varSingle);
      check('VarAsType(' + name + ', single)', outcome(r), IntToStr(varSingle) + ' ' + IntToStr(value));
      r := VarAsType(v, varDate);
      check('VarAsType(' + name + ', date)', IntToStr(VarType(r)) + ' ' + FloatToStr(TVarData(r).vDate),
        IntToStr(varDate) + ' ' + IntToStr(value));
    end;
{$endif}
  r := -v;
  check('-(' + name + ')', outcome(r), IntToStr(varInteger) + ' ' + IntToStr(-value));
  r := not v;
  check('not (' + name + ')', outcome(r), IntToStr(varInteger) + ' ' + IntToStr(not value));
  TVarData(v).vType := varEmpty;
end;

{ the dump of a longint held by reference shows the whole longint }
procedure checkDump(value: longint);
var
  v: variant;
  f: text;
  line, shown: string;
begin
  TVarData(v).vType := varInteger or varByRef;
  TVarData(v).vPointer := @value;
  assign(f, 'tvarreflong.tmp');
  rewrite(f);
  DumpVariant(f, 'v', TVarData(v));
  close(f);
  TVarData(v).vType := varEmpty;
  shown := '';
  reset(f);
  while not eof(f) do
    begin
      readln(f, line);
      if pos('Value is: [', line) = 1 then
        shown := line;
    end;
  close(f);
  erase(f);
  check('DumpVariant of longint ' + IntToStr(value) + ' by reference', shown, 'Value is: [' + IntToStr(value) + ']');
end;

{ not of a value that is no integer type gives a longint where the result is one }
procedure checkNot(const v: variant; const name: string; want: int64; wantType: longint);
var
  r: variant;
begin
  r := not v;
  check('not (' + name + ')', outcome(r), IntToStr(wantType) + ' ' + IntToStr(want));
end;

procedure checkNotValue(value: int64; wantType: longint);
var
  text: ansistring;
  wide: widestring;
begin
  text := IntToStr(value);
  wide := text;
  checkNot(text, 'ansistring ' + text, not value, wantType);
  checkNot(wide, 'widestring ' + text, not value, wantType);
{$ifndef FPUNONE}
  checkNot(double(value), 'double ' + text, not value, wantType);
{$endif}
end;

{ an olevariant takes an int64 or a qword as a longint where the value is one }
procedure checkOle(const v: variant; const name: string; want: int64; wantType: longint);
var
  o: olevariant;
begin
  o := v;
  check('olevariant := ' + name, IntToStr(TVarData(o).vType) + ' ' + VarToStr(variant(TVarData(o))),
    IntToStr(wantType) + ' ' + IntToStr(want));
end;

var
  a, b: TLongIntArray;
  v: variant;
  idx: longint;
begin
  checkRef(65536);
  checkRef(-70000);
  checkRef(2147483647);
  checkRef(1);
  checkDump(65536);

  v := longint(65536);
  check('VarAsType(longint 65536, longword)', outcome(VarAsType(v, varLongWord)), IntToStr(varLongWord) + ' 65536');

  checkNotValue(65536, varInteger);
  checkNotValue(-70000, varInteger);
  checkNotValue(2147483647, varInteger);
  checkNotValue(-2147483648, varInteger);
  checkNotValue(1, varInteger);
  checkNotValue(2147483648, varInt64);
  checkNotValue(-2147483649, varInt64);

  checkOle(int64(65536), 'int64 65536', 65536, varInteger);
  checkOle(int64(-70000), 'int64 -70000', -70000, varInteger);
  checkOle(int64(2147483647), 'int64 2147483647', 2147483647, varInteger);
  checkOle(int64(-2147483648), 'int64 -2147483648', -2147483648, varInteger);
  checkOle(int64(2147483648), 'int64 2147483648', 2147483648, varInt64);
  checkOle(int64(-2147483649), 'int64 -2147483649', -2147483649, varInt64);
  checkOle(qword(65536), 'qword 65536', 65536, varInteger);
  checkOle(qword(2147483647), 'qword 2147483647', 2147483647, varInteger);
  checkOle(qword(2147483648), 'qword 2147483648', 2147483648, varInt64);

  a := TLongIntArray.Create(70000, -70000, 2147483647, -2147483648);
  v := a;
  check('variant array from array of longint, element type', IntToStr(VarType(v) and varTypeMask), IntToStr(varInteger));
  for idx := 0 to high(a) do
    check('variant array from array of longint, element ' + IntToStr(idx), IntToStr(longint(v[idx])), IntToStr(a[idx]));
  b := v;
  check('array of longint from variant array, length', IntToStr(length(b)), IntToStr(length(a)));
  for idx := 0 to high(a) do
    check('array of longint from variant array, element ' + IntToStr(idx), IntToStr(b[idx]), IntToStr(a[idx]));

  if errors <> 0 then
    begin
      writeln(errors, ' failure(s)');
      halt(1);
    end;
  writeln('ok');
end.
