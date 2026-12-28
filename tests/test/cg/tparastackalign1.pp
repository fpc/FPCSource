{ a value parameter on the stack that needs padding before it to meet its
  alignment must not share its last bytes with the stack parameter after it }
program tparastackalign1;

{$mode objfpc}

type
  {$push}{$A8}
  TExtDbl = record
    e: Extended;
    d: Double;
  end;

  TCExtQ = record
    c: CExtended;
    q: Int64;
  end;
  {$pop}

  TPackedArr = packed record
    a: array[0..1] of Extended;
  end;

  TBits = bitpacked record
    b: Boolean;
    e: Extended;
    q: Int64;
  end;

  TPair = record
    a, b: Int64;
  end;

  { padded before it like the first four, but its size is a multiple of its alignment }
  TExtDblWhole = record
    e: Extended;
    d: Double;
  end;

  {$push}{$packrecords c}
  { the offset of l is the alignment of an int64 }
  PAlign = ^TAlign;
  TAlign = record
    b: Byte;
    l: Int64;
  end;
  {$pop}

var
  failures: longint = 0;

procedure Check(ok: boolean; row: longint);
begin
  if not ok then
    begin
      writeln('row ', row, ' failed');
      inc(failures);
    end;
end;

procedure ExtDblThen(a, b, c, d, e, f, g: Int64; r: TExtDbl; h, i: Int64);
begin
  Check((r.e = 1) and (r.d = 2), 1);
  Check((h = 9) and (i = 10), 2);
end;

procedure CExtQThen(a, b, c, d, e, f, g: Int64; r: TCExtQ; h, i: Int64);
begin
  Check((r.c = 1) and (r.q = 2), 3);
  Check((h = 9) and (i = 10), 4);
end;

procedure PackedArrThen(a, b, c, d, e, f, g: Int64; r: TPackedArr; h, i: Int64);
begin
  Check((r.a[0] = 1) and (r.a[1] = 2), 5);
  Check((h = 9) and (i = 10), 6);
end;

procedure BitsThen(a, b, c, d, e, f, g: Int64; r: TBits; h, i: Int64);
begin
  Check(r.b and (r.e = 1) and (r.q = 2), 7);
  Check((h = 9) and (i = 10), 8);
end;

procedure PairThen(a, b, c, d, e, f, g: Int64; r: TPair; h, i: Int64);
begin
  Check((r.a = 1) and (r.b = 2), 9);
  Check((h = 9) and (i = 10), 10);
end;

procedure WholeThen(a, b, c, d, e, f, g: Int64; r: TExtDblWhole; h, i: Int64);
begin
  Check((r.e = 1) and (r.d = 2), 11);
  Check((h = 9) and (i = 10), 12);
end;

{ a local variable is aligned as in a C record (on i386 as the stack), also where
  a nested routine reaches it through a frame pointer }
function Aligned(p: Pointer): Boolean;
begin
  Result := PtrUInt(p) mod {$ifdef cpui386}4{$else}PtrUInt(@PAlign(nil)^.l){$endif} = 0;
end;

function Locals(a, b, c, d, e, f: LongInt): LongInt;
var
  s: Byte;
  l: Int64;
  i, j: LongInt;

  procedure Nested;
  var
    s2: Byte;
    l2: Int64;
  begin
    s2 := s;
    l2 := l;
    Check(Aligned(@l2), 14);
    l := l2 + s2;
  end;

begin
  i := b * c;
  j := d * e + f;
  s := 1;
  l := a;
  Check(Aligned(@l), 13);
  Nested;
  Result := i + j + l;
end;

var
  ed: TExtDbl;
  cq: TCExtQ;
  pa: TPackedArr;
  bi: TBits;
  pr: TPair;
  wh: TExtDblWhole;
begin
  ed.e := 1;
  ed.d := 2;
  cq.c := 1;
  cq.q := 2;
  pa.a[0] := 1;
  pa.a[1] := 2;
  bi.b := true;
  bi.e := 1;
  bi.q := 2;
  pr.a := 1;
  pr.b := 2;
  wh.e := 1;
  wh.d := 2;
  ExtDblThen(1, 2, 3, 4, 5, 6, 7, ed, 9, 10);
  CExtQThen(1, 2, 3, 4, 5, 6, 7, cq, 9, 10);
  PackedArrThen(1, 2, 3, 4, 5, 6, 7, pa, 9, 10);
  BitsThen(1, 2, 3, 4, 5, 6, 7, bi, 9, 10);
  PairThen(1, 2, 3, 4, 5, 6, 7, pr, 9, 10);
  WholeThen(1, 2, 3, 4, 5, 6, 7, wh, 9, 10);
  Check(Locals(1, 2, 3, 4, 5, 6) = 34, 15);
  writeln('sizes ', SizeOf(TExtDbl), ' ', SizeOf(TCExtQ), ' ', SizeOf(TPackedArr), ' ', SizeOf(TBits), ' ',
    SizeOf(TPair), ' ', SizeOf(TExtDblWhole));
  if failures <> 0 then
    halt(1);
  writeln('ok');
end.
