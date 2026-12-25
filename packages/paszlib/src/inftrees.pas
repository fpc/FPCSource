{$IFNDEF FPC_DOTTEDUNITS}
unit inftrees;
{$ENDIF FPC_DOTTEDUNITS}

{ inftrees.h -- header to use inftrees.c
  inftrees.c -- generate Huffman trees for efficient decoding
  Copyright (C) 1995-1998 Mark Adler

  WARNING: this file should *not* be used by applications. It is
   part of the implementation of the compression library and is
   subject to change.

  Pascal translation
  Copyright (C) 1998 by Jacques Nomssi Nzali
  For conditions of distribution and use, see copyright notice in readme.txt
}

interface

{$I zconf.inc}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.ZLib.Zbase;
{$ELSE FPC_DOTTEDUNITS}
uses
  zbase;
{$ENDIF FPC_DOTTEDUNITS}


{ Maximum size of dynamic tree.  The maximum found in a long but non-
  exhaustive search was 1004 huft structures (850 for length/literals
  and 154 for distances, the latter actually the result of an
  exhaustive search).  The actual maximum is not known, but the
  value below is more than safe. }
const
  MANY = 1440;


{$ifdef ZLIB_DEBUG}
var
  inflate_hufts : cardinal;
{$endif}

function inflate_trees_bits(
  var c : array of cardinal;  { 19 code lengths }
  var bb : cardinal;          { bits tree desired/actual depth }
  var tb : pinflate_huft;  { bits tree result }
  var hp : array of Inflate_huft;      { space for trees }
  var z : z_stream         { for messages }
    ) : integer;

function inflate_trees_dynamic(
    nl : cardinal;                    { number of literal/length codes }
    nd : cardinal;                    { number of distance codes }
    var c : Array of cardinal;           { that many (total) code lengths }
    var bl : cardinal;               { literal desired/actual bit depth }
    var bd : cardinal;               { distance desired/actual bit depth }
var tl : pInflate_huft;           { literal/length tree result }
var td : pInflate_huft;           { distance tree result }
var hp : array of Inflate_huft;   { space for trees }
var z : z_stream                  { for messages }
     ) : integer;

function inflate_trees_fixed (
    var bl : cardinal;                { literal desired/actual bit depth }
    var bd : cardinal;                { distance desired/actual bit depth }
    var tl : pInflate_huft;       { literal/length tree result }
    var td : pInflate_huft;       { distance tree result }
    var z : z_stream              { not used }
     ) : integer;


implementation

const
 inflate_copyright = 'inflate 1.1.2 Copyright 1995-1998 Mark Adler';

{
  If you use the zlib library in a product, an acknowledgment is welcome
  in the documentation of your product. If for some reason you cannot
  include such an acknowledgment, I would appreciate that you keep this
  copyright string in the executable of your product.
}


const
{ Tables for deflate from PKZIP's appnote.txt. }
  cplens : Array [0..30] Of cardinal  { Copy lengths for literal codes 257..285 }
     = (3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31,
        35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258, 0, 0);
        { actually lengths - 2; also see note #13 above about 258 }

  invalid_code = 112;

  cplext : Array [0..30] Of cardinal  { Extra bits for literal codes 257..285 }
     = (0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2,
        3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0, invalid_code, invalid_code);

  cpdist : Array [0..29] Of cardinal { Copy offsets for distance codes 0..29 }
     = (1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193,
        257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145,
        8193, 12289, 16385, 24577);

  cpdext : Array [0..29] Of cardinal { Extra bits for distance codes }
     = (0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6,
        7, 7, 8, 8, 9, 9, 10, 10, 11, 11,
        12, 12, 13, 13);

{  Huffman code decoding is performed using a multi-level table lookup.
   The fastest way to decode is to simply build a lookup table whose
   size is determined by the longest code.  However, the time it takes
   to build this table can also be a factor if the data being decoded
   is not very long.  The most common codes are necessarily the
   shortest codes, so those codes dominate the decoding time, and hence
   the speed.  The idea is you can have a shorter table that decodes the
   shorter, more probable codes, and then point to subsidiary tables for
   the longer codes.  The time it costs to decode the longer codes is
   then traded against the time it takes to make longer tables.

   This results of this trade are in the variables lbits and dbits
   below.  lbits is the number of bits the first level table for literal/
   length codes can decode in one step, and dbits is the same thing for
   the distance codes.  Subsequent tables are also less than or equal to
   those sizes.  These values may be adjusted either when all of the
   codes are shorter than that, in which case the longest code length in
   bits is used, or when the shortest code is *longer* than the requested
   table size, in which case the length of the shortest code in bits is
   used.

   There are two different values for the two tables, since they code a
   different number of possibilities each.  The literal/length table
   codes 286 possible values, or in a flat code, a little over eight
   bits.  The distance table codes 30 possible values, or a little less
   than five bits, flat.  The optimum values for speed end up being
   about one bit more than those, so lbits is 8+1 and dbits is 5+1.
   The optimum values may differ though from machine to machine, and
   possibly even between compilers.  Your mileage may vary. }


{ If BMAX needs to be larger than 16, then h and x[] should be uLong. }
const
  BMAX = 15;         { maximum bit length of any code }

{$DEFINE USE_PTR}

function huft_build(
var b : array of cardinal;    { code lengths in bits (all assumed <= BMAX) }
    n : cardinal;              { number of codes (assumed <= N_MAX) }
    s : cardinal;              { number of simple-valued codes (0..s-1) }
const d : array of cardinal;  { list of base values for non-simple codes }
{ array of word }
const e : array of cardinal;  { list of extra bits for non-simple codes }
{ array of byte }
  t : ppInflate_huft;     { result: starting table }
var m : cardinal;             { maximum lookup bits, returns actual }
var hp : array of inflate_huft;  { space for trees }
var hn : cardinal;             { hufts used in space }
var v : array of cardinal     { working area: values in order of bit length }
   ) : integer;
{ Given a list of code lengths and a maximum table size, make a set of
  tables to decode that set of codes.  Return Z_OK on success, Z_BUF_ERROR
  if the given code set is incomplete (the tables are still built in this
  case), Z_DATA_ERROR if the input is invalid (an over-subscribed set of
  lengths), or Z_MEM_ERROR if not enough memory. }
Var
  a : cardinal;                     { counter for codes of length k }
  c : Array [0..BMAX] Of cardinal;  { bit length count table }
  f : cardinal;                     { i repeats in table every f entries }
  g : integer;                      { maximum code length }
  h : integer;                      { table level }
  i : cardinal;  {register}         { counter, current code }
  j : cardinal;  {register}         { counter }
  k : integer;   {register}         { number of bits in current code }
  l : integer;			{ bits per table (returned in m) }
  mask : cardinal;                  { (1 shl w) - 1, to avoid cc -O bug on HP }
  p : ^cardinal; {register}        { pointer into c[], b[], or v[] }
  q : pInflate_huft;            { points to current table }
  r : inflate_huft;             { table entry for structure assignment }
  u : Array [0..BMAX-1] Of pInflate_huft; { table stack }
  w : integer;   {register}         { bits before this table = (l*h) }
  x : Array [0..BMAX] Of cardinal;  { bit offsets, then code stack }
  {$IFDEF USE_PTR}
  xp : Pcardinal;                  { pointer into x }
  {$ELSE}
  xp : cardinal;
  {$ENDIF}
  y : integer;                      { number of dummy codes added }
  z : cardinal;                     { number of entries in current table }
Begin
  { Generate counts for each bit length }
  FillChar(c,SizeOf(c),0) ;     { clear c[] }

  for i := 0 to n-1 do
    Inc (c[b[i]]);              { assume all entries <= BMAX }

  If (c[0] = n) Then            { null input--all zero length codes }
  Begin
    t^ := pInflate_huft(NIL);
    m := 0 ;
    huft_build := Z_OK ;
    Exit;
  End ;

  { Find minimum and maximum length, bound [m] by those }
  l := m;
  for j:=1 To BMAX do
    if (c[j] <> 0) then
      break;
  k := j ;                      { minimum code length }
  if (cardinal(l) < j) then
    l := j;
  for i := BMAX downto 1 do
    if (c[i] <> 0) then
      break ;
  g := i ;                      { maximum code length }
  if (cardinal(l) > i) then
     l := i;
  m := l;

  { Adjust last length count to fill out codes, if needed }
  y := 1 shl j ;
  while (j < i) do
  begin
    Dec(y, c[j]) ;
    if (y < 0) then
    begin
      huft_build := Z_DATA_ERROR;   { bad input: more codes than bits }
      exit;
    end ;
    Inc(j) ;
    y := y shl 1
  end;
  Dec (y, c[i]) ;
  if (y < 0) then
  begin
    huft_build := Z_DATA_ERROR;     { bad input: more codes than bits }
    exit;
  end;
  Inc(c[i], y);

  { Generate starting offsets into the value table FOR each length }
  {$IFDEF USE_PTR}
  x[1] := 0;
  j := 0;

  p := @c[1];
  xp := @x[2];

  dec(i);               { note that i = g from above }
  WHILE (i > 0) DO
  BEGIN
    inc(j, p^);
    xp^ := j;
    inc(p);
    inc(xp);
    dec(i);
  END;
  {$ELSE}
  x[1] := 0;
  j := 0 ;
  for i := 1 to g do
  begin
    x[i] := j;
    Inc(j, c[i]);
  end;
  {$ENDIF}

  { Make a table of values in order of bit lengths }
  for i := 0 to n-1 do
  begin
    j := b[i];
    if (j <> 0) then
    begin
      v[ x[j] ] := i;
      Inc(x[j]);
    end;
  end;
  n := x[g];                     { set n to length of v }

  { Generate the Huffman codes and for each, make the table entries }
  i := 0 ;
  x[0] := 0 ;                   { first Huffman code is zero }
  p := @v[0] ;                { grab values in bit order }
  h := -1 ;                     { no tables yet--level -1 }
  w := -l ;                     { bits decoded = (l*h) }

  u[0] := pInflate_huft(NIL);   { just to keep compilers happy }
  q := pInflate_huft(NIL);      { ditto }
  z := 0 ;                      { ditto }

  { go through the bit lengths (k already is bits in shortest code) }
  while (k <= g) Do
  begin
    a := c[k] ;
    while (a<>0) Do
    begin
      Dec (a) ;
      { here i is the Huffman code of length k bits for value p^ }
      { make tables up to required level }
      while (k > w + l) do
      begin

        Inc (h) ;
        Inc (w, l);              { add bits already decoded }
                                 { previous table always l bits }
        { compute minimum size table less than or equal to l bits }

        { table size upper limit }
        z := g - w;
        If (z > cardinal(l)) Then
          z := l;

        { try a k-w bit table }
        j := k - w;
        f := 1 shl j;
        if (f > a+1) Then        { too few codes for k-w bit table }
        begin
          Dec(f, a+1);           { deduct codes from patterns left }
          {$IFDEF USE_PTR}
          xp := Addr(c[k]);

          if (j < z) then
          begin
            Inc(j);
            while (j < z) do
            begin                { try smaller tables up to z bits }
              f := f shl 1;
              Inc (xp) ;
              If (f <= xp^) Then
                break;           { enough codes to use up j bits }
              Dec(f, xp^);       { else deduct codes from patterns }
              Inc(j);
            end;
          end;
          {$ELSE}
          xp := k;

          if (j < z) then
          begin
            Inc (j) ;
            While (j < z) Do
            begin                 { try smaller tables up to z bits }
              f := f * 2;
              Inc (xp) ;
              if (f <= c[xp]) then
                Break ;           { enough codes to use up j bits }
              Dec (f, c[xp]) ;      { else deduct codes from patterns }
              Inc (j);
            end;
          end;
          {$ENDIF}
        end;

        z := 1 shl j;            { table entries for j-bit table }

        { allocate new table }
        if (hn + z > MANY) then { (note: doesn't matter for fixed) }
        begin
          huft_build := Z_MEM_ERROR;     { not enough memory }
          exit;
        end;

        q := @hp[hn];
        u[h] := q;
        Inc(hn, z);

        { connect to last table, if there is one }
        if (h <> 0) then
        begin
          x[h] := i;             { save pattern for backing up }
          r.bits := byte(l);     { bits to dump before this table }
          r.exop := byte(j);     { bits in this table }
          j := i shr (w - l);
          {r.base := cardinal( q - u[h-1] -j);}   { offset to this table }
          r.base := (ptruint(q) - ptruint(u[h-1]) ) div sizeof(q^) - j;
          huft_Ptr(u[h-1])^[j] := r;  { connect to last table }
        end
        else
          t^ := q;               { first table is returned result }
      end;

      { set up table entry in r }
      r.bits := byte(k - w);

      { C-code: if (p >= v + n) - see ZUTIL.PAS for comments }

      if ptruint(p)>=ptruint(@(v[n])) then  { also works under DPMI ?? }
        r.exop := 128 + 64                  { out of values--invalid code }
      else
        if (p^ < s) then
        begin
          if (p^ < 256) then     { 256 is end-of-block code }
            r.exop := 0
          Else
            r.exop := 32 + 64;   { EOB_code; }
          r.base := p^;          { simple code is just the value }
          Inc(p);
        end
        Else
        begin
          r.exop := byte(e[p^-s] + 16 + 64);  { non-simple--look up in lists }
          r.base := d[p^-s];
          Inc (p);
        end ;

      { fill code-like entries with r }
      f := 1 shl (k - w);
      j := i shr w;
      while (j < z) do
      begin
        huft_Ptr(q)^[j] := r;
        Inc(j, f);
      end;

      { backwards increment the k-bit code i }
      j := 1 shl (k-1) ;
      while (i and j) <> 0 do
      begin
        i := i xor j;         { bitwise exclusive or }
        j := j shr 1
      end ;
      i := i xor j;

      { backup over finished tables }
      mask := (1 shl w) - 1;   { needed on HP, cc -O bug }
      while ((i and mask) <> x[h]) do
      begin
        Dec(h);                { don't need to update q }
        Dec(w, l);
        mask := (1 shl w) - 1;
      end;

    end;

    Inc(k);
  end;

  { Return Z_BUF_ERROR if we were given an incomplete table }
  if (y <> 0) And (g <> 1) then
    huft_build := Z_BUF_ERROR
  else
    huft_build := Z_OK;
end; { huft_build}


function inflate_trees_bits(
  var c : array of cardinal;  { 19 code lengths }
  var bb : cardinal;          { bits tree desired/actual depth }
  var tb : pinflate_huft;  { bits tree result }
  var hp : array of Inflate_huft;      { space for trees }
  var z : z_stream         { for messages }
    ) : integer;
var
  r : integer;
  hn : cardinal;          { hufts used in space }
  v : Pcardinalarray;     { work area for huft_build }
begin
  hn := 0;
  getmem(v,19*sizeof(cardinal));
  if (v = nil) then
  begin
    inflate_trees_bits := Z_MEM_ERROR;
    exit;
  end;

  r := huft_build(c, 19, 19, cplens, cplext,
                             {Pcardinal(nil), Pcardinal(nil),}
                  @tb, bb, hp, hn, v^);
  if (r = Z_DATA_ERROR) then
    z.msg := 'oversubscribed dynamic bit lengths tree'
  else
    if (r = Z_BUF_ERROR) or (bb = 0) then
    begin
      z.msg := 'incomplete dynamic bit lengths tree';
      r := Z_DATA_ERROR;
    end;
  freemem(v);
  inflate_trees_bits := r;
end;


{ the distance table of a dynamic block that declares no distance codes:
  both entries are invalid codes }
const
  no_distances : array[0..1] of inflate_huft = (
    (Exop:192;bits:1;base:0), (Exop:192;bits:1;base:0)
  );

function inflate_trees_dynamic(
    nl : cardinal;                    { number of literal/length codes }
    nd : cardinal;                    { number of distance codes }
    var c : Array of cardinal;           { that many (total) code lengths }
    var bl : cardinal;          { literal desired/actual bit depth }
    var bd : cardinal;          { distance desired/actual bit depth }
var tl : pInflate_huft;           { literal/length tree result }
var td : pInflate_huft;           { distance tree result }
var hp : array of Inflate_huft;   { space for trees }
var z : z_stream                  { for messages }
     ) : integer;
var
  r : integer;
  hn : cardinal;          { hufts used in space }
  v : Pcardinalarray;     { work area for huft_build }
begin
  hn := 0;
  { allocate work area }
  getmem(v,288*sizeof(cardinal));
  if (v = nil) then
  begin
    inflate_trees_dynamic := Z_MEM_ERROR;
    exit;
  end;

  { build literal/length tree }
  r := huft_build(c, nl, 257, cplens, cplext, @tl, bl, hp, hn, v^);
  if (r <> Z_OK) or (bl = 0) then
  begin
    if (r = Z_DATA_ERROR) then
      z.msg := 'oversubscribed literal/length tree'
    else
      if (r <> Z_MEM_ERROR) then
      begin
        z.msg := 'incomplete literal/length tree';
        r := Z_DATA_ERROR;
      end;

    freemem(v);
    inflate_trees_dynamic := r;
    exit;
  end;

  { build distance tree }
  r := huft_build(Pcardinalarray(@c[nl])^, nd, 0,
                  cpdist, cpdext, @td, bd, hp, hn, v^);
  if (r <> Z_OK) then
  begin
    if (r = Z_DATA_ERROR) then
      z.msg := 'oversubscribed distance tree'
    else
      if (r = Z_BUF_ERROR) then
      begin
{$ifdef PKZIP_BUG_WORKAROUND}
        r := Z_OK;
      end;
{$else}
        z.msg := 'incomplete distance tree';
        r := Z_DATA_ERROR;
      end;
    freemem(v);
    inflate_trees_dynamic := r;
    exit;
{$endif}
  end;

  { no distance codes: a block of literals only. A distance code read
    in it is refused as invalid. }
  if (bd = 0) then
  begin
    td := @no_distances[0];
    bd := 1;
  end;

  { done }
  freemem(v);
  inflate_trees_dynamic := Z_OK;
end;

{ the fixed tables of RFC 1951 section 3.2.6, as huft_build makes them from the fixed code
  lengths: one level each, 9 bits for the literal/length codes and 5 for the distance codes }
const
  fixed_bl = 9;
  fixed_bd = 5;
  fixed_tl : array[0..511] of inflate_huft = (
    (Exop:96;bits:7;base:256), (Exop:0;bits:8;base:80), (Exop:0;bits:8;base:16), (Exop:84;bits:8;base:115),
    (Exop:82;bits:7;base:31), (Exop:0;bits:8;base:112), (Exop:0;bits:8;base:48), (Exop:0;bits:9;base:192),
    (Exop:80;bits:7;base:10), (Exop:0;bits:8;base:96), (Exop:0;bits:8;base:32), (Exop:0;bits:9;base:160),
    (Exop:0;bits:8;base:0), (Exop:0;bits:8;base:128), (Exop:0;bits:8;base:64), (Exop:0;bits:9;base:224),
    (Exop:80;bits:7;base:6), (Exop:0;bits:8;base:88), (Exop:0;bits:8;base:24), (Exop:0;bits:9;base:144),
    (Exop:83;bits:7;base:59), (Exop:0;bits:8;base:120), (Exop:0;bits:8;base:56), (Exop:0;bits:9;base:208),
    (Exop:81;bits:7;base:17), (Exop:0;bits:8;base:104), (Exop:0;bits:8;base:40), (Exop:0;bits:9;base:176),
    (Exop:0;bits:8;base:8), (Exop:0;bits:8;base:136), (Exop:0;bits:8;base:72), (Exop:0;bits:9;base:240),
    (Exop:80;bits:7;base:4), (Exop:0;bits:8;base:84), (Exop:0;bits:8;base:20), (Exop:85;bits:8;base:227),
    (Exop:83;bits:7;base:43), (Exop:0;bits:8;base:116), (Exop:0;bits:8;base:52), (Exop:0;bits:9;base:200),
    (Exop:81;bits:7;base:13), (Exop:0;bits:8;base:100), (Exop:0;bits:8;base:36), (Exop:0;bits:9;base:168),
    (Exop:0;bits:8;base:4), (Exop:0;bits:8;base:132), (Exop:0;bits:8;base:68), (Exop:0;bits:9;base:232),
    (Exop:80;bits:7;base:8), (Exop:0;bits:8;base:92), (Exop:0;bits:8;base:28), (Exop:0;bits:9;base:152),
    (Exop:84;bits:7;base:83), (Exop:0;bits:8;base:124), (Exop:0;bits:8;base:60), (Exop:0;bits:9;base:216),
    (Exop:82;bits:7;base:23), (Exop:0;bits:8;base:108), (Exop:0;bits:8;base:44), (Exop:0;bits:9;base:184),
    (Exop:0;bits:8;base:12), (Exop:0;bits:8;base:140), (Exop:0;bits:8;base:76), (Exop:0;bits:9;base:248),
    (Exop:80;bits:7;base:3), (Exop:0;bits:8;base:82), (Exop:0;bits:8;base:18), (Exop:85;bits:8;base:163),
    (Exop:83;bits:7;base:35), (Exop:0;bits:8;base:114), (Exop:0;bits:8;base:50), (Exop:0;bits:9;base:196),
    (Exop:81;bits:7;base:11), (Exop:0;bits:8;base:98), (Exop:0;bits:8;base:34), (Exop:0;bits:9;base:164),
    (Exop:0;bits:8;base:2), (Exop:0;bits:8;base:130), (Exop:0;bits:8;base:66), (Exop:0;bits:9;base:228),
    (Exop:80;bits:7;base:7), (Exop:0;bits:8;base:90), (Exop:0;bits:8;base:26), (Exop:0;bits:9;base:148),
    (Exop:84;bits:7;base:67), (Exop:0;bits:8;base:122), (Exop:0;bits:8;base:58), (Exop:0;bits:9;base:212),
    (Exop:82;bits:7;base:19), (Exop:0;bits:8;base:106), (Exop:0;bits:8;base:42), (Exop:0;bits:9;base:180),
    (Exop:0;bits:8;base:10), (Exop:0;bits:8;base:138), (Exop:0;bits:8;base:74), (Exop:0;bits:9;base:244),
    (Exop:80;bits:7;base:5), (Exop:0;bits:8;base:86), (Exop:0;bits:8;base:22), (Exop:192;bits:8;base:0),
    (Exop:83;bits:7;base:51), (Exop:0;bits:8;base:118), (Exop:0;bits:8;base:54), (Exop:0;bits:9;base:204),
    (Exop:81;bits:7;base:15), (Exop:0;bits:8;base:102), (Exop:0;bits:8;base:38), (Exop:0;bits:9;base:172),
    (Exop:0;bits:8;base:6), (Exop:0;bits:8;base:134), (Exop:0;bits:8;base:70), (Exop:0;bits:9;base:236),
    (Exop:80;bits:7;base:9), (Exop:0;bits:8;base:94), (Exop:0;bits:8;base:30), (Exop:0;bits:9;base:156),
    (Exop:84;bits:7;base:99), (Exop:0;bits:8;base:126), (Exop:0;bits:8;base:62), (Exop:0;bits:9;base:220),
    (Exop:82;bits:7;base:27), (Exop:0;bits:8;base:110), (Exop:0;bits:8;base:46), (Exop:0;bits:9;base:188),
    (Exop:0;bits:8;base:14), (Exop:0;bits:8;base:142), (Exop:0;bits:8;base:78), (Exop:0;bits:9;base:252),
    (Exop:96;bits:7;base:256), (Exop:0;bits:8;base:81), (Exop:0;bits:8;base:17), (Exop:85;bits:8;base:131),
    (Exop:82;bits:7;base:31), (Exop:0;bits:8;base:113), (Exop:0;bits:8;base:49), (Exop:0;bits:9;base:194),
    (Exop:80;bits:7;base:10), (Exop:0;bits:8;base:97), (Exop:0;bits:8;base:33), (Exop:0;bits:9;base:162),
    (Exop:0;bits:8;base:1), (Exop:0;bits:8;base:129), (Exop:0;bits:8;base:65), (Exop:0;bits:9;base:226),
    (Exop:80;bits:7;base:6), (Exop:0;bits:8;base:89), (Exop:0;bits:8;base:25), (Exop:0;bits:9;base:146),
    (Exop:83;bits:7;base:59), (Exop:0;bits:8;base:121), (Exop:0;bits:8;base:57), (Exop:0;bits:9;base:210),
    (Exop:81;bits:7;base:17), (Exop:0;bits:8;base:105), (Exop:0;bits:8;base:41), (Exop:0;bits:9;base:178),
    (Exop:0;bits:8;base:9), (Exop:0;bits:8;base:137), (Exop:0;bits:8;base:73), (Exop:0;bits:9;base:242),
    (Exop:80;bits:7;base:4), (Exop:0;bits:8;base:85), (Exop:0;bits:8;base:21), (Exop:80;bits:8;base:258),
    (Exop:83;bits:7;base:43), (Exop:0;bits:8;base:117), (Exop:0;bits:8;base:53), (Exop:0;bits:9;base:202),
    (Exop:81;bits:7;base:13), (Exop:0;bits:8;base:101), (Exop:0;bits:8;base:37), (Exop:0;bits:9;base:170),
    (Exop:0;bits:8;base:5), (Exop:0;bits:8;base:133), (Exop:0;bits:8;base:69), (Exop:0;bits:9;base:234),
    (Exop:80;bits:7;base:8), (Exop:0;bits:8;base:93), (Exop:0;bits:8;base:29), (Exop:0;bits:9;base:154),
    (Exop:84;bits:7;base:83), (Exop:0;bits:8;base:125), (Exop:0;bits:8;base:61), (Exop:0;bits:9;base:218),
    (Exop:82;bits:7;base:23), (Exop:0;bits:8;base:109), (Exop:0;bits:8;base:45), (Exop:0;bits:9;base:186),
    (Exop:0;bits:8;base:13), (Exop:0;bits:8;base:141), (Exop:0;bits:8;base:77), (Exop:0;bits:9;base:250),
    (Exop:80;bits:7;base:3), (Exop:0;bits:8;base:83), (Exop:0;bits:8;base:19), (Exop:85;bits:8;base:195),
    (Exop:83;bits:7;base:35), (Exop:0;bits:8;base:115), (Exop:0;bits:8;base:51), (Exop:0;bits:9;base:198),
    (Exop:81;bits:7;base:11), (Exop:0;bits:8;base:99), (Exop:0;bits:8;base:35), (Exop:0;bits:9;base:166),
    (Exop:0;bits:8;base:3), (Exop:0;bits:8;base:131), (Exop:0;bits:8;base:67), (Exop:0;bits:9;base:230),
    (Exop:80;bits:7;base:7), (Exop:0;bits:8;base:91), (Exop:0;bits:8;base:27), (Exop:0;bits:9;base:150),
    (Exop:84;bits:7;base:67), (Exop:0;bits:8;base:123), (Exop:0;bits:8;base:59), (Exop:0;bits:9;base:214),
    (Exop:82;bits:7;base:19), (Exop:0;bits:8;base:107), (Exop:0;bits:8;base:43), (Exop:0;bits:9;base:182),
    (Exop:0;bits:8;base:11), (Exop:0;bits:8;base:139), (Exop:0;bits:8;base:75), (Exop:0;bits:9;base:246),
    (Exop:80;bits:7;base:5), (Exop:0;bits:8;base:87), (Exop:0;bits:8;base:23), (Exop:192;bits:8;base:0),
    (Exop:83;bits:7;base:51), (Exop:0;bits:8;base:119), (Exop:0;bits:8;base:55), (Exop:0;bits:9;base:206),
    (Exop:81;bits:7;base:15), (Exop:0;bits:8;base:103), (Exop:0;bits:8;base:39), (Exop:0;bits:9;base:174),
    (Exop:0;bits:8;base:7), (Exop:0;bits:8;base:135), (Exop:0;bits:8;base:71), (Exop:0;bits:9;base:238),
    (Exop:80;bits:7;base:9), (Exop:0;bits:8;base:95), (Exop:0;bits:8;base:31), (Exop:0;bits:9;base:158),
    (Exop:84;bits:7;base:99), (Exop:0;bits:8;base:127), (Exop:0;bits:8;base:63), (Exop:0;bits:9;base:222),
    (Exop:82;bits:7;base:27), (Exop:0;bits:8;base:111), (Exop:0;bits:8;base:47), (Exop:0;bits:9;base:190),
    (Exop:0;bits:8;base:15), (Exop:0;bits:8;base:143), (Exop:0;bits:8;base:79), (Exop:0;bits:9;base:254),
    (Exop:96;bits:7;base:256), (Exop:0;bits:8;base:80), (Exop:0;bits:8;base:16), (Exop:84;bits:8;base:115),
    (Exop:82;bits:7;base:31), (Exop:0;bits:8;base:112), (Exop:0;bits:8;base:48), (Exop:0;bits:9;base:193),
    (Exop:80;bits:7;base:10), (Exop:0;bits:8;base:96), (Exop:0;bits:8;base:32), (Exop:0;bits:9;base:161),
    (Exop:0;bits:8;base:0), (Exop:0;bits:8;base:128), (Exop:0;bits:8;base:64), (Exop:0;bits:9;base:225),
    (Exop:80;bits:7;base:6), (Exop:0;bits:8;base:88), (Exop:0;bits:8;base:24), (Exop:0;bits:9;base:145),
    (Exop:83;bits:7;base:59), (Exop:0;bits:8;base:120), (Exop:0;bits:8;base:56), (Exop:0;bits:9;base:209),
    (Exop:81;bits:7;base:17), (Exop:0;bits:8;base:104), (Exop:0;bits:8;base:40), (Exop:0;bits:9;base:177),
    (Exop:0;bits:8;base:8), (Exop:0;bits:8;base:136), (Exop:0;bits:8;base:72), (Exop:0;bits:9;base:241),
    (Exop:80;bits:7;base:4), (Exop:0;bits:8;base:84), (Exop:0;bits:8;base:20), (Exop:85;bits:8;base:227),
    (Exop:83;bits:7;base:43), (Exop:0;bits:8;base:116), (Exop:0;bits:8;base:52), (Exop:0;bits:9;base:201),
    (Exop:81;bits:7;base:13), (Exop:0;bits:8;base:100), (Exop:0;bits:8;base:36), (Exop:0;bits:9;base:169),
    (Exop:0;bits:8;base:4), (Exop:0;bits:8;base:132), (Exop:0;bits:8;base:68), (Exop:0;bits:9;base:233),
    (Exop:80;bits:7;base:8), (Exop:0;bits:8;base:92), (Exop:0;bits:8;base:28), (Exop:0;bits:9;base:153),
    (Exop:84;bits:7;base:83), (Exop:0;bits:8;base:124), (Exop:0;bits:8;base:60), (Exop:0;bits:9;base:217),
    (Exop:82;bits:7;base:23), (Exop:0;bits:8;base:108), (Exop:0;bits:8;base:44), (Exop:0;bits:9;base:185),
    (Exop:0;bits:8;base:12), (Exop:0;bits:8;base:140), (Exop:0;bits:8;base:76), (Exop:0;bits:9;base:249),
    (Exop:80;bits:7;base:3), (Exop:0;bits:8;base:82), (Exop:0;bits:8;base:18), (Exop:85;bits:8;base:163),
    (Exop:83;bits:7;base:35), (Exop:0;bits:8;base:114), (Exop:0;bits:8;base:50), (Exop:0;bits:9;base:197),
    (Exop:81;bits:7;base:11), (Exop:0;bits:8;base:98), (Exop:0;bits:8;base:34), (Exop:0;bits:9;base:165),
    (Exop:0;bits:8;base:2), (Exop:0;bits:8;base:130), (Exop:0;bits:8;base:66), (Exop:0;bits:9;base:229),
    (Exop:80;bits:7;base:7), (Exop:0;bits:8;base:90), (Exop:0;bits:8;base:26), (Exop:0;bits:9;base:149),
    (Exop:84;bits:7;base:67), (Exop:0;bits:8;base:122), (Exop:0;bits:8;base:58), (Exop:0;bits:9;base:213),
    (Exop:82;bits:7;base:19), (Exop:0;bits:8;base:106), (Exop:0;bits:8;base:42), (Exop:0;bits:9;base:181),
    (Exop:0;bits:8;base:10), (Exop:0;bits:8;base:138), (Exop:0;bits:8;base:74), (Exop:0;bits:9;base:245),
    (Exop:80;bits:7;base:5), (Exop:0;bits:8;base:86), (Exop:0;bits:8;base:22), (Exop:192;bits:8;base:0),
    (Exop:83;bits:7;base:51), (Exop:0;bits:8;base:118), (Exop:0;bits:8;base:54), (Exop:0;bits:9;base:205),
    (Exop:81;bits:7;base:15), (Exop:0;bits:8;base:102), (Exop:0;bits:8;base:38), (Exop:0;bits:9;base:173),
    (Exop:0;bits:8;base:6), (Exop:0;bits:8;base:134), (Exop:0;bits:8;base:70), (Exop:0;bits:9;base:237),
    (Exop:80;bits:7;base:9), (Exop:0;bits:8;base:94), (Exop:0;bits:8;base:30), (Exop:0;bits:9;base:157),
    (Exop:84;bits:7;base:99), (Exop:0;bits:8;base:126), (Exop:0;bits:8;base:62), (Exop:0;bits:9;base:221),
    (Exop:82;bits:7;base:27), (Exop:0;bits:8;base:110), (Exop:0;bits:8;base:46), (Exop:0;bits:9;base:189),
    (Exop:0;bits:8;base:14), (Exop:0;bits:8;base:142), (Exop:0;bits:8;base:78), (Exop:0;bits:9;base:253),
    (Exop:96;bits:7;base:256), (Exop:0;bits:8;base:81), (Exop:0;bits:8;base:17), (Exop:85;bits:8;base:131),
    (Exop:82;bits:7;base:31), (Exop:0;bits:8;base:113), (Exop:0;bits:8;base:49), (Exop:0;bits:9;base:195),
    (Exop:80;bits:7;base:10), (Exop:0;bits:8;base:97), (Exop:0;bits:8;base:33), (Exop:0;bits:9;base:163),
    (Exop:0;bits:8;base:1), (Exop:0;bits:8;base:129), (Exop:0;bits:8;base:65), (Exop:0;bits:9;base:227),
    (Exop:80;bits:7;base:6), (Exop:0;bits:8;base:89), (Exop:0;bits:8;base:25), (Exop:0;bits:9;base:147),
    (Exop:83;bits:7;base:59), (Exop:0;bits:8;base:121), (Exop:0;bits:8;base:57), (Exop:0;bits:9;base:211),
    (Exop:81;bits:7;base:17), (Exop:0;bits:8;base:105), (Exop:0;bits:8;base:41), (Exop:0;bits:9;base:179),
    (Exop:0;bits:8;base:9), (Exop:0;bits:8;base:137), (Exop:0;bits:8;base:73), (Exop:0;bits:9;base:243),
    (Exop:80;bits:7;base:4), (Exop:0;bits:8;base:85), (Exop:0;bits:8;base:21), (Exop:80;bits:8;base:258),
    (Exop:83;bits:7;base:43), (Exop:0;bits:8;base:117), (Exop:0;bits:8;base:53), (Exop:0;bits:9;base:203),
    (Exop:81;bits:7;base:13), (Exop:0;bits:8;base:101), (Exop:0;bits:8;base:37), (Exop:0;bits:9;base:171),
    (Exop:0;bits:8;base:5), (Exop:0;bits:8;base:133), (Exop:0;bits:8;base:69), (Exop:0;bits:9;base:235),
    (Exop:80;bits:7;base:8), (Exop:0;bits:8;base:93), (Exop:0;bits:8;base:29), (Exop:0;bits:9;base:155),
    (Exop:84;bits:7;base:83), (Exop:0;bits:8;base:125), (Exop:0;bits:8;base:61), (Exop:0;bits:9;base:219),
    (Exop:82;bits:7;base:23), (Exop:0;bits:8;base:109), (Exop:0;bits:8;base:45), (Exop:0;bits:9;base:187),
    (Exop:0;bits:8;base:13), (Exop:0;bits:8;base:141), (Exop:0;bits:8;base:77), (Exop:0;bits:9;base:251),
    (Exop:80;bits:7;base:3), (Exop:0;bits:8;base:83), (Exop:0;bits:8;base:19), (Exop:85;bits:8;base:195),
    (Exop:83;bits:7;base:35), (Exop:0;bits:8;base:115), (Exop:0;bits:8;base:51), (Exop:0;bits:9;base:199),
    (Exop:81;bits:7;base:11), (Exop:0;bits:8;base:99), (Exop:0;bits:8;base:35), (Exop:0;bits:9;base:167),
    (Exop:0;bits:8;base:3), (Exop:0;bits:8;base:131), (Exop:0;bits:8;base:67), (Exop:0;bits:9;base:231),
    (Exop:80;bits:7;base:7), (Exop:0;bits:8;base:91), (Exop:0;bits:8;base:27), (Exop:0;bits:9;base:151),
    (Exop:84;bits:7;base:67), (Exop:0;bits:8;base:123), (Exop:0;bits:8;base:59), (Exop:0;bits:9;base:215),
    (Exop:82;bits:7;base:19), (Exop:0;bits:8;base:107), (Exop:0;bits:8;base:43), (Exop:0;bits:9;base:183),
    (Exop:0;bits:8;base:11), (Exop:0;bits:8;base:139), (Exop:0;bits:8;base:75), (Exop:0;bits:9;base:247),
    (Exop:80;bits:7;base:5), (Exop:0;bits:8;base:87), (Exop:0;bits:8;base:23), (Exop:192;bits:8;base:0),
    (Exop:83;bits:7;base:51), (Exop:0;bits:8;base:119), (Exop:0;bits:8;base:55), (Exop:0;bits:9;base:207),
    (Exop:81;bits:7;base:15), (Exop:0;bits:8;base:103), (Exop:0;bits:8;base:39), (Exop:0;bits:9;base:175),
    (Exop:0;bits:8;base:7), (Exop:0;bits:8;base:135), (Exop:0;bits:8;base:71), (Exop:0;bits:9;base:239),
    (Exop:80;bits:7;base:9), (Exop:0;bits:8;base:95), (Exop:0;bits:8;base:31), (Exop:0;bits:9;base:159),
    (Exop:84;bits:7;base:99), (Exop:0;bits:8;base:127), (Exop:0;bits:8;base:63), (Exop:0;bits:9;base:223),
    (Exop:82;bits:7;base:27), (Exop:0;bits:8;base:111), (Exop:0;bits:8;base:47), (Exop:0;bits:9;base:191),
    (Exop:0;bits:8;base:15), (Exop:0;bits:8;base:143), (Exop:0;bits:8;base:79), (Exop:0;bits:9;base:255)
  );
  fixed_td : array[0..31] of inflate_huft = (
    (Exop:80;bits:5;base:1), (Exop:87;bits:5;base:257), (Exop:83;bits:5;base:17), (Exop:91;bits:5;base:4097),
    (Exop:81;bits:5;base:5), (Exop:89;bits:5;base:1025), (Exop:85;bits:5;base:65), (Exop:93;bits:5;base:16385),
    (Exop:80;bits:5;base:3), (Exop:88;bits:5;base:513), (Exop:84;bits:5;base:33), (Exop:92;bits:5;base:8193),
    (Exop:82;bits:5;base:9), (Exop:90;bits:5;base:2049), (Exop:86;bits:5;base:129), (Exop:192;bits:5;base:24577),
    (Exop:80;bits:5;base:2), (Exop:87;bits:5;base:385), (Exop:83;bits:5;base:25), (Exop:91;bits:5;base:6145),
    (Exop:81;bits:5;base:7), (Exop:89;bits:5;base:1537), (Exop:85;bits:5;base:97), (Exop:93;bits:5;base:24577),
    (Exop:80;bits:5;base:4), (Exop:88;bits:5;base:769), (Exop:84;bits:5;base:49), (Exop:92;bits:5;base:12289),
    (Exop:82;bits:5;base:13), (Exop:90;bits:5;base:3073), (Exop:86;bits:5;base:193), (Exop:192;bits:5;base:24577)
  );

function inflate_trees_fixed(
var bl : cardinal;               { literal desired/actual bit depth }
var bd : cardinal;               { distance desired/actual bit depth }
var tl : pInflate_huft;      { literal/length tree result }
var td : pInflate_huft;      { distance tree result }
var  z : z_stream            { not used }
      ) : integer;
begin
  bl := fixed_bl;
  bd := fixed_bd;
  tl := @fixed_tl[0];
  td := @fixed_td[0];
  inflate_trees_fixed := Z_OK;
end; { inflate_trees_fixed }


end.
