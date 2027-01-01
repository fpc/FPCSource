{ %CPU=riscv32,riscv64 }
{ %OPT=-O2 }

{ A routine that keeps many variables in registers must save the registers of
  its caller where its own variables and the parameters of the routines it calls
  do not overwrite them }
program tsavefpu1;

{$mode objfpc}

type
  { is passed by value on the stack if the registers are used up }
  tpair = record
    v: array[0..1] of ptrint;
  end;
  tsmall = array[0..7] of ptruint;
  tlarge = array[0..4999] of ptruint;
  { together with the saved registers, these are around the biggest stack frame that
    can be allocated by one instruction }
  tmedium1 = array[0..1700 div sizeof(ptruint)] of ptruint;
  tmedium2 = array[0..1800 div sizeof(ptruint)] of ptruint;
  tmedium3 = array[0..1950 div sizeof(ptruint)] of ptruint;

var
  floats: array[0..23] of double = (
    1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24);
  ints: array[0..17] of ptrint = (
    1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18);

function id(d: double): double; noinline;
begin
  result:=d;
end;

function idint(i: ptrint): ptrint; noinline;
begin
  result:=i;
end;

function sum(
  a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, b0, b1, b2, b3, b4, b5, b6, b7, b8,
  b9, c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, d0, d1, d2, d3, d4, d5, d6, d7,
  d8, d9, e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, f0, f1, f2, f3, f4, f5, f6,
  f7, f8, f9, g0, g1, g2, g3, g4, g5, g6, g7, g8, g9, h0, h1, h2, h3, h4, h5,
  h6, h7, h8, h9, j0, j1, j2, j3, j4, j5, j6, j7, j8, j9, k0, k1, k2, k3, k4,
  k5, k6, k7, k8, k9, l0, l1, l2, l3, l4, l5, l6, l7, l8, l9, m0, m1, m2, m3,
  m4, m5, m6, m7, m8, m9, n0, n1, n2, n3, n4, n5, n6, n7, n8, n9: tpair): ptrint; noinline;
begin
  result:=a0.v[0]+a1.v[0]+a2.v[0]+a3.v[0]+a4.v[0]+a5.v[0]+a6.v[0]+a7.v[0]+
    a8.v[0]+a9.v[0]+b0.v[0]+b1.v[0]+b2.v[0]+b3.v[0]+b4.v[0]+b5.v[0]+b6.v[0]+
    b7.v[0]+b8.v[0]+b9.v[0]+c0.v[0]+c1.v[0]+c2.v[0]+c3.v[0]+c4.v[0]+c5.v[0]+
    c6.v[0]+c7.v[0]+c8.v[0]+c9.v[0]+d0.v[0]+d1.v[0]+d2.v[0]+d3.v[0]+d4.v[0]+
    d5.v[0]+d6.v[0]+d7.v[0]+d8.v[0]+d9.v[0]+e0.v[0]+e1.v[0]+e2.v[0]+e3.v[0]+
    e4.v[0]+e5.v[0]+e6.v[0]+e7.v[0]+e8.v[0]+e9.v[0]+f0.v[0]+f1.v[0]+f2.v[0]+
    f3.v[0]+f4.v[0]+f5.v[0]+f6.v[0]+f7.v[0]+f8.v[0]+f9.v[0]+g0.v[0]+g1.v[0]+
    g2.v[0]+g3.v[0]+g4.v[0]+g5.v[0]+g6.v[0]+g7.v[0]+g8.v[0]+g9.v[0]+h0.v[0]+
    h1.v[0]+h2.v[0]+h3.v[0]+h4.v[0]+h5.v[0]+h6.v[0]+h7.v[0]+h8.v[0]+h9.v[0]+
    j0.v[0]+j1.v[0]+j2.v[0]+j3.v[0]+j4.v[0]+j5.v[0]+j6.v[0]+j7.v[0]+j8.v[0]+
    j9.v[0]+k0.v[0]+k1.v[0]+k2.v[0]+k3.v[0]+k4.v[0]+k5.v[0]+k6.v[0]+k7.v[0]+
    k8.v[0]+k9.v[0]+l0.v[0]+l1.v[0]+l2.v[0]+l3.v[0]+l4.v[0]+l5.v[0]+l6.v[0]+
    l7.v[0]+l8.v[0]+l9.v[0]+m0.v[0]+m1.v[0]+m2.v[0]+m3.v[0]+m4.v[0]+m5.v[0]+
    m6.v[0]+m7.v[0]+m8.v[0]+m9.v[0]+n0.v[0]+n1.v[0]+n2.v[0]+n3.v[0]+n4.v[0]+
    n5.v[0]+n6.v[0]+n7.v[0]+n8.v[0]+n9.v[0];
end;

{ d0..d11 and i0..i9 are used after calls: the compiler keeps them in registers
  that a routine must save, as far as the calling convention has some }

generic function usesregisters<t>: double; noinline;
var
  d0,d1,d2,d3,d4,d5,d6,d7,d8,d9,d10,d11: double;
  i0,i1,i2,i3,i4,i5,i6,i7,i8,i9: ptrint;
  data: t;
  i: longint;
begin
  d0:=id(1); d1:=id(2); d2:=id(3); d3:=id(4); d4:=id(5); d5:=id(6);
  d6:=id(7); d7:=id(8); d8:=id(9); d9:=id(10); d10:=id(11); d11:=id(12);
  i0:=idint(1); i1:=idint(2); i2:=idint(3); i3:=idint(4); i4:=idint(5);
  i5:=idint(6); i6:=idint(7); i7:=idint(8); i8:=idint(9); i9:=idint(10);
  for i:=low(data) to high(data) do
    data[i]:=ptruint($55555555);
  result:=id(d0)+id(d1)+id(d2)+id(d3)+id(d4)+id(d5)+id(d6)+id(d7)+id(d8)+id(d9)+id(d10)+id(d11)+
    idint(i0)+idint(i1)+idint(i2)+idint(i3)+idint(i4)+idint(i5)+idint(i6)+idint(i7)+idint(i8)+idint(i9);
  for i:=low(data) to high(data) do
    if data[i]<>ptruint($55555555) then
      result:=-1;
end;

function smallframe: double; noinline;
begin
  result:=specialize usesregisters<tsmall>;
end;

function largeframe: double; noinline;
begin
  result:=specialize usesregisters<tlarge>;
end;

function mediumframe1: double; noinline;
begin
  result:=specialize usesregisters<tmedium1>;
end;

function mediumframe2: double; noinline;
begin
  result:=specialize usesregisters<tmedium2>;
end;

function mediumframe3: double; noinline;
begin
  result:=specialize usesregisters<tmedium3>;
end;

{ calls no other routine, so it needs neither a frame pointer nor to save the
  return address, but it uses more registers than it may change }

generic function leaf<t>: double; noinline;
var
  d0,d1,d2,d3,d4,d5,d6,d7,d8,d9,d10,d11,d12,d13,d14,d15,d16,d17,d18,d19,d20,d21,d22,d23: double;
  i0,i1,i2,i3,i4,i5,i6,i7,i8,i9,i10,i11,i12,i13,i14,i15,i16,i17: ptrint;
  data: t;
  i: longint;
begin
  d0:=floats[0]; d1:=floats[1]; d2:=floats[2]; d3:=floats[3]; d4:=floats[4];
  d5:=floats[5]; d6:=floats[6]; d7:=floats[7]; d8:=floats[8]; d9:=floats[9];
  d10:=floats[10]; d11:=floats[11]; d12:=floats[12]; d13:=floats[13]; d14:=floats[14];
  d15:=floats[15]; d16:=floats[16]; d17:=floats[17]; d18:=floats[18]; d19:=floats[19];
  d20:=floats[20]; d21:=floats[21]; d22:=floats[22]; d23:=floats[23];
  i0:=ints[0]; i1:=ints[1]; i2:=ints[2]; i3:=ints[3]; i4:=ints[4]; i5:=ints[5];
  i6:=ints[6]; i7:=ints[7]; i8:=ints[8]; i9:=ints[9]; i10:=ints[10]; i11:=ints[11];
  i12:=ints[12]; i13:=ints[13]; i14:=ints[14]; i15:=ints[15]; i16:=ints[16];
  i17:=ints[17];
  for i:=low(data) to high(data) do
    data[i]:=ptruint(i);
  for i:=1 to 3 do
    begin
      d0:=d0+d1; d1:=d1+d2; d2:=d2+d3; d3:=d3+d4; d4:=d4+d5; d5:=d5+d6; d6:=d6+d7;
      d7:=d7+d8; d8:=d8+d9; d9:=d9+d10; d10:=d10+d11; d11:=d11+d12; d12:=d12+d13;
      d13:=d13+d14; d14:=d14+d15; d15:=d15+d16; d16:=d16+d17; d17:=d17+d18; d18:=d18+d19;
      d19:=d19+d20; d20:=d20+d21; d21:=d21+d22; d22:=d22+d23; d23:=d23+d0;
      i0:=i0+i1; i1:=i1+i2; i2:=i2+i3; i3:=i3+i4; i4:=i4+i5; i5:=i5+i6; i6:=i6+i7;
      i7:=i7+i8; i8:=i8+i9; i9:=i9+i10; i10:=i10+i11; i11:=i11+i12; i12:=i12+i13;
      i13:=i13+i14; i14:=i14+i15; i15:=i15+i16; i16:=i16+i17; i17:=i17+i0;
    end;
  result:=
    d0+d1+d2+d3+d4+d5+d6+d7+d8+d9+d10+d11+d12+d13+d14+d15+d16+d17+d18+d19+d20+d21+d22+d23+
    i0+i1+i2+i3+i4+i5+i6+i7+i8+i9+i10+i11+i12+i13+i14+i15+i16+i17;
  for i:=low(data) to high(data) do
    if data[i]<>ptruint(i) then
      result:=-1;
end;

function leafsmall: double; noinline;
begin
  result:=specialize leaf<tsmall>;
end;

function leafmedium1: double; noinline;
begin
  result:=specialize leaf<tmedium1>;
end;

function leafmedium2: double; noinline;
begin
  result:=specialize leaf<tmedium2>;
end;

function leafmedium3: double; noinline;
begin
  result:=specialize leaf<tmedium3>;
end;

function leaflarge: double; noinline;
begin
  result:=specialize leaf<tlarge>;
end;

function usesparameters: double; noinline;
var
  d0,d1,d2,d3,d4,d5,d6,d7,d8,d9,d10,d11: double;
  r: tpair;
begin
  d0:=id(1); d1:=id(2); d2:=id(3); d3:=id(4); d4:=id(5); d5:=id(6);
  d6:=id(7); d7:=id(8); d8:=id(9); d9:=id(10); d10:=id(11); d11:=id(12);
  r.v[0]:=idint(1);
  r.v[1]:=idint(-1);
  result:=sum(
    r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r,
    r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r,
    r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r,
    r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r,
    r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r, r,
    r, r, r, r, r);
  result:=result+id(d0)+id(d1)+id(d2)+id(d3)+id(d4)+id(d5)+id(d6)+id(d7)+id(d8)+id(d9)+id(d10)+id(d11);
end;

type
  tfunc = function: double;

procedure check(const name: string; f: tfunc; expected: double); noinline;
var
  d0,d1,d2,d3,d4,d5,d6,d7,d8,d9,d10,d11,res: double;
  i0,i1,i2,i3,i4,i5,i6: ptrint;
begin
  d0:=id(101); d1:=id(102); d2:=id(103); d3:=id(104); d4:=id(105); d5:=id(106);
  d6:=id(107); d7:=id(108); d8:=id(109); d9:=id(110); d10:=id(111); d11:=id(112);
  i0:=idint(201); i1:=idint(202); i2:=idint(203); i3:=idint(204); i4:=idint(205);
  i5:=idint(206); i6:=idint(207);
  res:=f();
  if res<>expected then
    begin
      writeln(name,': the result is ',res:0:0,', not ',expected:0:0);
      exitcode:=1;
    end;
  if (d0<>101) or (d1<>102) or (d2<>103) or (d3<>104) or (d4<>105) or (d5<>106) or
     (d6<>107) or (d7<>108) or (d8<>109) or (d9<>110) or (d10<>111) or (d11<>112) then
    begin
      writeln(name,': floating point registers changed: ',d0:0:0,' ',d1:0:0,' ',d2:0:0,' ',d3:0:0,' ',
        d4:0:0,' ',d5:0:0,' ',d6:0:0,' ',d7:0:0,' ',d8:0:0,' ',d9:0:0,' ',d10:0:0,' ',d11:0:0);
      exitcode:=1;
    end;
  if (i0<>201) or (i1<>202) or (i2<>203) or (i3<>204) or (i4<>205) or (i5<>206) or (i6<>207) then
    begin
      writeln(name,': integer registers changed: ',i0,' ',i1,' ',i2,' ',i3,' ',i4,' ',i5,' ',i6);
      exitcode:=1;
    end;
end;

begin
  check('small frame',@smallframe,133);
  check('medium frame 1',@mediumframe1,133);
  check('medium frame 2',@mediumframe2,133);
  check('medium frame 3',@mediumframe3,133);
  check('large frame',@largeframe,133);
  check('many parameters',@usesparameters,208);
  check('small leaf',@leafsmall,3828);
  check('medium leaf 1',@leafmedium1,3828);
  check('medium leaf 2',@leafmedium2,3828);
  check('medium leaf 3',@leafmedium3,3828);
  check('large leaf',@leaflarge,3828);
  if exitcode=0 then
    writeln('ok');
end.
