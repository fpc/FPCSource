{ %cpu=arm }
{ %opt=-CpARMV6 -O2 }
{ instructions the compiler does not use itself, in an assembler block of a
  routine that has more variables than registers }
program tarmasmspill1;

{$asmmode unified}

type
  TValues = array[1..40] of longint;

function Sum(p: plongint): longint;
var
  v1,v2,v3,v4,v5,v6,v7,v8,v9,v10,
  v11,v12,v13,v14,v15,v16,v17,v18,v19,v20,
  v21,v22,v23,v24,v25,v26,v27,v28,v29,v30,
  v31,v32,v33,v34,v35,v36,v37,v38,v39,v40: longint;
begin
  v1:=p[0]; v2:=p[1]; v3:=p[2]; v4:=p[3];
  v5:=p[4]; v6:=p[5]; v7:=p[6]; v8:=p[7];
  v9:=p[8]; v10:=p[9]; v11:=p[10]; v12:=p[11];
  v13:=p[12]; v14:=p[13]; v15:=p[14]; v16:=p[15];
  v17:=p[16]; v18:=p[17]; v19:=p[18]; v20:=p[19];
  v21:=p[20]; v22:=p[21]; v23:=p[22]; v24:=p[23];
  v25:=p[24]; v26:=p[25]; v27:=p[26]; v28:=p[27];
  v29:=p[28]; v30:=p[29]; v31:=p[30]; v32:=p[31];
  v33:=p[32]; v34:=p[33]; v35:=p[34]; v36:=p[35];
  v37:=p[36]; v38:=p[37]; v39:=p[38]; v40:=p[39];
  asm
    mov r0, #1
    rev r1, r0
    uxtab r1, r1, r0
    ssat r2, #8, r1
    smulbb r3, r0, r2
    umaal r2, r3, r0, r1
  end ['r0','r1','r2','r3'];
  Sum:=
    (v1 xor (v1 shl 3))+(v2 xor (v2 shl 3))+(v3 xor (v3 shl 3))+(v4 xor (v4 shl 3))+(v5 xor (v5 shl 3))+
    (v6 xor (v6 shl 3))+(v7 xor (v7 shl 3))+(v8 xor (v8 shl 3))+(v9 xor (v9 shl 3))+(v10 xor (v10 shl 3))+
    (v11 xor (v11 shl 3))+(v12 xor (v12 shl 3))+(v13 xor (v13 shl 3))+(v14 xor (v14 shl 3))+(v15 xor (v15 shl 3))+
    (v16 xor (v16 shl 3))+(v17 xor (v17 shl 3))+(v18 xor (v18 shl 3))+(v19 xor (v19 shl 3))+(v20 xor (v20 shl 3))+
    (v21 xor (v21 shl 3))+(v22 xor (v22 shl 3))+(v23 xor (v23 shl 3))+(v24 xor (v24 shl 3))+(v25 xor (v25 shl 3))+
    (v26 xor (v26 shl 3))+(v27 xor (v27 shl 3))+(v28 xor (v28 shl 3))+(v29 xor (v29 shl 3))+(v30 xor (v30 shl 3))+
    (v31 xor (v31 shl 3))+(v32 xor (v32 shl 3))+(v33 xor (v33 shl 3))+(v34 xor (v34 shl 3))+(v35 xor (v35 shl 3))+
    (v36 xor (v36 shl 3))+(v37 xor (v37 shl 3))+(v38 xor (v38 shl 3))+(v39 xor (v39 shl 3))+(v40 xor (v40 shl 3))+
    v1*v1+v2*v1+v3*v1+v4*v1+v5*v1+v6*v1+v7*v1+v8*v1+
    v9*v1+v10*v1+v11*v1+v12*v1+v13*v1+v14*v1+v15*v1+v16*v1+
    v17*v1+v18*v1+v19*v1+v20*v1+v21*v1+v22*v1+v23*v1+v24*v1+
    v25*v1+v26*v1+v27*v1+v28*v1+v29*v1+v30*v1+v31*v1+v32*v1+
    v33*v1+v34*v1+v35*v1+v36*v1+v37*v1+v38*v1+v39*v1+v40*v1;
end;

var
  a: TValues;
  i, expected: longint;
begin
  expected:=0;
  for i:=1 to 40 do
    begin
      a[i]:=i+6;
      expected:=expected+((i+6) xor ((i+6) shl 3))+(i+6)*7;
    end;
  if Sum(@a)<>expected then
    begin
      WriteLn(Sum(@a),' instead of ',expected);
      Halt(1);
    end;
  WriteLn('ok');
end.
