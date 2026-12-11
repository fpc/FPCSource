{ strings in a dynamic array constant that are written at run time: widestrings
  on targets where they are not reference counted, and ansistrings initialised
  from a resourcestring. They must be written to the elements, not to the
  pointer to them, which is all that is in the constant itself }
program tw39975;

{$mode objfpc}{$H+}

resourcestring
  rs1 = 'one';
  rs2 = 'two';

type
  TDynRec = record
    a: longint;
    w: array of widestring;
    b: longint;
  end;

  { strings of the record itself, behind a dynamic array }
  TTailRec = record
    d: array of ansistring;
    s: ansistring;
    w: widestring;
  end;

  TRow = array[0..1] of ansistring;
  TWRow = array[0..1] of widestring;
  TElemRec = record
    a: longint;
    s: ansistring;
  end;

  { old-style objects whose string field is their parent's }
  TBaseW = object
    w: widestring;
  end;
  TChildW = object(TBaseW)
    i: longint;
  end;
  TBaseA = object
    s: ansistring;
  end;
  TChildA = object(TBaseA)
    i: longint;
  end;

const
  W: array of widestring = ('xy', 'zw');
  WE: array of widestring = ('', 'ab', '');
  R: array of ansistring = (rs1, rs2);
  D: TDynRec = (a: 11; w: ('gh', 'ij'); b: 22);
  N: array of array of widestring = (('kl', 'mn'), ('op'));
  A: array of TRow = ((rs1, rs2), (rs2, rs1));
  AW: array of TWRow = (('a1', 'a2'), ('b1', 'b2'));
  E: array of TElemRec = ((a: 1; s: rs1), (a: 2; s: rs2));

var
  V: array of widestring = ('qr', 'st');
  VR: array of ansistring = (rs2, rs1);

const
  S: array[0..1] of widestring = ('uv', 'wx');
  P: widestring = 'yz';

{ the elements of these would be in read-only memory if none of them were
  written at run time }
{$WRITEABLECONST OFF}
const
  RW: array of widestring = ('ab', 'cd');
  RR: array of ansistring = (rs1, rs2);
  RD: TDynRec = (a: 33; w: ('ef', 'gh'); b: 44);
  RO: array of TChildW = ((w: 'ij'; i: 5));
  RA: array of TChildA = ((s: rs2; i: 6));
  RN: array of array of ansistring = ((rs1, 'lit'), ('mn'), nil, (rs2));
  RI: array of longint = (7, 8);
  RT: TTailRec = (d: (rs1); s: rs2; w: 'kl');
  RTA: array of TTailRec = ((d: ('op'); s: rs1; w: 'qr'), (d: (rs2); s: 'st'; w: 'uv'));
{$WRITEABLECONST ON}

{ the text of a resourcestring is also stored in the constant at compile time;
  only translating it goes through the address recorded for the element }
function Translate(Name: AnsiString; Value: RTLString; Hash: Longint; arg: pointer): RTLString;
begin
  Translate:='T:'+Value;
end;

procedure CheckLocal(const aPrefix: ansistring; aCode: longint);
const
  L: array of ansistring = (rs1, 'x');
  LW: array of widestring = ('y', 'z');
var
  LV: array of widestring = ('v', 'w');
begin
  if (L[0]<>aPrefix+'one') or (L[1]<>'x') then
    halt(aCode);
  if (LW[0]<>'y') or (LW[1]<>'z') or (LV[0]<>'v') or (LV[1]<>'w') then
    halt(aCode+1);
end;

begin
  if length(W)<>2 then
    halt(1);
  if (W[0]<>'xy') or (W[1]<>'zw') then
    halt(2);
  if (R[0]<>'one') or (R[1]<>'two') then
    halt(3);
  if (D.a<>11) or (D.b<>22) then
    halt(4);
  if (D.w[0]<>'gh') or (D.w[1]<>'ij') then
    halt(5);
  if (N[0][0]<>'kl') or (N[0][1]<>'mn') or (N[1][0]<>'op') then
    halt(6);
  if (V[0]<>'qr') or (V[1]<>'st') then
    halt(7);
  if (S[0]<>'uv') or (S[1]<>'wx') then
    halt(8);
  if P<>'yz' then
    halt(9);
  if (RW[0]<>'ab') or (RW[1]<>'cd') then
    halt(10);
  if (RR[0]<>'one') or (RR[1]<>'two') then
    halt(11);
  if (RD.a<>33) or (RD.b<>44) then
    halt(12);
  if (RD.w[0]<>'ef') or (RD.w[1]<>'gh') then
    halt(13);
  if (RI[0]<>7) or (RI[1]<>8) then
    halt(14);
  if (VR[0]<>'two') or (VR[1]<>'one') then
    halt(18);
  if (A[0][0]<>'one') or (A[0][1]<>'two') or (A[1][0]<>'two') or (A[1][1]<>'one') then
    halt(20);
  if (AW[0][0]<>'a1') or (AW[0][1]<>'a2') or (AW[1][0]<>'b1') or (AW[1][1]<>'b2') then
    halt(21);
  if (E[0].a<>1) or (E[0].s<>'one') or (E[1].a<>2) or (E[1].s<>'two') then
    halt(22);
  if (RO[0].w<>'ij') or (RO[0].i<>5) then
    halt(25);
  if (RA[0].s<>'two') or (RA[0].i<>6) then
    halt(26);
  if (WE[0]<>'') or (WE[1]<>'ab') or (WE[2]<>'') then
    halt(28);
  if (length(RN)<>4) or (length(RN[2])<>0) then
    halt(29);
  CheckLocal('',30);
  if (RT.d[0]<>'one') or (RT.s<>'two') or (RT.w<>'kl') then
    halt(35);
  if (RTA[0].d[0]<>'op') or (RTA[0].s<>'one') or (RTA[0].w<>'qr') or
     (RTA[1].d[0]<>'two') or (RTA[1].s<>'st') or (RTA[1].w<>'uv') then
    halt(36);
  SetResourceStrings(@Translate,nil);
  if rs1<>'T:one' then
    halt(15);
  if (R[0]<>'T:one') or (R[1]<>'T:two') then
    halt(16);
  if (RR[0]<>'T:one') or (RR[1]<>'T:two') then
    halt(17);
  if (VR[0]<>'T:two') or (VR[1]<>'T:one') then
    halt(19);
  if (A[0][0]<>'T:one') or (A[0][1]<>'T:two') or (A[1][0]<>'T:two') or (A[1][1]<>'T:one') then
    halt(23);
  if (E[0].a<>1) or (E[0].s<>'T:one') or (E[1].a<>2) or (E[1].s<>'T:two') then
    halt(24);
  if RA[0].s<>'T:two' then
    halt(27);
  if (RN[0][0]<>'T:one') or (RN[0][1]<>'lit') or (RN[1][0]<>'mn') or
     (length(RN[2])<>0) or (RN[3][0]<>'T:two') then
    halt(34);
  CheckLocal('T:',32);
  if (RT.d[0]<>'T:one') or (RT.s<>'T:two') or (RT.w<>'kl') then
    halt(37);
  if (RTA[0].d[0]<>'op') or (RTA[0].s<>'T:one') or (RTA[0].w<>'qr') or
     (RTA[1].d[0]<>'T:two') or (RTA[1].s<>'st') or (RTA[1].w<>'uv') then
    halt(38);
  writeln('ok');
end.
