{ %OPT=-O1 }
type
  TCompilerIntfFlag = (ifHasGuid,ifDispInterface,ifDispatch,ifHasStrGUID);
  TCompilerIntfFlags = set of TCompilerIntfFlag;

procedure t(l: longint);
begin
  writeln(hexstr(l,8));
  { exactly 3 bits must be set }
  l:=l and (l-1);
  if (l = 0) then
    halt(1);
  l:=l and (l-1);
  if (l = 0) then
    halt(2);
  l:=l and (l-1);
  if (l <> 0) then
    halt(3);
end;

{$push}
{$packset 1}
type
  tset1 = set of 0..7;
  tset2 = set of 0..15;

{ sets that are smaller than a register, compared with a constant }
procedure t1(s: tset1; full: boolean);
begin
  if ([0..7]<=s)<>full then
    halt(4);
  if (s=[0..7])<>full then
    halt(5);
end;

procedure t2(s: tset2; full: boolean);
begin
  if ([0..15]<=s)<>full then
    halt(6);
  if ([0..7,14]<=s)<>full then
    halt(7);
  if (s=[0..15])<>full then
    halt(8);
  if s<=[0..7,14] then
    halt(9);
end;
{$pop}

var
  b:boolean;
begin
  t1([0..7],true);
  t1([0..6],false);
  t2([0..15],true);
  t2([0..7,13],false);
  b:=true;
  t({$ifdef CPU16}byte{$else}longint{$endif}([
      TCompilerIntfFlag(ord(ifHasGuid)*ord(b)),
      TCompilerIntfFlag(ord(ifHasStrGUID)*ord(b)),
      TCompilerIntfFlag(ord(ifDispInterface)*ord(b))
    ]));
end.
