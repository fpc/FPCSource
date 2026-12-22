{ %opt=-O2 }
{ %cpu=avr }
program tmemberinset;

{ Verify correctness of optimized instructions for testing single members in sets }

{$packset 1}
type
  TMySet = set of (msBit0, msBit1, msBit2, msBit3, msBit4, msBit5, msBit6, msBit7);

var
  mySet: TMySet;

procedure HaltMsg(v: word);
begin
  writeln('ERROR, test failed: ', v);
  Halt(v);
end;

begin
  mySet := [];
  if (msBit0 in mySet) then
    HaltMsg(1);
  if (msBit1 in mySet) then
    HaltMsg(2);
  if (msBit2 in mySet) then
    HaltMsg(3);
  if (msBit3 in mySet) then
    HaltMsg(4);
  if (msBit4 in mySet) then
    HaltMsg(5);
  if (msBit5 in mySet) then
    HaltMsg(6);
  if (msBit6 in mySet) then
    HaltMsg(7);
  if (msBit7 in mySet) then
    HaltMsg(8);

  mySet := [msBit0, msBit1, msBit2, msBit3, msBit4, msBit5, msBit6, msBit7];
  if not(msBit0 in mySet) then
    HaltMsg(9);
  if not(msBit1 in mySet) then
    HaltMsg(10);
  if not(msBit2 in mySet) then
    HaltMsg(11);
  if not(msBit3 in mySet) then
    HaltMsg(12);
  if not(msBit4 in mySet) then
    HaltMsg(13);
  if not(msBit5 in mySet) then
    HaltMsg(14);
  if not(msBit6 in mySet) then
    HaltMsg(15);
  if not(msBit7 in mySet) then
    HaltMsg(16);

  writeln('All member in set tests passed');
end.
