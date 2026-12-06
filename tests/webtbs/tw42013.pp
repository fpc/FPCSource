program test_system_move;
var S, S2 : String[255];
    k : longword;
begin
  S:=Space(255);
  Move(S,S2,256);  { In the DosBox fast move corrupts memory. The DosBox-X and FreeDos do just fine. }
  for k:=1 to 255 do
    if S2[k]<>' ' then
    begin
      writeln('Error at position ',k,': expected $20, got $',hexstr(byte(S2[k]),2));
      halt(1);
    end;
  writeln('Ok');
end.
