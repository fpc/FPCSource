{ %target=linux,freebsd,openbsd,aix,darwin,netbsd }
uses
  unix;
var
  y,m,d,h,mn,s : word;
begin
  EpochToUniversal(15796372693,y,m,d,h,mn,s);
  if (y<>2470) or (m<>7) or (d<>26) or (h<>9) or (mn<>18) or (s<>13) then
    halt(1);
  // before 1970
  EpochToUniversal(-1,y,m,d,h,mn,s);
  if (y<>1969) or (m<>12) or (d<>31) or (h<>23) or (mn<>59) or (s<>59) then
    halt(2);
  EpochToUniversal(-86400,y,m,d,h,mn,s);
  if (y<>1969) or (m<>12) or (d<>31) or (h<>0) or (mn<>0) or (s<>0) then
    halt(3);
  EpochToLocal(LocalToEpoch(1965,2,3,4,5,6),y,m,d,h,mn,s);
  if (y<>1965) or (m<>2) or (d<>3) or (h<>4) or (mn<>5) or (s<>6) then
    halt(4);
  EpochToLocal(LocalToEpoch(2345,12,12,4,45,49),y,m,d,h,mn,s);
  if (y<>2345) or (m<>12) or (d<>12) or (h<>4) or (mn<>45) or (s<>49) then
    halt(1);
  writeln('ok');
end.
