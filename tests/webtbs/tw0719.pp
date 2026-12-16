uses
  sysutils;

var
  S : string;
  SR : TSearchRec;
  r : longint;
  age :int64;
begin
r:=FindFirst('*.*',faAnyFile,SR);
while r=0 do
  begin
    age:=FileAge(SR.Name);
    if age<>-1 then
      begin
        S:=DateTimeToStr(FileDateToDateTime(age));
        Writeln(SR.Name,' has Date ',S);
      end;
    r:=FindNext(SR);
  end;
FindClose(SR);
end.
