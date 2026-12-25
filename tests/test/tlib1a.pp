{ %skiptarget=$nosharedlib,os2 }
{ %opt=-gl -O- win32,win64%-WN darwin%-Xg }
{ %delopt=-XX }
{ %norun }
library tlib1a;
{$goto on}
  procedure p(var a : pointer);
    label
      we;
    begin
    we:
      a:=@we;
    end;

  exports p;

begin
end.
