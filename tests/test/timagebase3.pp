{ %target=win32 }
{ %fail }
{ %EXPECTMSGS=4109 }

{ the IMAGEBASE directive refuses a base a 32-bit target cannot hold, as the
  -WB option does }
program timagebase3;

{$IMAGEBASE $140000000}

begin
end.
