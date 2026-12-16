{ %OPT=-gh }

{ heaptrc stays locked while unit finalizations run with threads that still allocate }

program tw42106;

{$mode objfpc}

uses
  {$ifdef unix}cthreads,{$endif}
  uw42106;

begin
  StartWorkers;
end.
