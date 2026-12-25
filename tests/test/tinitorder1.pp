program tinitorder1;

{ units are initialized in dependency order, then InitProc is called, then the
  main program runs, and units are finalized in reverse order; the check is in
  uinitorder1a's finalization }

uses
  uinitorder1a, uinitorder1b;

begin
  Add('M');
end.
