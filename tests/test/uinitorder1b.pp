unit uinitorder1b;

{ used by tinitorder1: uses uinitorder1a, so it is initialized after it and must
  be finalized before it }

interface

implementation

uses
  uinitorder1a;

initialization
  Add('b');
finalization
  Add('B');
end.
