{ %TARGET=linux,win32,win64,darwin }
{ A reserve of 3 entries: every raise pattern while allocations return nil and TryGetMem returns nil. }
program texcres2;

{$mode objfpc}

uses
  SysUtils, uexcres;

const
  cMode = fmNil;
  cWithTryGetMem = True;

{$i iexcres.inc}
