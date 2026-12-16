{ %TARGET=linux,win32,win64,darwin }
{ A reserve of 3 entries: every raise pattern while allocations return nil from a manager without TryGetMem. }
program texcres4;

{$mode objfpc}

uses
  SysUtils, uexcres;

const
  cMode = fmNil;
  cWithTryGetMem = False;

{$i iexcres.inc}
