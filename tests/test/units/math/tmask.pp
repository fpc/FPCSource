{ %OPT=-CE }
program fpu;

{$mode delphi}

uses SysUtils,Math;

var
  f1,f2,f3 : double;
  caught: boolean;

{$include tmask.inc}

