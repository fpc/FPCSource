unit uanonfunc78a;

{$mode objfpc}

interface

implementation

{$ifndef FPC_INIT_FINAL_UNITS_BY_CALLS}
{ these targets only run the finalization of the units that are initialized, so
  call the one of the other unit directly }
procedure finalize_other; external name 'FINALIZE$_$UANONFUNC78B';
{$endif}

initialization
{$ifndef FPC_INIT_FINAL_UNITS_BY_CALLS}
  finalize_other;
{$endif}
  { uanonfunc78b is not initialized yet }
  halt(0);
end.
