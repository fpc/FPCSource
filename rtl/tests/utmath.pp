unit utmath;

{$mode objfpc}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Math;
{$ELSE FPC_DOTTEDUNITS}
uses
  Math;
{$ENDIF FPC_DOTTEDUNITS}

Function TestFMod : TTestString;

Begin
  Result:='';
end;

Begin
  AddTest('TestFMod',@TestFMod,EnsureSuite('Math'));
end.
