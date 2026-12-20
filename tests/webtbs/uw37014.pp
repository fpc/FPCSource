unit uw37014;

{$mode objfpc}

interface

type
  TOption = (oA, oB, oC);
  TOptions = set of TOption;

  generic TSetGen<T; const U: TOptions> = class
    function Has(aOption: TOption): Boolean;
  end;

  generic TSingleGen<const R: Single> = class
    function Value: Single;
  end;

  generic TDoubleGen<const R: Double> = class
    function Value: Double;
  end;

  generic TExtendedGen<const R: Extended> = class
    function Value: Extended;
  end;

  generic TStrGen<const S: String> = class
    function Value: String;
  end;

implementation

function TSetGen.Has(aOption: TOption): Boolean;

begin
  Result:=aOption in U;
end;


function TSingleGen.Value: Single;

begin
  Result:=R;
end;


function TDoubleGen.Value: Double;

begin
  Result:=R;
end;


function TExtendedGen.Value: Extended;

begin
  Result:=R;
end;


function TStrGen.Value: String;

begin
  Result:=S;
end;


end.
