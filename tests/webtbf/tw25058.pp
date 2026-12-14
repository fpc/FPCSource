{ %FAIL }
{ %OPT=-Sew }

{ a published section in a class compiled without $M+ produces a warning }
program tw25058;

{$mode objfpc}

type
  TTest = class
  private
    FValue: Integer;
  published
    property Value: Integer read FValue write FValue;
  end;

begin
end.
