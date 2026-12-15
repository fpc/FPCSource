unit uunion1;

interface

type
  { a record with a variant part does not contain a "single non-composite
    field" for parameter passing, also if it is loaded from a ppu }
  tunionrec = record
    case byte of
      0: (d: double);
  end;

function getd(r: tunionrec): double;

implementation

function getd(r: tunionrec): double;
  begin
    getd:=r.d;
  end;

end.
