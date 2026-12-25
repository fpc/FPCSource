{ Gives under Kylix:

tw3930a.pp(22) Error: Incompatible types: 'TMyStringList' and 'TStringList'

  FPC accepts this on purpose: a unique type created from a class is a child
  of this class and its constructor returns the unique type, so the result can
  be assigned without a type cast. If the Kylix behaviour is ever needed, it
  could be made dependent on -Sk (cs_load_fpcylix_unit).
}

{$ifdef fpc}
{$mode objfpc}
{$endif}
uses
  Classes;

type
  TMyStringList = type TStringlist;

var
  list : TMyStringList;

begin
  list:=TMyStringList.Create;
end.


