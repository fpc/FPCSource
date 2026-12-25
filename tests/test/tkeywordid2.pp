{ %FAIL }
{ %EXPECTMSGS=2003 }
{ behind a variable of a class reference type, Delphi wants the ampersand }
program tkeywordid2;

{$mode delphi}

type
  TWords = class
    class function &Unit: Integer; virtual;
  end;
  TWordsClass = class of TWords;

class function TWords.&Unit: Integer;
begin
  Result := 5;
end;

var
  C: TWordsClass;
begin
  C := TWords;
  WriteLn(C.Unit);
end.
