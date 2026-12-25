{ %FAIL }
{ %EXPECTMSGS=2003 }
{ behind a record, Delphi wants the ampersand }
program tkeywordid3;

{$mode delphi}

var
  R: record
    &Type: Integer;
  end;
begin
  R.Type := 3;
end.
