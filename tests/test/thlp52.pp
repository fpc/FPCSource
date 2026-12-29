{ %FAIL }
{ %SCANMESSAGES=3084,3303 }
{ operators that a helper cannot have }
program thlp52;

{$mode delphi}

type
  TRec = record
    v: Integer;
  end;

  TRecHelper = record helper for TRec
    { neither a parameter nor the result is of the extended type }
    class operator Add(a: Integer; b: TObject): Integer; { @msg=3303 }
    class operator Implicit(a: TObject): Integer; { @msg=3303 }
    { the initialization of a record is a part of its declaration }
    class operator Initialize(var a: TRec); { @msg=3084 }
    class operator Finalize(var a: TRec); { @msg=3084 }
  end;

begin
end.