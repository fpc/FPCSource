{ a class with a private field, for tinlvar48 }
unit uinlvar48;

{$mode objfpc}

interface

type
  THidden = class
  private
    Secret: longint;
  public
    Size: longint;
    function GetSecret: longint;
  end;

implementation

function THidden.GetSecret: longint;
begin
  Result := Secret;
end;

end.
