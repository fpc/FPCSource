unit ugenspecmode2;

{$mode delphi}

interface

uses
  ugenspecmode1;

type
  { its declaration specializes a generic declared in objfpc mode }
  TWrap<T: TObject> = class
  public
    F: TGenFmt<T>;
    function Get: String;
  end;

implementation

function TWrap<T>.Get: String;
begin
  F:=TGenFmt<T>.Create;
  Result:=F.Fmt(1)+F.Fmt('x');
  F.Free;
end;

end.
