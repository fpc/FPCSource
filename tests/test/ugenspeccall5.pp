unit ugenspeccall5;

{$mode delphi}

interface

uses
  SysUtils;

procedure Fail<T>(V: T);

implementation

{ the calling convention is given here only, as Delphi mode allows }
procedure Fail<T>(V: T); safecall;
begin
  raise Exception.Create('turned into a result by the safecall wrapper');
end;

end.
