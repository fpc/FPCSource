{ a class specialized from a generic declared in another mode follows the
  generic's mode: here two methods of one name without overload }
program tgenspecmode1;

{$mode delphi}

uses
  ugenspecmode1;

type
  TSpec = TGenFmt<TObject>;

  TFmt = class(TGenFmt<TObject>)
  public
    function Fmt(a: LongInt): String; overload; override;
  end;

function TFmt.Fmt(a: LongInt): String;
begin
  Result:='mine';
end;

var
  s: TSpec;
begin
  s:=TSpec.Create;
  if s.Fmt(1)<>'int' then
    halt(1);
  if s.Fmt('x')<>'str' then
    halt(2);
  s.Free;
  s:=TFmt.Create;
  if s.Fmt(1)<>'mine' then
    halt(3);
  if s.Fmt('x')<>'str' then
    halt(4);
  s.Free;
end.
