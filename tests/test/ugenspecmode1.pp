unit ugenspecmode1;

{$mode objfpc}{$H+}

interface

type
  { two methods of one name without overload, as this mode allows }
  generic TGenFmt<T: TObject> = class(T)
  public
    function Fmt(a: LongInt): String; virtual;
    function Fmt(const s: String): String; virtual;
  end platform;

implementation

function TGenFmt.Fmt(a: LongInt): String;
begin
  Result:='int';
end;

function TGenFmt.Fmt(const s: String): String;
begin
  Result:='str';
end;

end.
