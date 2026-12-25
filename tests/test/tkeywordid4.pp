{ %NORUN }
{ %SKIPCPU=jvm }
{ In Delphi, a reserved word is an identifier behind a variant }
program tkeywordid4;

{$mode delphi}

uses
  Variants;

function GetObject: Variant;
begin
  Result := Null;
end;

var
  V: Variant;
  List: array[0..1] of Variant;
  Get: function: Variant;
begin
  V.End := 3;
  List[1].Type(4);
  GetObject.Object.Unit := V.Begin;
  Get := GetObject;
  Get.End := 5;
end.
