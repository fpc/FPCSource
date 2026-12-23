{
  Tests ap_get_module_config and ap_set_module_config of the httpd unit.
  Build smartlinked (-CX -XX) to run without the Apache libraries.
}
program tmodcfg;

{$mode objfpc}{$H+}

uses
  httpd;

var
  lVec: array[0..7] of Pointer;
  lMod: module;
  lData1, lData2: Integer;
  lErrors, lIdx: Integer;

// Reports aMsg and counts an error when aCond is false.
procedure Check(aCond: Boolean; const aMsg: string);

begin
  if not aCond then
    begin
    Writeln('FAIL: ', aMsg);
    Inc(lErrors);
    end;
end;


begin
  lErrors := 0;
  for lIdx := Low(lVec) to High(lVec) do
    lVec[lIdx] := nil;
  FillChar(lMod, SizeOf(lMod), 0);
  lMod.module_index := 5;
  ap_set_module_config(Pap_conf_vector_t(@lVec[0]), @lMod, Pap_conf_vector_t(@lData1));
  Check(lVec[5] = @lData1, 'ap_set_module_config stores in slot module_index');
  for lIdx := Low(lVec) to High(lVec) do
    if lIdx <> 5 then
      Check(lVec[lIdx] = nil, 'ap_set_module_config leaves the other slots alone');
  Check(Pointer(ap_get_module_config(Pap_conf_vector_t(@lVec[0]), @lMod)) = @lData1,
    'ap_get_module_config returns the stored config pointer');
  lMod.module_index := 2;
  lVec[2] := @lData2;
  Check(Pointer(ap_get_module_config(Pap_conf_vector_t(@lVec[0]), @lMod)) = @lData2,
    'ap_get_module_config reads slot module_index');
  if lErrors = 0 then
    Writeln('OK')
  else
    Halt(1);
end.
