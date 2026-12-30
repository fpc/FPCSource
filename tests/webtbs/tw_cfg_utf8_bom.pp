{ %OPT=@webtbs/tw_cfg_utf8_bom.cfg }
program tw_cfg_utf8_bom;
begin
{$ifndef BOMOK}
  {$fatal -dBOMOK from UTF-8 BOM config file was not applied}
{$endif}
end.
