{ a compiler that knows the inlinevars modeswitch defines FPC_HAS_INLINE_VARS,
  so source can test for it before switching the mode on }
program tinlvar14;

{$mode objfpc}
{$ifndef FPC_HAS_INLINE_VARS}
  {$error FPC_HAS_INLINE_VARS is not defined}
{$endif}
{$modeswitch inlinevars}

begin
  var i: longint := 3;
  if i<>3 then
    halt(1);
  writeln('ok');
end.
