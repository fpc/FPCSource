unit uinitorder1a;

{ used by tinitorder1: records the order of initialization, InitProc, the main
  program and finalization, and checks it when it is finalized itself, last }

interface

procedure Add(c: char);

implementation

var
  Log: shortstring;
  OldInitProc: CodePointer;

procedure Add(c: char);
begin
  Log:=Log+c;
end;

procedure MyInitProc;
begin
  Add('P');
  if assigned(OldInitProc) then
    TProcedure(OldInitProc)();
end;

initialization
  Log:='';
  Add('a');
  OldInitProc:=InitProc;
  InitProc:=@MyInitProc;
finalization
  Add('A');
  { a: this unit, b: uinitorder1b, P: InitProc after every unit, M: the main
    program, then finalization in the reverse order of initialization }
  if Log<>'abPMBA' then
    ExitCode:=1;
end.
