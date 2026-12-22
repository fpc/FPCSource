{ inline variables of sibling blocks, of one name and two types, used by anonymous functions
  that stay nested routines (assigned to an "is nested" procedure variable): each function
  reaches its own variable through the parent frame. On the targets that reach a parent's
  variables through a record (JVM, and any target of an LLVM-based compiler) each of them
  needs its own field there }
program tinlvar12;

{$mode objfpc}
{$modeswitch nestedprocvars}
{$modeswitch anonymousfunctions}
{$modeswitch inlinevars}

type
  TNested = procedure is nested;
  TTracked = class(TInterfacedObject)
    constructor Create;
    destructor Destroy; override;
  end;

var
  Live: Longint;

constructor TTracked.Create;
begin
  inherited Create;
  Inc(Live);
end;

destructor TTracked.Destroy;
begin
  Dec(Live);
  inherited Destroy;
end;

procedure Run;
var
  P: TNested;
begin
  { a managed one is released at the end of its block }
  begin
    var I: IInterface;
    P := procedure begin I := TTracked.Create end;
    P();
    if Live <> 1 then
      Halt(3);
  end;
  if Live <> 0 then
    Halt(4);
  begin
    var X: Integer := 5;
    P := procedure begin X := X + 1 end;
    P();
    if X <> 6 then
      Halt(1);
  end;
  begin
    var X: string := 'abc';
    P := procedure begin X := X + 'd' end;
    P();
    if X <> 'abcd' then
      Halt(2);
  end;
end;

begin
  Run;
end.
