{ %OPT=-O2 }
{ Helper calls inserted by the code generator (here fpc_intf_incr_ref for an
  interface value parameter, which calls _AddRef) must be treated as
  clobbering the volatile floating point/vector registers, so a parameter
  that is still in its incoming register is preserved across them. }
program tw41182a;

{$mode objfpc}

type
  TClobber = class(TInterfacedObject, IInterface)
    function _AddRef: longint; {$ifdef windows}stdcall{$else}cdecl{$endif}; reintroduce;
  end;

var
  Seed: double = 3.0;
  Sink: double;
  AddRefs: longint = 0;

function TClobber._AddRef: longint; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  { floating point work overwrites the argument registers }
  Sink := Seed * 7.0 + 1.0;
  Inc(AddRefs);
  Result := inherited _AddRef;
end;

procedure SetDouble(p: PDouble; const a: double);
begin
  p^ := a;
end;

procedure SetSingle(p: PSingle; const a: single);
begin
  p^ := a;
end;

procedure PassDouble(p: PDouble; i: IInterface; const a: double);
begin
  SetDouble(p, a);
end;

procedure PassSingle(p: PSingle; i: IInterface; const a: single);
begin
  SetSingle(p, a);
end;

var
  i: IInterface;
  d: double;
  s: single;
begin
  i := TClobber.Create;
  AddRefs := 0;
  d := 0;
  PassDouble(@d, i, 10000.0);
  if d <> 10000.0 then
    begin
      WriteLn('PassDouble: ', d);
      Halt(1);
    end;
  s := 0;
  PassSingle(@s, i, 10000.0);
  if s <> 10000.0 then
    begin
      WriteLn('PassSingle: ', s);
      Halt(2);
    end;
  if AddRefs <> 2 then
    begin
      WriteLn('AddRefs: ', AddRefs);
      Halt(3);
    end;
  WriteLn('ok');
end.
