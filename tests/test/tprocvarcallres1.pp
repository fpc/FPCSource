{ an assignment whose right side is a call through a procedural variable that
  returns a procedural value: the call's result is assigned (the compiler used
  to crash looking for a routine behind the call); the method rows count only
  when the method is called for the object it was taken from }
program tprocvarcallres1;

{$mode delphi}
{$modeswitch functionreferences}

type
  TEvt = procedure of object;
  TFnEvt = function: TEvt;
  TPlain = procedure;
  TFnPlain = function: TPlain;
  TRef = reference to procedure;

  TObj = class
    procedure M;
  end;

  THolder = class
  private
    FPlain: TPlain;
  public
    property Plain: TPlain read FPlain write FPlain;
  end;

var
  gObj: TObj;
  gHit: LongInt;

procedure TObj.M;
begin
  { counts only when called for the object GetEvt returned }
  if Self = gObj then
    Inc(gHit, 10);
end;

procedure Plain;
begin
  Inc(gHit);
end;

function GetEvt: TEvt;
begin
  Result := gObj.M;
end;

function GetPlain: TPlain;
begin
  Result := Plain;
end;

procedure Check(aHit, aExpected, aCode: LongInt);
begin
  if aHit <> aExpected then
    begin
      writeln('failed: row ', aCode, ' got ', aHit, ', expected ', aExpected);
      halt(aCode);
    end;
end;

var
  lCode: Pointer;
  lEv: TEvt;
  lPlain: TPlain;
  lRef: TRef;
  lFnEvt: TFnEvt;
  lFnPlain: TFnPlain;
  lHolder: THolder;
begin
  gObj := TObj.Create;
  lHolder := THolder.Create;
  lCode := @GetPlain;
  lFnPlain := GetPlain;
  lFnEvt := GetEvt;

  { a plain procedure type, through a typecast and through a variable }
  gHit := 0;
  lPlain := TFnPlain(lCode)();
  lPlain();
  Check(gHit, 1, 1);
  gHit := 0;
  lPlain := lFnPlain();
  lPlain();
  Check(gHit, 1, 2);

  { the same, written to a property }
  gHit := 0;
  lHolder.Plain := lFnPlain();
  lHolder.Plain();
  Check(gHit, 1, 3);

  { a method pointer, through a variable and through a typecast }
  gHit := 0;
  lEv := lFnEvt();
  lEv();
  Check(gHit, 10, 4);
  lCode := @GetEvt;
  gHit := 0;
  lEv := TFnEvt(lCode)();
  lEv();
  Check(gHit, 10, 5);

  { a plain procedure type and a method pointer assigned to a function
    reference }
  gHit := 0;
  lRef := lFnPlain();
  lRef();
  Check(gHit, 1, 6);
  gHit := 0;
  lRef := lFnEvt();
  lRef();
  Check(gHit, 10, 7);

  lHolder.Free;
  gObj.Free;
  writeln('ok');
end.
