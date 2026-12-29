{ if the last helper is not visible, the last visible one is the active one }
program thlp49;

{$mode delphi}

type
  TR = record
    v: Integer;
  end;

  TRHelper = record helper for TR
    function Who: Integer;
  end;

  TOuterR = class
  strict private
    type
      TRHelperHidden = record helper for TR
        function Who: Integer;
      end;
  public
    class function Inside: Integer;
  end;

  { the last visible helper is nested as well, and there is an earlier one }
  TS = record
    v: Integer;
  end;

  TSHelper = record helper for TS
    function Who: Integer;
  end;

  TOuterS = class
  public
    type
      TSHelperNested = record helper for TS
        function Who: Integer;
      end;
  strict private
    type
      TSHelperHidden = record helper for TS
        function Who: Integer;
      end;
  public
    class function Inside: Integer;
  end;

function TRHelper.Who: Integer;
begin
  Result := 1;
end;

function TOuterR.TRHelperHidden.Who: Integer;
begin
  Result := 2;
end;

class function TOuterR.Inside: Integer;
var
  r: TR;
begin
  r.v := 0;
  Result := r.Who;
end;

function TSHelper.Who: Integer;
begin
  Result := 1;
end;

function TOuterS.TSHelperNested.Who: Integer;
begin
  Result := 2;
end;

function TOuterS.TSHelperHidden.Who: Integer;
begin
  Result := 3;
end;

class function TOuterS.Inside: Integer;
var
  s: TS;
begin
  s.v := 0;
  Result := s.Who;
end;

var
  r: TR;
  s: TS;
begin
  r.v := 1;
  if r.v <> 1 then
    halt(1);
  if r.Who <> 1 then
    halt(2);
  if TOuterR.Inside <> 2 then
    halt(3);
  s.v := 1;
  if s.Who <> 2 then
    halt(4);
  if TOuterS.Inside <> 3 then
    halt(5);
end.
