{ Class that adopts NSWindowDelegateProtocol, like TTestController1 in UTCObjCClasses }
unit ObjCController;

{$mode objfpc}{$H+}
{$modeswitch objectivec1}

interface

uses
  CocoaAll;

type
  TTestController2 = objcclass(NSWindowController, NSWindowDelegateProtocol)
  public
    function init: id; override;
  end;

implementation

function TTestController2.init: id;

begin
  Result:=inherited init;
end;


end.
