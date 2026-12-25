unit utcImagelist;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testutils, testregistry, system.imagelist;

type

  { TMyImageList }

  TMyImageList = class(TBaseImageList)
  private
    FDidChange: Boolean;
  protected
    procedure DoChange; override;
    function GetCount: Integer; override;
    Property DidChange : Boolean Read FDidChange;
    property LinkCount;
    property Links;
  public
    procedure AddLink(aLink: TImageLink);
    procedure DeleteLink(aLink: TImageLink);
    function LinkContains(aLink: TImageLink): Boolean;
    function LinkContains(aLink: TImageLink; aStartIndex: Integer): Boolean;
  end;

  { TMyLinkOwner }

  // Takes its link out of a list that is freed, as controls do.
  TMyLinkOwner = class(TComponent)
  private
    FLink: TImageLink;
    FNewLink: TImageLink;
    FNotified: Integer;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  end;

  { TestBaseImageList }

  TestBaseImageList= class(TTestCase)
  private
    FLink1: TImageLink;
    FLink2: TImageLink;
    FList1: TBaseImageList;
    FList2: TBaseImageList;
    FLink1Change : TObject;
    FLink1Changes : Integer;
    procedure FreeLink1;
    procedure FreeLink2;
    procedure Link1Changed(Sender: TObject);
    procedure Link2ChangedFreeLink1(Sender: TObject);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    Property List1 : TBaseImageList Read FList1;
    Property List2 : TBaseImageList Read FList2;
    Property Link1 : TImageLink Read FLink1;
    Property Link2 : TImageLink Read FLink2;
  published
    procedure TestHookUp;
    procedure TestSetLink;
    procedure TestChangeLink;
    procedure TestSetLinkIgnoreChange;
    procedure TestFreeList;
    procedure TestFreeListChange;
    procedure TestFreeListIgnoreImages;
    procedure TestFreeListFreesLink;
    procedure TestFreeListNotification;
    procedure TestAddLinkTwice;
    procedure TestAddLinkOtherList;
    procedure TestLinkContains;
    procedure TestFreeLink;
    procedure TestSetImageIndex;
  end;

implementation

{ TMyImageList }

procedure TMyImageList.DoChange;
begin
  FDidchange:=True;
end;

function TMyImageList.GetCount: Integer;
begin
  Result:=0;
end;

procedure TMyImageList.AddLink(aLink: TImageLink);
begin
  inherited AddLink(aLink);
end;

procedure TMyImageList.DeleteLink(aLink: TImageLink);
begin
  inherited DeleteLink(aLink);
end;

function TMyImageList.LinkContains(aLink: TImageLink): Boolean;
begin
  Result:=inherited LinkContains(aLink);
end;

function TMyImageList.LinkContains(aLink: TImageLink; aStartIndex: Integer): Boolean;
begin
  Result:=inherited LinkContains(aLink,aStartIndex);
end;

{ TMyLinkOwner }

procedure TMyLinkOwner.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent,Operation);
  if (Operation=opRemove) and (AComponent is TMyImageList) then
    begin
    Inc(FNotified);
    TMyImageList(AComponent).DeleteLink(FLink);
    if Assigned(FNewLink) then
      FNewLink.Images:=TMyImageList(AComponent);
    end;
end;

{ TestBaseImageList }

procedure TestBaseImageList.TestHookUp;

begin
  AssertNull('No change in link 1',FLink1Change);
  AssertNotNull('Link 1',Link1);
  AssertNotNull('Link 2',Link2);
  AssertNotNull('List 1',List1);
  AssertNotNull('List 2',List1);
end;

procedure TestBaseImageList.TestSetLink;
begin
  Link1.Images:=List1;
  AssertSame('Assigned link 1', List1,Link1.Images);
  AssertEquals('Count list 1', 1, TMyImageList(List1).LinkCount);
  AssertFalse('changed list 1', TMyImageList(List1).DidChange);
  AssertSame('Link 1 changed',List1,FLink1Change);
  Link2.Images:=List2;
  AssertSame('Assigned link 2', List2,Link2.Images);
  AssertEquals('Count list 2', 1, TMyImageList(List2).LinkCount);
  AssertFalse('changed list 2', TMyImageList(List2).DidChange);
end;

procedure TestBaseImageList.TestChangeLink;
begin
  Link1.Images:=List1;
  AssertSame('Assigned link 1', List1,Link1.Images);
  AssertEquals('Count list 1', 1, TMyImageList(List1).LinkCount);
  AssertFalse('changed list 1', TMyImageList(List1).DidChange);
  Link2.Images:=List2;
  AssertSame('Assigned link 2', List2,Link2.Images);
  AssertEquals('Count list 2', 1, TMyImageList(List2).LinkCount);
  AssertFalse('changed list 2', TMyImageList(List2).DidChange);
  Link2.Images:=List1;
  AssertSame('Assigned link 1', List1,Link1.Images);
  AssertEquals('Count list 1', 2, TMyImageList(List1).LinkCount);
  AssertFalse('changed list 1', TMyImageList(List1).DidChange);
  AssertEquals('Count list 2', 0, TMyImageList(List2).LinkCount);
  AssertFalse('changed list 2', TMyImageList(List2).DidChange);
end;

procedure TestBaseImageList.TestSetLinkIgnoreChange;
begin
  Link1.IgnoreImages:=True;
  Link1.Images:=List1;
  AssertSame('Assigned link 1', List1,Link1.Images);
  AssertEquals('Count list 1', 1, TMyImageList(List1).LinkCount);
  AssertFalse('changed list 1', TMyImageList(List1).DidChange);
  AssertNull('Link 1 not changed',FLink1Change);
end;

procedure TestBaseImageList.TestFreeList;
begin
  Link1.Images:=List1;
  Link2.Images:=List1;
  FreeAndNil(Flist1);
  AssertNull('Link 1 no images',Link1.Images);
  AssertNull('Link 2 no images',Link2.Images);
end;

procedure TestBaseImageList.TestFreeListChange;
begin
  Link1.Images:=List1;
  FLink1Changes:=0;
  FreeAndNil(FList1);
  AssertEquals('Link 1 changed',1,FLink1Changes);
  AssertNull('No list any more',FLink1Change);
end;

procedure TestBaseImageList.TestFreeListIgnoreImages;
begin
  Link1.Images:=List1;
  Link1.IgnoreImages:=True;
  FLink1Changes:=0;
  FreeAndNil(FList1);
  AssertEquals('Link 1 not changed',0,FLink1Changes);
  AssertNull('Link 1 no images',Link1.Images);
end;

procedure TestBaseImageList.TestFreeListFreesLink;
begin
  Link1.Images:=List1;
  Link2.Images:=List1;
  Link2.OnChange:=@Link2ChangedFreeLink1;
  FreeAndNil(FList1);
  AssertNull('Link 1 freed',Link1);
  AssertNull('Link 2 no images',Link2.Images);
end;

procedure TestBaseImageList.TestFreeListNotification;
var
  lOwner: TMyLinkOwner;
begin
  lOwner:=TMyLinkOwner.Create(Nil);
  try
    lOwner.FLink:=Link1;
    lOwner.FNewLink:=Link2;
    TMyImageList(List1).AddLink(Link1);
    List1.FreeNotification(lOwner);
    FreeAndNil(FList1);
    AssertEquals('Notified',1,lOwner.FNotified);
    AssertNull('Link 1 no images',Link1.Images);
    AssertNull('Link 2 no images',Link2.Images);
  finally
    lOwner.Free;
  end;
end;

procedure TestBaseImageList.TestAddLinkTwice;
begin
  TMyImageList(List1).AddLink(Link1);
  AssertSame('Link 1 images',List1,Link1.Images);
  TMyImageList(List1).AddLink(Link1);
  AssertEquals('Count',1,TMyImageList(List1).LinkCount);
  TMyImageList(List1).DeleteLink(Link1);
  AssertEquals('Count after delete',0,TMyImageList(List1).LinkCount);
end;

procedure TestBaseImageList.TestAddLinkOtherList;
begin
  Link1.Images:=List1;
  TMyImageList(List2).AddLink(Link1);
  AssertSame('Moved',List2,Link1.Images);
  AssertEquals('Count list 1',0,TMyImageList(List1).LinkCount);
  AssertEquals('Count list 2',1,TMyImageList(List2).LinkCount);
  // not in this list
  TMyImageList(List1).DeleteLink(Link1);
  AssertSame('Still in list 2',List2,Link1.Images);
  FreeLink1;
  AssertEquals('Count list 2 after free',0,TMyImageList(List2).LinkCount);
end;

procedure TestBaseImageList.TestLinkContains;
begin
  AssertFalse('Empty',TMyImageList(List1).LinkContains(Link1));
  Link1.Images:=List1;
  Link2.Images:=List1;
  AssertTrue('Link 1',TMyImageList(List1).LinkContains(Link1));
  AssertTrue('Link 2',TMyImageList(List1).LinkContains(Link2));
  AssertTrue('Link 1, index 0',TMyImageList(List1).LinkContains(Link1,0));
  AssertTrue('Link 1, index 1',TMyImageList(List1).LinkContains(Link1,1));
  AssertTrue('Link 2, index 0',TMyImageList(List1).LinkContains(Link2,0));
  AssertTrue('Link 2, index 5',TMyImageList(List1).LinkContains(Link2,5));
  Link1.Images:=Nil;
  AssertFalse('Link 1 removed',TMyImageList(List1).LinkContains(Link1));
  AssertFalse('Link 1 removed, index 0',TMyImageList(List1).LinkContains(Link1,0));
end;

procedure TestBaseImageList.TestFreeLink;
begin
  Link1.Images:=List1;
  Link2.Images:=List1;
  FreeLink1;
  AssertEquals('Link 1 image count',1,TMyImageList(List1).LinkCount);
end;

procedure TestBaseImageList.TestSetImageIndex;
begin
  Link1.Images:=List1;
  Link1.ImageIndex:=1;
  AssertSame('Changed',List1,FLink1Change);
  FLink1Change:=Nil;
  Link1.ImageIndex:=1;
  AssertNull('Not Changed',FLink1Change);
  Link1.IgnoreIndex:=True;
  Link1.ImageIndex:=2;
  AssertNull('Not Changed',FLink1Change);
end;

procedure TestBaseImageList.SetUp;
begin
  FList1:=TMyImageList.Create(Nil);
  FList2:=TMyImageList.Create(Nil);
  FLink1:=TImageLink.Create;
  FLink1.OnChange:=@Link1Changed;
  FLink2:=TImageLink.Create;
  FLink1Change:=Nil;
end;

procedure TestBaseImageList.FreeLink1;

begin
  FreeAndNil(FLink1);
end;

procedure TestBaseImageList.FreeLink2;

begin
  FreeAndNil(FLink2);
end;

procedure TestBaseImageList.Link1Changed(Sender: TObject);
begin
  FLink1Change:=Sender;
  Inc(FLink1Changes);
end;

procedure TestBaseImageList.Link2ChangedFreeLink1(Sender: TObject);
begin
  FreeLink1;
end;

procedure TestBaseImageList.TearDown;
begin
  FreeLink1;
  FreeLink2;
  FreeAndNil(FList1);
  FreeAndNil(FList2);
  inherited TearDown;
end;


initialization

  RegisterTest(TestBaseImageList);
end.

