{ %OPT=-O2 }

{ a longword is assigned to an int64 under a condition: if it is false, all bits stay }
function select(a,c : longint;v : int64;d,e,f : longint;small : longword) : int64;noinline;
begin
   if a<c then
     v:=small;
   select:=v;
end;

function selectconst(a,c : longint;v : int64) : int64;noinline;
begin
   if a<c then
     v:=$87654321;
   selectconst:=v;
end;

{ the longword is in a register, and the int64 is a copy of another one }
function selectcopy(a,c : longint;v,x : int64;small : longword;var sum : int64) : int64;noinline;
begin
   if a<c then
     begin
        x:=small;
        v:=x;
     end;
   sum:=x+small;
   selectcopy:=v;
end;

var
   l1,l2 : longint;
   w1,w2 : word;
   b1,b2 : byte;
   b : boolean;
   sum : int64;

begin
   if b then
     w1:=w2;
   if b then
     w1:=w2;
   if b then
     begin
        w1:=w2;
        l1:=l2;
     end;
   if b then
     w1:=w2
   else
     w2:=w1;
   if (select(2,1,$123456789,0,0,0,5)<>$123456789) or (select(1,2,$123456789,0,0,0,5)<>5) then
     halt(1);
   if (selectconst(2,1,$123456789)<>$123456789) or (selectconst(1,2,-1)<>$87654321) then
     halt(2);
   if (selectcopy(2,1,$123456789,$123456789,5,sum)<>$123456789) or (sum<>$12345678e) then
     halt(3);
   if (selectcopy(1,2,$123456789,$123456789,5,sum)<>5) or (sum<>10) then
     halt(4);
   {
   if b then
     begin
        w1:=w2;
        l1:=l2;
        b1:=b2;
     end;
   }
end.
