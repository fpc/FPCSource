{
    Dynamic set

    Copyright (c) 2007-2026 by Florian Klaempfl

    This program is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program; if not, write to the Free Software
    Foundation, Inc., 675 Mass Ave, Cambridge, MA 02139, USA.

 ****************************************************************************
}
unit cdynset;

{$i fpcdefs.inc}
{$modeswitch advancedrecords}

  interface

    type
      { Some parties (such as tconstsym.value) assume sizeof(TDynSet) = sizeof(pointer).
        Some parties also initialize TDynSet by assigning nil. }
      PDynSet = ^TDynSet;
      TDynSet = record
        procedure Clear; inline;
        function IsEmpty: boolean; inline;
        class function Empty: TDynSet; static; inline; { .Clear is preferred, but := Empty avoids warnings when initializing local variables. }
        procedure MoveFrom(var b: TDynSet); { Destructive equivalent to self := b; would be less important with COW. }

        procedure Include(e: integer);
        procedure IncludeSet(const s: TDynSet);
        procedure Exclude(e: integer);
        procedure ExcludeSet(const s: TDynSet);
        class operator in(e: integer; const s: TDynSet): boolean;
        procedure Union(const s2: TDynSet; out r: TDynSet);
        class operator +(const a, b: TDynSet): TDynSet; inline;
        procedure Intersect(const s2: TDynSet; out r: TDynSet);
        class operator *(const a, b: TDynSet): TDynSet; inline;
        procedure Diff(const s2: TDynSet; out r: TDynSet);
        class operator -(const a, b: TDynSet): TDynSet; inline;
        procedure SymDiff(const s2: TDynSet; out r: TDynSet);
        class operator ><(const a, b: TDynSet): TDynSet; inline;
        class operator =(const a, b: TDynSet): boolean;
        class operator <=(const a, b: TDynSet): boolean;
        function GetCount: SizeInt; { Get the last index set + 1, or 0 for empty set. }
        procedure ShiftDown(by: SizeUint);
        function PopCount: SizeUint;
        procedure Print(var f: text);

        function GetByte(id: SizeUint): byte; { id-th byte in host order. }
        function GetCardinal: cardinal; { first 4 bytes in host order. }
        procedure GetBytes(out a: array of byte);
        procedure SetBytes(const a: array of byte);

        class operator Initialize(var self: TDynSet);
        class operator Finalize(var self: TDynSet);
        class operator Copy(constref b: TDynSet; var self: TDynSet);
        class operator AddRef(var self: TDynSet);

      private type
        PDynamic = ^TDynamic;
        TDynamic = record
          n: SizeUint; { In bits; divisible by BaseBits. }
          data: array[0 .. 0] of PtrUint;
          function ZeroedStartingFromCell(c: SizeUint): boolean;
          procedure ShiftDownUnaligned(by: SizeUint);
        end;

      const
        BaseBits = bitsizeof(PtrUint);
        StaticTag = 1 shl 0;
        StaticShift = 1;

        procedure Resize(n: SizeUint); { Careful: occasionally assumed to work like “ResizeAndForceToBeDynamic”, so it can’t leave the set static. }
        procedure SetCopyFromDyn(d: PDynamic); { Overwrites tagged/dyn without checking. }
        class function IsSubset(a, b: PPtrUint; n: SizeUint): boolean; static;

      var
        { If tagged and StaticTag <> 0, tagged shr StaticShift is the static set with bitsizeof(PtrUint) - 1 bits.
          If tagged = 0, set is empty (this explicitly supports initializing TDynSet from garbage with TDynSet(x) := nil).
          If tagged and StaticTag = 0, set data is dyn. }
      case uint32 of
        0: (tagged: PtrUint);
        1: (dyn: PDynamic);
      end;

  implementation

    uses
      cutils;

    procedure TDynSet.Clear;
      begin
        if tagged and StaticTag=0 then
          FreeMem(dyn); { dyn = nil is ok. }
        tagged:=StaticTag;
      end;


    function TDynSet.IsEmpty: boolean;
      begin
        result:=(tagged=StaticTag) or (tagged and StaticTag=0) and ((tagged=0) or dyn^.ZeroedStartingFromCell(0));
      end;


    class function TDynSet.Empty: TDynSet;
      begin
        PDynSet(@result)^.Clear;
      end;


    procedure TDynSet.MoveFrom(var b: TDynSet);
      begin
        if tagged and StaticTag=0 then
          FreeMem(dyn);
        tagged:=b.tagged;
        b.tagged:=StaticTag;
      end;


    procedure TDynSet.Include(e: integer);
      begin
        if ((tagged and StaticTag<>0) or (tagged=0)) and (cardinal(e)<BaseBits-StaticShift) then
          begin
            { self is static and e fits. }
            tagged:=tagged or StaticTag or PtrUint(1 shl StaticShift) shl cardinal(e);
            exit;
          end;
        { self is static and the previous check was not met, which means e does not fit and self must be made dynamic; or self is dynamic and e does not fit. }
        if (tagged and StaticTag<>0) or (tagged=0) or (cardinal(e)>=cardinal(dyn^.n)) then
          begin
            if e<0 then { the function is designed to reach this on e < 0 due to cardinal() casts. }
              internalerrorproc(2026112901);
            Resize(1+cardinal(e));
          end;
        PPtrUint(dyn^.data)[cardinal(e) div BaseBits]:=
          PPtrUint(dyn^.data)[cardinal(e) div BaseBits] or PtrUint(1) shl (cardinal(e) mod BaseBits);
      end;


    procedure TDynSet.IncludeSet(const s: TDynSet);
      var
        i : SizeInt;
      begin
        if s.tagged=0 then { Check this right away. }
          exit;
        if (tagged and StaticTag<>0) or (tagged=0) then
          begin
            if s.tagged and StaticTag<>0 then
              begin
                { Both are static. }
                tagged:=tagged or s.tagged;
                exit;
              end;
            { self is static, s is dynamic: resize to s. }
            Resize(s.dyn^.n);
          end;
        { self is dynamic. }
        if s.tagged and StaticTag<>0 then
          begin
            { s is static: combine with the first cell. }
            dyn^.data[0]:=dyn^.data[0] or s.tagged shr StaticShift;
            exit;
          end;
        if dyn^.n<s.dyn^.n then
          Resize(s.dyn^.n);
        for i:=0 to SizeInt(s.dyn^.n div BaseBits)-1 do
          PPtrUint(dyn^.data)[i]:=PPtrUint(dyn^.data)[i] or PPtrUint(s.dyn^.data)[i];
      end;


    procedure TDynSet.Exclude(e: integer);
      begin
        if (tagged and StaticTag<>0) or (tagged=0) then
          begin
            if cardinal(e)<BaseBits-StaticShift then
              { self is static and e fits. }
              tagged:=tagged and PtrUint(not (PtrUint(1 shl StaticShift) shl e));
            exit; { if self is static and e doesn’t fit, simply nothing to do. }
          end;
        if cardinal(e)<dyn^.n then
          PPtrUint(dyn^.data)[cardinal(e) div BaseBits]:=
            PPtrUint(dyn^.data)[cardinal(e) div BaseBits] and PtrUint(not (PtrUint(1) shl (cardinal(e) mod BaseBits)));
      end;


    procedure TDynSet.ExcludeSet(const s: TDynSet);
      var
        i : SizeInt;
      begin
        if s.tagged=0 then { Check this right away. }
          exit;
        if (tagged and StaticTag<>0) or (tagged=0) then
          begin
            if s.tagged and StaticTag<>0 then
              { Both are static. }
              tagged:=tagged and not s.tagged or StaticTag { Careful with StaticTag :D }
            else
              { self is static, s is dynamic: exclude the first cell. }
              tagged:=tagged and not (s.dyn^.data[0] shl StaticShift);
            exit;
          end;
        { self is dynamic. }
        if s.tagged and StaticTag<>0 then
          begin
            { s is static: combine with the first cell. }
            dyn^.data[0]:=dyn^.data[0] and not (s.tagged shr StaticShift);
            exit;
          end;
        { s is dynamic. }
        for i:=0 to SizeInt(SizeUint(min(SizeInt(dyn^.n),SizeInt(s.dyn^.n))) div BaseBits)-1 do
          PPtrUint(dyn^.data)[i]:=PPtrUint(dyn^.data)[i] and not PPtrUint(s.dyn^.data)[i];
      end;


    class operator TDynSet.in(e: integer; const s: TDynSet): boolean;
      begin
        if (s.tagged and StaticTag<>0) or (s.tagged=0) then
          result:=(cardinal(e)<BaseBits-StaticShift) and boolean(s.tagged shr (e+StaticShift) and 1)
        else
          result:=(cardinal(e)<s.dyn^.n) and boolean(PPtrUint(s.dyn^.data)[cardinal(e) div BaseBits] shr (cardinal(e) mod BaseBits) and 1);
      end;


    procedure TDynSet.Union(const s2: TDynSet; out r: TDynSet);
      begin
        r:=self;
        r.IncludeSet(s2);
      end;


    class operator TDynSet.+(const a, b: TDynSet): TDynSet;
      begin
        a.Union(b,result);
      end;


    procedure TDynSet.Intersect(const s2: TDynSet; out r: TDynSet);
      var
        selfminuss2: TDynSet;
      begin
        { Function is rarely used so don’t bother with optimality for now... }
        self.Diff(s2,selfminuss2);
        self.Diff(selfminuss2,r);
      end;


    class operator TDynSet.*(const a, b: TDynSet): TDynSet;
      begin
        a.Intersect(b,result);
      end;


    procedure TDynSet.Diff(const s2: TDynSet; out r: TDynSet);
      begin
        { Fast path for all static, can be removed completely. Note in case of “var r” r must be tested for StaticFlag too, or cleared (“out r” automatically clears r). }
        if tagged and s2.tagged and StaticTag<>0 then { tagged = 0 is ignored for simplicity... }
          begin
            r.tagged:=tagged and not s2.tagged or StaticTag; { Careful with StaticTag :D }
            exit;
          end;
        r:=self;
        r.ExcludeSet(s2);
      end;


    class operator TDynSet.-(const a, b: TDynSet): TDynSet;
      begin
        a.Diff(b,result);
      end;


    procedure TDynSet.SymDiff(const s2: TDynSet; out r: TDynSet);
      var
        selfminuss2, s2minusself: TDynSet;
      begin
        { Rarely used so... }
        self.Diff(s2,selfminuss2);
        s2.Diff(self,s2minusself);
        selfminuss2.Union(s2minusself,r);
      end;


    class operator TDynSet.><(const a, b: TDynSet): TDynSet;
      begin
        a.SymDiff(b,result);
      end;


    class operator TDynSet.=(const a, b: TDynSet): boolean;
      begin
        if (a.tagged and StaticTag<>0) or (a.tagged=0) then
          if (b.tagged and StaticTag<>0) or (b.tagged=0) then
            result:=(a.tagged xor b.tagged) shr StaticShift=0
          else
            result:=(a.tagged shr StaticShift=b.dyn^.data[0]) and b.dyn^.ZeroedStartingFromCell(1)
        else
          if (b.tagged and StaticTag<>0) or (b.tagged=0) then
            result:=(a.dyn^.data[0]=b.tagged shr StaticShift) and a.dyn^.ZeroedStartingFromCell(1)
          else
            if a.dyn^.n<=b.dyn^.n then
              result:=(CompareByte(a.dyn^.data[0],b.dyn^.data[0],a.dyn^.n div bitsizeof(byte))=0) and b.dyn^.ZeroedStartingFromCell(a.dyn^.n div BaseBits)
            else
              result:=(CompareByte(a.dyn^.data[0],b.dyn^.data[0],b.dyn^.n div bitsizeof(byte))=0) and a.dyn^.ZeroedStartingFromCell(b.dyn^.n div BaseBits);
      end;


    class operator TDynSet.<=(const a, b: TDynSet): boolean;
      begin
        if (a.tagged and StaticTag<>0) or (a.tagged=0) then
          if (b.tagged and StaticTag<>0) or (b.tagged=0) then
            result:=a.tagged and not b.tagged shr StaticShift=0
          else
            result:=a.tagged shr StaticShift and not b.dyn^.data[0]=0
        else
          if (b.tagged and StaticTag<>0) or (b.tagged=0) then
            result:=(a.dyn^.data[0] and not (b.tagged shr StaticShift)=0) and a.dyn^.ZeroedStartingFromCell(1)
          else
            if a.dyn^.n<=b.dyn^.n then
              result:=IsSubset(PPtrUint(a.dyn^.data),PPtrUint(b.dyn^.data),a.dyn^.n div BaseBits)
            else
              result:=IsSubset(PPtrUint(a.dyn^.data),PPtrUint(b.dyn^.data),b.dyn^.n div BaseBits) and a.dyn^.ZeroedStartingFromCell(b.dyn^.n div BaseBits);
      end;


    function TDynSet.GetCount : SizeInt;
      begin
        if (tagged and StaticTag<>0) or (tagged=0) then
          result:={$if sizeof(PtrUint)>4}BsrQWord{$else}BsrDWord{$endif}(tagged or StaticTag) { Assuming StaticTag = 1 and no other tags, automatically gives the correct count. }
        else
          begin
            result:=dyn^.n;
            repeat
              dec(result,BaseBits);
            until (result=0) or (PPtrUint(dyn^.data)[SizeUint(result) div BaseBits]<>0);
            if PPtrUint(dyn^.data)[SizeUint(result) div BaseBits]<>0 then
              inc(result,1+{$if sizeof(PtrUint)>4}BsrQWord{$else}BsrDWord{$endif}(PPtrUint(dyn^.data)[SizeUint(result) div BaseBits]));
          end;
      end;


    procedure TDynSet.ShiftDown(by: SizeUint);
      begin
        if (tagged and StaticTag<>0) or (tagged=0) then
          begin
            if by<BaseBits-StaticShift then
              tagged:=tagged shr by or StaticTag
            else
              tagged:=StaticTag;
            exit;
          end;
        if by>=dyn^.n then
          begin
            Clear;
            exit;
          end;
        if by mod BaseBits=0 then
          begin
            if by=0 then
              exit;
            Move(PPtrUint(dyn^.data)[by div BaseBits],PPtrUint(dyn^.data)[0],SizeUint(dyn^.n-by) div bitsizeof(byte));
            FillChar(PPtrUint(dyn^.data)[SizeUint(dyn^.n-by) div BaseBits],by div bitsizeof(byte),0);
            exit;
          end;
        dyn^.ShiftDownUnaligned(by);
      end;


    function TDynSet.PopCount: SizeUint;
      var
        i: SizeInt;
      begin
        if (tagged and StaticTag<>0) or (tagged=0) then
          exit(PopCnt(tagged shr StaticShift));
        result:=0;
        for i:=0 to SizeInt(dyn^.n div BaseBits)-1 do
          inc(result,PopCnt(PPtrUint(dyn^.data)[i]));
      end;


    procedure TDynSet.Print(var f: text);
      var
        i : integer;
        first : boolean;
      begin
        first:=true;
        for i:=0 to GetCount-1 do
          if i in self then
            begin
              if not(first) then
                write(f,',');
              write(f,i);
              first:=false;
            end;
      end;


    { These functions pretend that TDynSet on big-endian hosts has big-endian order of bits.
      Big-endian order of bits could actually be used instead of reverse_*, but that would require more $ifdefs in other functions. }
    function TDynSet.GetByte(id: SizeUint): byte;
      begin
        result:=0;
        if (tagged and StaticTag<>0) or (tagged=0) then
          begin
            if id<sizeof(PtrUint) then
              result:={$ifdef ENDIAN_BIG}reverse_byte{$endif}(tagged shr (StaticShift+8*id) and $FF);
            exit;
          end;
        id:=id*8; { convert to bits }
        if id<dyn^.n then
          result:={$ifdef ENDIAN_BIG}reverse_byte{$endif}(PPtrUint(dyn^.data)[id div bitsizeof(PtrUint)] shr (id mod bitsizeof(PtrUint)) and $FF);
      end;


    function TDynSet.GetCardinal: cardinal;
      begin
        if (tagged and StaticTag<>0) or (tagged=0) then
          exit({$ifdef ENDIAN_BIG}reverse_longword{$endif}(cardinal(tagged shr StaticShift)));
        { For simplicity, assume sizeof(cardinal) <= sizeof(PtrUint) and dyn^.n > 0. }
        result:={$ifdef ENDIAN_BIG}reverse_longword{$endif}(cardinal(dyn^.data[0]));
      end;


    procedure TDynSet.GetBytes(out a: array of byte);
      var
        ap: SizeInt;
        pu: PtrUint;
      begin
        ap:=0;
        if (tagged and StaticTag<>0) or (tagged=0) then
          begin
            pu:=tagged shr StaticShift;
          {$ifdef ENDIAN_BIG}
            while (ap<=High(a)) and (ap<sizeof(PtrUint)) do
              begin
                a[ap]:=reverse_byte(pu and $FF);
                pu:=pu shr 8;
                inc(ap);
              end;
          {$else ENDIAN_BIG}
            ap:=min(length(a),sizeof(PtrUint));
            Move(pu,PByte(@a)^,ap);
          {$endif ENDIAN_BIG}
          end
        else
          begin
          {$ifdef ENDIAN_BIG}
            ap:=0;
            while (ap<=High(a)) and (ap<SizeInt(dyn^.n div bitsizeof(byte))) do
              begin
                a[ap]:=reverse_byte(PByte(PPtrUint(dyn^.data))[ap xor (sizeof(PtrUint)-1)]);
                inc(ap);
              end;
          {$else ENDIAN_BIG}
            ap:=min(length(a),SizeInt(dyn^.n div bitsizeof(byte)));
            Move(dyn^.data[0],PByte(@a)^,ap);
          {$endif ENDIAN_BIG}
          end;
        if ap<=High(a) then
          FillChar(a[ap],length(a)-ap,0);
      end;


    procedure TDynSet.SetBytes(const a: array of byte);
      var
        nza{$ifdef ENDIAN_BIG},ap{$endif}: SizeInt;
        pu: PtrUint;
      begin
        nza:=length(a); { Skip trailing zeros. }
        while (nza>0) and (a[nza-1]=0) do
          dec(nza);
        Clear; { Don’t attempt to reuse the allocation for dynamic sets (Resize doesn’t really support shrinking atm). }
        if (nza<sizeof(PtrUint)) or (nza=sizeof(PtrUint)) and (a[sizeof(PtrUint)-1] and {$ifdef ENDIAN_BIG} 1 {$else} $80 {$endif}=0) then
          begin
            pu:=0;
          {$ifdef ENDIAN_BIG}
            ap:=0;
            while ap<nza do
              begin
                pu:=pu or PtrUint(reverse_byte(a[ap])) shl (8*ap);
                inc(ap);
              end;
          {$else ENDIAN_BIG}
            Move(PByte(a)^,pu,nza);
          {$endif ENDIAN_BIG}
            tagged:=pu shl StaticShift+StaticTag;
            exit;
          end;
        Resize(nza*8);
      {$ifdef ENDIAN_BIG}
        ap:=0;
        while ap<nza do
          begin
            PByte(PPtrUint(dyn^.data))[ap xor (sizeof(PtrUint)-1)]:=reverse_byte(a[ap]);
            inc(ap);
          end;
      {$else ENDIAN_BIG}
        Move(PByte(a)^,dyn^.data[0],nza);
      {$endif ENDIAN_BIG}
      end;


    class operator TDynSet.Initialize(var self: TDynSet);
      begin
        self.tagged:=StaticTag;
      end;


    class operator TDynSet.Finalize(var self: TDynSet);
      begin
        self.Clear;
      end;


    class operator TDynSet.Copy(constref b: TDynSet; var self: TDynSet);
      begin
        if @self=@b then
          exit;
        self.Clear;
        self.tagged:=b.tagged;
        if (b.tagged and StaticTag=0) and (b.tagged<>0) then
          self.SetCopyFromDyn(b.dyn);
      end;


    class operator TDynSet.AddRef(var self: TDynSet);
      begin
        if (self.tagged and StaticTag=0) and (self.tagged<>0) then
          self.SetCopyFromDyn(self.dyn);
      end;


    function TDynSet.TDynamic.ZeroedStartingFromCell(c: SizeUint): boolean;
      var
        e : SizeUint;
      begin
        e:=n div BaseBits;
        while (c<e) and (PPtrUint(data)[c]=0) do
          inc(c);
        result:=c>=e;
      end;


    procedure TDynSet.TDynamic.ShiftDownUnaligned(by: SizeUint);
      var
        iCell,dCell0,sh0,sh1,nCells: SizeInt;
      begin
        { Example. Let’s shift
          AAAAAAAA BBBBBBBB CCCCCCCC DDDDDDDD EEEEEEEE FFFFFFFF  (LSBs are first, BaseBits = 8)
          down by 19. Expected result is
          CCCCCDDD DDDDDEEE EEEEEFFF FFFFF000 00000000 00000000
          #0       #1       #2       #3       #4       #5 }

        { Offset from the target cell to the source cell of its bottom part. 19 div 8 = 2.
          For example, target cell #0 (CCCCCDDD) is composed of source cells #(0 + dCell0) = #2 (CCCCCCCC) and #(0 + dCell0 + 1) = #3 (DDDDDDDD). }
        dCell0:=by div BaseBits;

        sh0:=by mod BaseBits; { Shift for the bottom part. 19 mod 8 = 3. CCCCCCCC shr 3 = CCCCC000. }
        sh1:=BaseBits-sh0; { Shift for the top part. 8 - 3 = 5. DDDDDDDD shl 5 = 00000DDD. }
        nCells:=SizeInt(n div BaseBits)-dCell0; { How many cells of the result will have meaningful values. 6 - 2 = 4. }
        for iCell:=0 to nCells-2 do { All cells except for the last are composed of two parts. }
          PPtrUint(data)[iCell]:=PtrUint(PPtrUint(data)[iCell+dCell0] shr sh0 or PPtrUint(data)[iCell+dCell0+1] shl sh1); { CCCCCDDD := CCCCC000 or 00000DDD. }
        PPtrUint(data)[nCells-1]:=PPtrUint(data)[nCells+dCell0-1] shr sh0; { The last cell has only the bottom part. FFFFF000 := FFFFFFFF shr 3. }
        FillChar(PPtrUint(data)[nCells],dCell0*sizeof(PtrUint),0); { Fill the remaining cells with zeros. }
      end;


    procedure TDynSet.Resize(n: SizeUint);
      var
        oldn,sz,tmp : PtrUint;
      begin
        n:=(n+(BaseBits-1)) and PtrUint(-BaseBits);
        sz:=PtrUint(@TDynamic(nil^).data)+n div bitsizeof(byte);
        if (tagged and StaticTag<>0) or (tagged=0) then
          begin
            tmp:=tagged;
            dyn:=AllocMem(sz);
            dyn^.data[0]:=tmp shr StaticShift;
          end
        else
          begin
            oldn:=dyn^.n;
            ReallocMem(dyn,sz);
            if n>oldn then
              FillChar(PPtrUint(dyn^.data)[oldn div BaseBits],SizeUint(n-oldn) div bitsizeof(byte),0);
          end;
        dyn^.n:=n;
      end;


    procedure TDynSet.SetCopyFromDyn(d: PDynamic);
      var
        sz : SizeUint;
      begin
        sz:=PtrUint(@TDynamic(nil^).data)+d^.n div bitsizeof(byte);
        tagged:=StaticTag; { tagged is garbage on entry (usually “garbage” = valid dyn *not* owned by this TDynSet), so protect against OOM. }
        dyn:=GetMem(sz);
        Move(d^,dyn^,sz);
      end;


    class function TDynSet.IsSubset(a, b: PPtrUint; n: SizeUint): boolean;
      begin
        while (n>0) and (a[n-1] and not b[n-1]=0) do
          dec(n);
        result:=n=0;
      end;

end.
