{
    Common subexpression elimination on base blocks

    Copyright (c) 2005-2012 by Florian Klaempfl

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
unit optcse;

{$i fpcdefs.inc}

{ $define csedebug}
{ $define csestats}

  interface

    uses
      sysutils,node;

    {
      the function  creates non optimal code so far:
      - call para nodes are cse barriers because they can be reordered and thus the
        temp. creation could be done too late
      - the cse knows nothing about register pressure. In case of high register pressure, cse might
        have a negative impact
      - the list of cseinvariant node types and inline numbers is not complete yet

      Further, it could be done probably in a faster way though the complexity can't probably not reduced
    }
    { changed is set to true if the node tree has been changed, else it is left unchanged,
      so the same variable can be passed to several optimizations; do_optcse always wraps
      the root node into a block, this is not considered as a change }
    function do_optcse(var rootnode : tnode;var changed : boolean) : tnode;
    function do_consttovar(var rootnode : tnode;var changed : boolean) : tnode;

  implementation

    uses
      globtype,cdynset,globals,
      systems,
      cutils,cclasses,
      nutils,compinnr,
      nbas,ncon,nld,ninl,ncal,nadd,nmem,ncnv,
      pass_1,
      procinfo,
      paramgr,
      cpubase,
      symconst,symdef,symsym,symtable,symtype,
      defutil,
      optbase;

    const
      cseinvariant : set of tnodetype = [addn,muln,subn,divn,slashn,modn,andn,orn,xorn,notn,vecn,
        derefn,equaln,unequaln,ltn,gtn,lten,gten,typeconvn,subscriptn,
        inn,symdifn,shrn,shln,ordconstn,realconstn,unaryminusn,pointerconstn,stringconstn,setconstn,niln,
        setelementn,{arrayconstructorn,arrayconstructorrangen,}
        isn,asn,starstarn,nothingn,temprefn,loadparentfpn {,callparan},assignn,addrn];

    function searchsubdomain(var n:tnode; arg: pointer) : foreachnoderesult;
      begin
        if (n.nodetype in cseinvariant) or
          ((n.nodetype=inlinen) and
           (tinlinenode(n).inlinenumber in [in_length_x,in_assigned_x,in_sqr_real,in_sqrt_real,in_sin_real,in_cos_real,in_abs_long,
             in_abs_real,in_exp_real,in_ln_real,in_pi_real,in_popcnt_x,in_arctan_real,in_round_real,in_trunc_real,
             { cse on fma will still not work because it would require proper handling of call nodes
               with more than one parameter }
             in_fma_single,in_fma_double,in_fma_extended,in_fma_float128,
             in_min_single,in_min_double,in_max_single,in_max_double,
             in_max_longint,in_max_dword,in_min_longint,in_min_dword,
             in_max_int64,in_max_qword,in_min_int64,in_min_qword
             ])
          ) or
          ((n.nodetype=callparan) and not(assigned(tcallparanode(n).right))) or
          ((n.nodetype=loadn) and
            not((tloadnode(n).symtableentry.typ in [staticvarsym,localvarsym,paravarsym]) and
                (vo_volatile in tabstractvarsym(tloadnode(n).symtableentry).varoptions))
          ) then
          result:=fen_true
        else
          begin
            pboolean(arg)^:=false;
            result:=fen_norecurse_true;
          end;
      end;

    type
      tlists = record
        nodelist : tfplist;
        locationlist : tfplist;
        equalto : tfplist;
        refs : tfplist;
        avail : TDFASet;
        { hash based lookup of the entries of nodelist: all entries with the same
          hash value modulo the bucket count are chained in ascending order, so
          the first match found is the first occurrence of an expression }
        hashes : array of longword;
        nextinbucket : array of longint;
        bucketfirst,
        bucketlast : array of longint;
        bucketmask : longword;
        { memoizes the hash value of each node of the current cse domain }
        hashmemo : THashSet;
      end;

      plists = ^tlists;

      { information passed to searchcsedomain }
      tcsedomaininfo = record
        { the statements deleting the temps. created by the cse }
        deletes : tstatementnode;
        { set to true if the node tree has been changed }
        changed : boolean;
      end;

      pcsedomaininfo = ^tcsedomaininfo;


    { returns true if the operands of n might be swapped without changing the value of n,
      this is only valid inside a cse domain, i.e. if the operands have no side effects }
    function is_commutative_for_cse(n : tnode) : boolean;
      begin
        result:=false;
        case n.nodetype of
          equaln,unequaln:
            result:=true;
          { string or dyn. array concatenation is not commutative, so check the result type }
          addn,muln,symdifn,xorn:
            result:=n.resultdef.typ in [orddef,floatdef,setdef];
          andn,orn:
            { do not swap the operands of short boolean evaluated expressions: even if the
              operands have no side effects, the right one might fault if the left one
              is not evaluated first, consider (p<>nil) and (p^.x>0) }
            result:=(n.resultdef.typ in [orddef,setdef]) and
              not(is_boolean(n.resultdef) and doshortbooleval(n));
          else
            ;
        end;
      end;


    { tbinopnode.docompare takes care of swapped operands if tnf_swapable is set, so
      set it for all commutative nodes of a cse domain before searching for common
      sub-expressions and remove it afterwards }
    function markswapable(var n:tnode; arg: pointer) : foreachnoderesult;
      begin
        result:=fen_true;
        if is_commutative_for_cse(n) then
          include(n.transientflags,tnf_swapable);
      end;

{$push}
{$R-}
{$Q-}
    function csehashmix(h,v : longword) : longword;inline;
      begin
        { FNV-1a like mixing }
        result:=longword((h xor v)*16777619);
      end;


    function csehashptr(p : pointer) : longword;inline;
      begin
        { the lower bits of heap pointers are typically zero }
        result:=longword(PtrUInt(p) shr 4);
      end;


    { calculates a structural hash value of n: if n.isequal(m) is true, csehash(n)=csehash(m)
      must hold, so only properties compared by the docompare methods might be used }
    function csehash(n : tnode;memo : THashSet) : longword;
      var
        item : PHashSetItem;
        hl,hr : longword;
      begin
        if not(assigned(n)) then
          begin
            result:=0;
            exit;
          end;
        item:=memo.Find(@n,sizeof(n));
        if assigned(item) then
          begin
            result:=longword(PtrUInt(item^.Data));
            exit;
          end;
        result:=csehashmix(2166136261,ord(n.nodetype));
        case n.nodetype of
          loadn:
            result:=csehashmix(result,csehashptr(tloadnode(n).symtableentry));
          subscriptn:
            result:=csehashmix(result,csehashptr(tsubscriptnode(n).vs));
          temprefn:
            result:=csehashmix(result,csehashptr(ttemprefnode(n).tempinfo));
          ordconstn:
            result:=csehashmix(result,longword(tordconstnode(n).value.uvalue));
          inlinen:
            result:=csehashmix(result,ord(tinlinenode(n).inlinenumber));
          typeconvn:
            result:=csehashmix(result,ord(ttypeconvnode(n).convtype));
          else
            ;
        end;
        if n.inheritsfrom(tbinarynode) then
          begin
            hl:=csehash(tbinarynode(n).left,memo);
            hr:=csehash(tbinarynode(n).right,memo);
            { for swapable nodes, the hash value must not depend on the order of the operands }
            if tnf_swapable in n.transientflags then
              result:=csehashmix(result,dword((hl+hr) xor (hl*hr)))
            else
              result:=csehashmix(csehashmix(result,hl),hr);
            if n.inheritsfrom(ttertiarynode) then
              result:=csehashmix(result,csehash(ttertiarynode(n).third,memo));
          end
        else if n.inheritsfrom(tunarynode) then
          result:=csehashmix(result,csehash(tunarynode(n).left,memo));
        memo.FindOrAdd(@n,sizeof(n))^.Data:=TObject(PtrUInt(result));
      end;
{$pop}

    { returns true if n1 has the value of n2 and also does the range and overflow checks of n2,
      so that n2 can be replaced by n1 }
    function is_cse_equal(n1,n2 : tnode) : boolean;

      function checks(n : tnode) : tlocalswitches;
        begin
          result:=[];
          case n.nodetype of
            addn,subn,muln,divn,modn,unaryminusn,vecn,inlinen:
              result:=n.localswitches*[cs_check_range,cs_check_overflow];
            typeconvn:
              if (n.flags*[nf_explicit,nf_internal]=[]) and
                 not(is_in_limit(ttypeconvnode(n).left.resultdef,n.resultdef)) then
                result:=n.localswitches*[cs_check_range];
            else
              ;
          end;
        end;

      begin
        result:=n1.isequal(n2);
        if not(result) or not(assigned(n1)) then
          exit;
        result:=checks(n2)<=checks(n1);
        if n1.inheritsfrom(tbinarynode) then
          result:=result and
            ((is_cse_equal(tbinarynode(n1).left,tbinarynode(n2).left) and
              is_cse_equal(tbinarynode(n1).right,tbinarynode(n2).right)) or
             ((tnf_swapable in n1.transientflags) and
              is_cse_equal(tbinarynode(n1).left,tbinarynode(n2).right) and
              is_cse_equal(tbinarynode(n1).right,tbinarynode(n2).left)))
        else if n1.inheritsfrom(tunarynode) then
          result:=result and is_cse_equal(tunarynode(n1).left,tunarynode(n2).left);
        if n1.inheritsfrom(ttertiarynode) then
          result:=result and is_cse_equal(ttertiarynode(n1).third,ttertiarynode(n2).third);
      end;


    { collectnodes needs the address of itself to call foreachnodestatic,
      so we need a wrapper because @<func> inside <func doesn't work }

    function collectnodes(var n:tnode; arg: pointer) : foreachnoderesult;forward;

    function collectnodes2(var n:tnode; arg: pointer) : foreachnoderesult;
      begin
        result:=collectnodes(n,arg);
      end;


    function collectnodes(var n:tnode; arg: pointer) : foreachnoderesult;

      { when compiling a tree like
            and
            / \
          and  C
          / \
         A   B
        all expressions of B are available during evaluation of C. However considering the whole expression,
        values of B and C might not be available due to short boolean evaluation.

        So recurseintobooleanchain detects such chained and/or expressions and removes sub-expressions of B
        that are referenced in C

        firstleftend is later used to remove all sub-expressions of B and C by storing the expression count
        in the CSE table after handling A
      }
      var
        firstleftend : longint;
        maybeskipped : TDFASet; { Only valid for the current "collectnodes" invocation }

      procedure recurseintobooleanchain(t : tnodetype;n : tnode);
        var
          i, rightstart : longint;
        begin
          if (tbinarynode(n).left.nodetype=t) and is_boolean(tbinarynode(n).left.resultdef) then
            recurseintobooleanchain(t,tbinarynode(n).left)
          else
            foreachnodestatic(pm_postprocess,tbinarynode(n).left,@collectnodes2,arg);

          rightstart:=plists(arg)^.nodelist.count;
          firstleftend:=min(rightstart,firstleftend);

          if doshortbooleval(n) then
            begin
              foreachnodestatic(pm_postprocess,tbinarynode(n).right,@collectnodes2,arg);

              { short boolean evaluation might skip the right side of n in nested nodes }
              for i:=rightstart to plists(arg)^.nodelist.count-1 do
                maybeskipped.Include(i);
            end
          else
            begin
              { if n does not use short boolean evaluation, its right side is always
                evaluated, even when an and/or node deeper in the chain used short
                boolean evaluation and skipped its own right side. Expressions
                collected from such skipped right sides must therefore not be
                available while collecting the right side of n }
              for i:=firstleftend to rightstart-1 do
                if i in maybeskipped then
                  plists(arg)^.avail.Exclude(i);

              { We can only collect the right nodes after excluding the left
                side so newer entries don't reference them }
              foreachnodestatic(pm_postprocess,tbinarynode(n).right,@collectnodes2,arg);
            end;
        end;

      var
        i,newindex,prev,next : longint;
        hash,bucket : longword;
        tempdef : tdef;
      begin
        result:=fen_false;
        { don't add the tree below an untyped const parameter: there is
          no information available that this kind of tree actually needs
          to be addressable, this could be improved }
        { the nodes below a type conversion node created for an absolute
          reference cannot be handled separately, because the absolute reference
          may have special requirements (no regability, must be in memory, ...)
        }
        if (((n.nodetype=callparan) and
             (tcallparanode(n).left.resultdef.typ=formaldef) and
             (tcallparanode(n).parasym.varspez=vs_const)) or
            ((n.nodetype=typeconvn) and
             (nf_absolute in n.flags))
           ) then
          begin
            result:=fen_norecurse_false;
            exit;
          end;
        if
          { node possible to add? }
          assigned(n.resultdef) and
          ((
            { regable expressions }
            (actualtargetnode(@n)^.flags*[nf_write,nf_modify,nf_address_taken]=[]) and
            (
              tstoreddef(n.resultdef).is_intregable or
              tstoreddef(n.resultdef).is_fpuregable or
              tstoreddef(n.resultdef).is_const_intregable
            ) and
            { is_int/fpuregable allows arrays and records to be in registers, cse cannot handle this }
            (
              not(n.resultdef.typ in [arraydef,recorddef]) or
              (
                (
                  (n.resultdef.typ = recorddef) and
                  tabstractrecordsymtable(tabstractrecorddef(n.resultdef).symtable).has_single_field(tempdef)
                ) or
                is_dynamic_array(n.resultdef) or
                (
                  not(is_special_array(tstoreddef(n.resultdef))) and
                  not(tstoreddef(n.resultdef).is_intregable) and
                  not(tstoreddef(n.resultdef).is_fpuregable)
                )
              )
            ) and
            { same for voiddef }
            not(is_void(n.resultdef)) and
            { adding tempref and callpara nodes itself is worthless but
              their complexity is probably <= 1 anyways

              neither add setelementn nodes because the compiler sometimes depends on the fact
              that a certain node stays a setelementn, this does not hurt either because
              setelementn nodes itself generate no real code (except moving data into register) }
            not(n.nodetype in [temprefn,callparan,setelementn]) and

            { node worth to add?

              We consider almost every node because even loading a variables from
              a register instead of memory is more beneficial. This behaviour should
              not increase register pressure because if a variable is already
              in a register, the reg. allocator can merge the nodes. If a variable
              is loaded from memory, loading this variable and spilling another register
              should not add a speed penalty.
            }
            {
              load nodes are not considered if they load para or local symbols from the
              current stack frame, those are in registers anyways if possible
            }
            (not(actualtargetnode(@n)^.nodetype=loadn) or
             not(tloadnode(actualtargetnode(@n)^).symtableentry.typ in [paravarsym,localvarsym,staticvarsym]) or
             { apply cse on non-regable variables }
             ((tloadnode(actualtargetnode(@n)^).symtableentry.typ in [paravarsym,localvarsym,staticvarsym]) and
               not(tabstractvarsym(tloadnode(actualtargetnode(@n)^).symtableentry).is_regvar(true)) and
               not(vo_volatile in tabstractvarsym(tloadnode(actualtargetnode(@n)^).symtableentry).varoptions)) or
             (node_complexity(n)>1)
            ) and

            {
              Const nodes however are only considered if their complexity is >1
              This might be the case for the risc architectures if they need
              more than one instruction to load this particular value
            }
            (not(is_constnode(n)) or (node_complexity(n)>1)))
{$if not(defined(i386)) and not(defined(i8086))}
            or
            { store reference of expression? }

            { loading the address of a global symbol takes typically more than
              one instruction on every platform except i8086/i386
              so consider in this case loading the address of the data
            }
            (((n.resultdef.typ in [arraydef,recorddef]) or is_object(n.resultdef)) and not(is_dynamic_array(n.resultdef)) and
             (n.nodetype=loadn) and
             (tloadnode(n).symtableentry.typ=staticvarsym)
            )
{$endif not(defined(i386)) and not(defined(i8086))}
          ) then
          begin
            plists(arg)^.nodelist.Add(n);
            plists(arg)^.locationlist.Add(@n);
            plists(arg)^.refs.Add(nil);
            plists(arg)^.equalto.Add(pointer(-1));

            newindex:=plists(arg)^.nodelist.count-1;
            plists(arg)^.avail.Include(newindex);

            if newindex>high(plists(arg)^.hashes) then
              begin
                SetLength(plists(arg)^.hashes,length(plists(arg)^.hashes)*2+16);
                SetLength(plists(arg)^.nextinbucket,length(plists(arg)^.hashes));
              end;
            hash:=csehash(n,plists(arg)^.hashmemo);
            bucket:=hash and plists(arg)^.bucketmask;

            { search the first available occurrence of n }
            i:=plists(arg)^.bucketfirst[bucket];
            prev:=-1;
            while i<>-1 do
              begin
                next:=plists(arg)^.nextinbucket[i];
                if (plists(arg)^.hashes[i]=hash) and (i in plists(arg)^.avail) and
                  is_cse_equal(tnode(plists(arg)^.nodelist[i]),n) then
                  begin
                    { use always the first occurrence }
                    if plists(arg)^.equalto[i]<>pointer(-1) then
                      plists(arg)^.equalto[newindex]:=plists(arg)^.equalto[i]
                    else
                      plists(arg)^.equalto[newindex]:=pointer(ptrint(i));
                    plists(arg)^.refs[i]:=pointer(plists(arg)^.refs[i])+1;
                    { tree has been found, no need to search further,
                      sub-trees have been added by the first occurrence of
                      the tree already }
                    result:=fen_norecurse_false;
                    break;
                  end
                { an entry never gets available again, so remove the unavailable ones
                  from the bucket to keep the search fast }
                else if not(i in plists(arg)^.avail) then
                  begin
                    if prev=-1 then
                      plists(arg)^.bucketfirst[bucket]:=next
                    else
                      plists(arg)^.nextinbucket[prev]:=next;
                    if plists(arg)^.bucketlast[bucket]=i then
                      plists(arg)^.bucketlast[bucket]:=prev;
                  end
                else
                  prev:=i;
                i:=next;
              end;

            { append the new entry to its bucket }
            plists(arg)^.hashes[newindex]:=hash;
            plists(arg)^.nextinbucket[newindex]:=-1;
            if plists(arg)^.bucketlast[bucket]=-1 then
              plists(arg)^.bucketfirst[bucket]:=newindex
            else
              plists(arg)^.nextinbucket[plists(arg)^.bucketlast[bucket]]:=newindex;
            plists(arg)^.bucketlast[bucket]:=newindex;
          end;

        { the code generators replace a division by a constant with a multiplication or
          shifts, so the divisor must stay a constant }
        if (result=fen_false) and
           (n.nodetype in [divn,modn]) and
           is_constintnode(tbinarynode(n).right) then
          begin
            foreachnodestatic(pm_postprocess,tbinarynode(n).left,@collectnodes2,arg);
            result:=fen_norecurse_false;
          end;

        { boolean and/or require a special handling: after evaluating the and/or node,
          the expressions of the right side might not be available due to short boolean
          evaluation, so after handling the right side, mark those expressions
          as unavailable }
        if doshortbooleval(n) and is_boolean(taddnode(n).left.resultdef) then
          begin
            { assigning Empty instead of calling Clear avoids an uninitialized variable warning }
            maybeskipped:=TDynSet.Empty;
            firstleftend:=high(longint);
            recurseintobooleanchain(n.nodetype,n);

            { Exclude tge nodes from the chain if there's a chance they'll be skipped }
            for i:=firstleftend to plists(arg)^.nodelist.count-1 do
              if i in maybeskipped then
                plists(arg)^.avail.Exclude(i);

            result:=fen_norecurse_false;
          end;
{$ifdef cpuhighleveltarget}
          { The high level targets use the functionality from ncgnstld for
            nested accesses, and that one stores the complete location of the
            nested variable in tloadnode.left rather than only the location of
            the parent context containing it. This causes problems with the
            CSE in case the nested variable is used as an lvalue, so disable
            CSE in that case
          }
          if (n.nodetype=loadn) and assigned(tloadnode(n).left) then
            result:=fen_norecurse_false;
{$endif}
       end;


    function searchcsedomain(var n: tnode; arg: pointer) : foreachnoderesult;
      var
        csedomain : boolean;
        lists : tlists;
        templist : tfplist;
        i : longint;
        def : tstoreddef;
        nodes : tblocknode;
        creates,
        statements : tstatementnode;
        deletetemp : ttempdeletenode;
        hp : ttempcreatenode;
        addrstored : boolean;
        hp2 : tnode;
        domainsize,
        bucketcount : longword;
      begin
        result:=fen_false;
        nodes:=nil;
        if (n.nodetype in cseinvariant) and
          { a setelement node is cseinvariant, but it might not be replaced by a block so
            it cannot be the root of the cse search }
          (n.nodetype<>setelementn) then
          begin
            csedomain:=true;
            foreachnodestatic(pm_postprocess,n,@searchsubdomain,@csedomain);
            if not(csedomain) then
              begin
                { try to transform the tree to get better cse domains, consider:
                       +   (1)
                      / \
                (2)  +   C
                    / \
                   A   B

                  if A is not cse'able but B and C are, then the compiler cannot do cse so the tree is transformed into
                       +
                      / \
                     A   +
                        / \
                       B   C
                  Because A could be another tree of this kind, the whole process is done in a while loop
                }
                if (n.nodetype in [andn,orn,addn,muln]) and
                  (n.nodetype=tbinarynode(n).left.nodetype) and
                  { do is optimizations only for integers, reals (no currency!), vectors, sets or booleans }
                  (is_integer(n.resultdef) or is_real(n.resultdef) or is_vector(n.resultdef) or is_set(n.resultdef) or
                   is_boolean(n.resultdef)) and
                  { either if fastmath is on }
                  ((cs_opt_fastmath in current_settings.optimizerswitches) or
                   { or for the logical operators, they cannot overflow }
                   (n.nodetype in [andn,orn]) or
                   { or for integers if range checking is off }
                   ((is_integer(n.resultdef) and
                    (n.localswitches*[cs_check_range,cs_check_overflow]=[]) and
                    (tbinarynode(n).left.localswitches*[cs_check_range,cs_check_overflow]=[]))) or
                   { for sets, we can do this always }
                   (is_set(n.resultdef))
                   ) then
                  while (n.nodetype=tbinarynode(n).left.nodetype) and
                    { if not both or none of the nodes is short/full boolean evaluated, we cannot do this optimization as it might change
                      semantics, there are border cases where this might not apply, but so far it is not worth the effort to check }
                    (not(is_boolean(n.resultdef)) or not(n.nodetype in [andn,orn]) or (doshortbooleval(n)=doshortbooleval(tbinarynode(n).left))) and
                        { the resulttypes of the operands we'll swap must be equal,
                          required in case of a 32x32->64 multiplication, then we
                          cannot swap out one of the 32 bit operands for a 64 bit one
                        }
                        (tbinarynode(tbinarynode(n).left).left.resultdef=tbinarynode(n).left.resultdef) and
                        (tbinarynode(n).left.resultdef=tbinarynode(n).right.resultdef) do
                    begin
                      csedomain:=true;
                      foreachnodestatic(pm_postprocess,tbinarynode(n).right,@searchsubdomain,@csedomain);
                      if csedomain then
                        begin
                          csedomain:=true;
                          foreachnodestatic(pm_postprocess,tbinarynode(tbinarynode(n).left).right,@searchsubdomain,@csedomain);
                          if csedomain then
                            begin
                              {
                                move the full boolean evaluation of (2) to (1), if it was there (so it again applies to A and
                                what follows) }
                              { this cannot happen anymore, see above, so the condition is not needed anymore

                              if not(doshortbooleval(tbinarynode(n).left)) and
                                 doshortbooleval(n) then }
                                begin
                                  n.localswitches:=n.localswitches+(tbinarynode(n).left.localswitches*[cs_full_boolean_eval]);
                                  exclude(tbinarynode(n).left.localswitches,cs_full_boolean_eval);
                                  if (n.nodetype in [orn,andn]) then
                                    begin
                                      if (tbinarynode(n).left.nodetype in [orn,andn]) then
                                        taddnode(tbinarynode(n).left).addnodeflags:=taddnode(tbinarynode(n).left).addnodeflags+
                                          (taddnode(n).addnodeflags*[anf_short_bool]);

                                      exclude(taddnode(n).addnodeflags,anf_short_bool);
                                    end;
                                end;

                              hp2:=tbinarynode(tbinarynode(n).left).left;
                              tbinarynode(tbinarynode(n).left).left:=tbinarynode(tbinarynode(n).left).right;
                              tbinarynode(tbinarynode(n).left).right:=tbinarynode(n).right;
                              tbinarynode(n).right:=tbinarynode(n).left;
                              tbinarynode(n).left:=hp2;

                              { the transformed tree could result in new possibilities to fold constants
                                so force a firstpass on the root node }
                              exclude(tbinarynode(n).right.transientflags,tnf_pass1_done);
                              do_firstpass(tbinarynode(n).right);
                              pcsedomaininfo(arg)^.changed:=true;
                            end
                          else
                            break;
                        end
                      else
                        break;
                    end;
              end
            else
              begin
                statements:=nil;
                result:=fen_norecurse_true;
{$ifdef csedebug}
                writeln('============ cse domain ==================');
                printnode(output,n);
                writeln('Complexity: ',node_complexity(n));
{$endif csedebug}
                lists.nodelist:=tfplist.create;
                lists.locationlist:=tfplist.create;
                lists.equalto:=tfplist.create;
                lists.refs:=tfplist.create;

                { the swapable flags influence the hash values, so set them first }
                foreachnodestatic(pm_postprocess,n,@markswapable,nil);

                domainsize:=node_count(n);
                bucketcount:=16;
                while bucketcount<domainsize do
                  bucketcount:=bucketcount*2;
                SetLength(lists.bucketfirst,bucketcount);
                SetLength(lists.bucketlast,bucketcount);
                for i:=0 to bucketcount-1 do
                  begin
                    lists.bucketfirst[i]:=-1;
                    lists.bucketlast[i]:=-1;
                  end;
                lists.bucketmask:=bucketcount-1;
                lists.hashmemo:=THashSet.Create(domainsize,true,false);

                foreachnodestatic(pm_postprocess,n,@collectnodes,@lists);

                FreeAndNil(lists.hashmemo);

                templist:=tfplist.create;
                templist.count:=lists.nodelist.count;

                { check all nodes if one is used more than once }
                for i:=0 to lists.nodelist.count-1 do
                  begin
                    { current node used more than once? }
                    if assigned(lists.refs[i]) then
                      begin
                        if not(assigned(statements)) then
                          begin
                            nodes:=internalstatements(statements);
                            addstatement(statements,internalstatements(creates));
                          end;

                        def:=tstoreddef(tnode(lists.nodelist[i]).resultdef);
                        { we cannot handle register stored records or array in CSE yet
                          but we can store their reference }
                        addrstored:=((def.typ in [arraydef,recorddef]) or is_object(def)) and not(is_dynamic_array(def));

                        if addrstored then
                          templist[i]:=ctempcreatenode.create_value(cpointerdef.getreusable(def),voidpointertype.size,tt_persistent,
                            true,caddrnode.create_internal(tnode(lists.nodelist[i])))
                        else
                          templist[i]:=ctempcreatenode.create_value(def,def.size,tt_persistent,
                            def.is_intregable or def.is_fpuregable or def.is_const_intregable,tnode(lists.nodelist[i]));

                        { the value described by the temp. is immutable and the temp. can be always in register

                          ttempcreatenode.create normally takes care of the register location but it does not
                          know about immutability so it cannot take care of managed types }
                        ttempcreatenode(templist[i]).includetempflag(ti_const);
                        ttempcreatenode(templist[i]).includetempflag(ti_may_be_in_reg);

                        { make debugging easier and set temp. location to the original location }
                        tnode(templist[i]).fileinfo:=tnode(lists.nodelist[i]).fileinfo;

                        addstatement(creates,tnode(templist[i]));

                        { the delete node has no semantic use yet, it is just used to clean up memory }
                        deletetemp:=ctempdeletenode.create(ttempcreatenode(templist[i]));
                        deletetemp.includetempflag(ti_cleanup_only);
                        addstatement(pcsedomaininfo(arg)^.deletes,deletetemp);

                        { make debugging easier and set temp. location to the original location }
                        creates.fileinfo:=tnode(lists.nodelist[i]).fileinfo;

                        hp:=ttempcreatenode(templist[i]);
                        do_firstpass(tnode(hp));
                        templist[i]:=hp;

                        if addrstored then
                          pnode(lists.locationlist[i])^:=cderefnode.Create(ctemprefnode.create(ttempcreatenode(templist[i])))
                        else
                          pnode(lists.locationlist[i])^:=ctemprefnode.create(ttempcreatenode(templist[i]));
                        { make debugging easier and set temp. location to the original location }
                        pnode(lists.locationlist[i])^.fileinfo:=tnode(lists.nodelist[i]).fileinfo;

                        do_firstpass(pnode(lists.locationlist[i])^);
{$ifdef csedebug}
                        printnode(output,statements);
{$endif csedebug}
                      end
                    { current node reference to another node? }
                    else if lists.equalto[i]<>pointer(-1) then
                      begin
                        def:=tstoreddef(tnode(lists.nodelist[i]).resultdef);
                        { we cannot handle register stored records or array in CSE yet
                          but we can store their reference }
                        addrstored:=((def.typ in [arraydef,recorddef]) or is_object(def)) and not(is_dynamic_array(def));

{$if defined(csedebug) or defined(csestats)}
                        writeln;
                        writeln('!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!');
                        writeln('Complexity: ',node_complexity(tnode(lists.nodelist[i])),'  Node ',i,' equals Node ',ptrint(lists.equalto[i]));
                        printnode(output,tnode(lists.nodelist[i]));
                        printnode(output,tnode(lists.nodelist[ptrint(lists.equalto[i])]));
                        writeln('!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!');
                        writeln;
{$endif defined(csedebug) or defined(csestats)}
                        templist[i]:=templist[ptrint(lists.equalto[i])];
                        if addrstored then
                          pnode(lists.locationlist[i])^:=cderefnode.Create(ctemprefnode.create(ttempcreatenode(templist[ptrint(lists.equalto[i])])))
                        else
                          pnode(lists.locationlist[i])^:=ctemprefnode.create(ttempcreatenode(templist[ptrint(lists.equalto[i])]));

                        { make debugging easier and set temp. location to the original location }
                        pnode(lists.locationlist[i])^.fileinfo:=tnode(lists.nodelist[i]).fileinfo;

                        do_firstpass(pnode(lists.locationlist[i])^);
                      end;
                  end;
                { clean up unused trees }
                for i:=0 to lists.nodelist.count-1 do
                  if lists.equalto[i]<>pointer(-1) then
                    tnode(lists.nodelist[i]).free; // no nil needed
{$ifdef csedebug}
                writeln('nodes: ',lists.nodelist.count);
                writeln('==========================================');
{$endif csedebug}
                FreeAndNil(lists.nodelist);
                FreeAndNil(lists.locationlist);
                FreeAndNil(lists.equalto);
                FreeAndNil(lists.refs);
                templist.free;
                templist := nil;

                if assigned(statements) then
                  begin
                    pcsedomaininfo(arg)^.changed:=true;
                    { call para nodes need a special handling because
                      they can be only children nodes of call nodes
                      so the initialization code is inserted below the
                      call para node
                    }
                    if n.nodetype=callparan then
                      begin
                        addstatement(statements,tcallparanode(n).left);
                        tcallparanode(n).left:=nodes;
                        do_firstpass(tcallparanode(n).left);
                      end
                    else
                      begin
                        addstatement(statements,n);
                        n:=nodes;
                        do_firstpass(n);
                      end;
{$ifdef csedebug}
                    printnode(output,nodes);
{$endif csedebug}
                  end;

                node_reset_flags(n,[],[tnf_swapable]);
              end
          end;
      end;


    function do_optcse(var rootnode : tnode;var changed : boolean) : tnode;
      var
        info : tcsedomaininfo;
        statements : tstatementnode;
        deleteblock,
        rootblock : tblocknode;
      begin
{$ifdef csedebug}
        writeln('====================================================================================');
        writeln('CSE optimization pass started');
        writeln('====================================================================================');
        printnode(output,rootnode);
        writeln('====================================================================================');
        writeln;
{$endif csedebug}
        deleteblock:=internalstatements(info.deletes);
        info.changed:=false;
        foreachnodestatic(pm_postprocess,rootnode,@searchcsedomain,@info);
        if info.changed then
          changed:=true;
        rootblock:=internalstatements(statements);
        addstatement(statements,rootnode);
        addstatement(statements,deleteblock);
        rootnode:=rootblock;
        do_firstpass(rootnode);
{$ifdef csedebug}
        writeln('====================================================================================');
        writeln('CSE optimization result');
        writeln('====================================================================================');
        printnode(output,rootnode);
        writeln('====================================================================================');
        writeln;
{$endif csedebug}
        result:=nil;
      end;

    type
      tconstentry = record
        valuenode : tnode;
        weight : TCGInt;
        temp : ttempcreatenode;
      end;

      pconstentry = ^tconstentry;

      tconstentries = array of tconstentry;
      pconstentries = ^tconstentries;

    function CSEOnReference(n : tnode) : Boolean;
      begin
        Result:=(n.nodetype=loadn) and (tloadnode(n).symtableentry.typ=staticvarsym)
          and ((vo_is_thread_var in tstaticvarsym(tloadnode(n).symtableentry).varoptions) or
            (cs_create_pic in current_settings.moduleswitches)
{$if defined(aarch64) or defined(sparc) or defined(sparc64) or defined(riscv)}
            or (not(tabstractvarsym(tloadnode(n).symtableentry).is_regvar(false)))
{$endif defined(aarch64) or defined(sparc) or defined(sparc64) or defined(riscv)}
           );
      end;


    { returns true if n loads the address of a VMT and if keeping this address in a register might be useful }
    function CSEOnVMTAddr(n : tnode) : Boolean;
      begin
        Result:=(n.nodetype=loadvmtaddrn) and (tloadvmtaddrnode(n).left.nodetype=typen) and
          (is_class(tloadvmtaddrnode(n).left.resultdef) or is_object(tloadvmtaddrnode(n).left.resultdef))
{$if not(defined(aarch64) or defined(sparc) or defined(sparc64) or defined(riscv))}
          and (cs_create_pic in current_settings.moduleswitches)
{$endif not(defined(aarch64) or defined(sparc) or defined(sparc64) or defined(riscv))}
          ;
      end;


    { adds addweight to the weight of the entry for n, the entry is created if needed,
      returns true if there was already an entry }
    function addconstweight(consts : pconstentries;n : tnode;addweight : TCGInt) : Boolean;
      var
        i : Integer;
      begin
        result:=true;
        for i:=0 to High(consts^) do
          if tnode(consts^[i].valuenode).isequal(n) then
            begin
              inc(consts^[i].weight,addweight);
              exit;
            end;
        result:=false;
        SetLength(consts^,length(consts^)+1);
        with consts^[high(consts^)] do
          begin
            valuenode:=n.getcopy;
            valuenode.fileinfo:=current_procinfo.entrypos;
            weight:=addweight;
          end;
      end;


    function collectconsts(var n:tnode; arg: pointer) : foreachnoderesult;
      var
        consts: pconstentries;
      begin
        result:=fen_true;
        consts:=pconstentries(arg);
        { no code is generated for the method pointer itself, self and the VMT entry
          are separate nodes, so compensate that the method pointer is visited as well }
        if (n.nodetype=calln) and assigned(tcallnode(n).methodpointer) and
          CSEOnVMTAddr(tcallnode(n).methodpointer) then
          addconstweight(consts,tcallnode(n).methodpointer,-1)
        else if CSEOnVMTAddr(n) then
          addconstweight(consts,n,1)
        else if ((n.nodetype=realconstn)
{$ifdef x86}
          { x87 consts would end up in memory, so loading them in temps. makes no sense }
          and use_vectorfpu(n.resultdef)
{$endif x86}
          { a real constant whose address or the address of a part of it might
            be taken (e.g. it is passed to a constref parameter of an inlined
            routine) must stay in memory: a temp which might be put into a
            register results in an internal error or in storing the register
            into memory for each use; make_not_regable marks such a constant,
            inlining copies the mark }
          and not(nf_address_taken in n.flags)
          ) or
          CSEOnReference(n) then
          begin
            { non-sectioned threadvars really hurt so do more aggressive cse on them }
            if addconstweight(consts,n,1) and not(tf_section_threadvars in target_info.flags) and
              (n.nodetype=loadn) and (tloadnode(n).symtableentry.typ=staticvarsym) and
              (vo_is_thread_var in tstaticvarsym(tloadnode(n).symtableentry).varoptions) then
              addconstweight(consts,n,1);
          end;
      end;


    function replaceconsts(var n:tnode; arg: pointer) : foreachnoderesult;
      var
        hp: tnode;
      begin
        result:=fen_true;
        if tnode(pconstentry(arg)^.valuenode).isequal(n) and
          { see collectconsts, isequal ignores the flags }
          not((n.nodetype=realconstn) and (nf_address_taken in n.flags)) then
          begin
            { shall we take the address? }
            if CSEOnReference(pconstentry(arg)^.valuenode) then
              begin
                hp:=ctypeconvnode.create_internal(cderefnode.create(ctemprefnode.create(pconstentry(arg)^.temp)),n.resultdef);
                ttypeconvnode(hp).left.fileinfo:=n.fileinfo;
              end
            else
              hp:=ctemprefnode.create(pconstentry(arg)^.temp);

            hp.fileinfo:=n.fileinfo;
            n.Free;
            n:=hp;
            do_firstpass(n);
          end;
       end;


    function do_consttovar(var rootnode : tnode;var changed : boolean) : tnode;
      var
        constentries : tconstentries;
      Procedure QuickSort(L, R : Longint);
        var
          I, J, P: Longint;
          Item, Q : tconstentry;
        begin
         repeat
           I := L;
           J := R;
           P := (L + R) div 2;
           repeat
             Item := constentries[P];
             while Item.weight>constentries[I].weight do
               I := I + 1;
             while Item.weight<constentries[J].weight do
               J := J - 1;
             If I <= J then
             begin
               Q := constentries[I];
               constentries[I] := constentries[J];
               constentries[J] := Q;
               if P = I then
                P := J
               else if P = J then
                P := I;
               I := I + 1;
               J := J - 1;
             end;
           until I > J;
           if L < J then
             QuickSort(L, J);
           L := I;
         until I >= R;
        end;

      var
        creates,
        deletes,
        statements : tstatementnode;
        createblock,
        deleteblock,
        rootblock : tblocknode;
        i, max_fpu_regs_assigned, fpu_regs_assigned,
        max_int_regs_assigned, int_regs_assigned: Integer;
        old_current_filepos: tfileposinfo;
      begin
  {$ifdef csedebug}
        writeln('====================================================================================');
        writeln('Const optimization pass started');
        writeln('====================================================================================');
        printnode(output,rootnode);
        writeln('====================================================================================');
        writeln;
  {$endif csedebug}
        foreachnodestatic(pm_postprocess,rootnode,@collectconsts,@constentries);
        createblock:=nil;
        deleteblock:=nil;
        rootblock:=nil;
        { estimate how many int registers can be used }
        if pi_do_call in current_procinfo.flags then
          begin
            max_int_regs_assigned:=length(paramanager.get_saved_registers_int(current_procinfo.procdef.proccalloption))
            { we store only addresses, so take care of the relation between address sizes and register sizes }
              div max(sizeof(PtrUInt) div sizeof(ALUUInt),1);
            { heuristics, just use half of all registers at maximum if there are enough, else only a quarter }
            if max_int_regs_assigned>=8 then
              max_int_regs_assigned:=max_int_regs_assigned div 2
            else
              max_int_regs_assigned:=max_int_regs_assigned div 4;
          end
        else
          max_int_regs_assigned:=max(first_int_imreg div 4,1);
{$if defined(x86) or defined(aarch64) or defined(arm)}
        { x86, aarch64 and arm (neglecting fpa) use mm registers for floats }
        if pi_do_call in current_procinfo.flags then
          { heuristics, just use a fifth of all registers at maximum }
          max_fpu_regs_assigned:=length(paramanager.get_saved_registers_mm(current_procinfo.procdef.proccalloption)) div 5
        else
          max_fpu_regs_assigned:=max(first_mm_imreg div 5,1);
{$else defined(x86) or defined(aarch64) or defined(arm)}
        if pi_do_call in current_procinfo.flags then
          { heuristics, just use a fifth of all registers at maximum }
          max_fpu_regs_assigned:=length(paramanager.get_saved_registers_fpu(current_procinfo.procdef.proccalloption)) div 5
        else
          max_fpu_regs_assigned:=max(first_fpu_imreg div 5,1);
{$endif defined(x86) or defined(aarch64) or defined(arm)}
        fpu_regs_assigned:=0;
        int_regs_assigned:=0;
        if Length(constentries)>0 then
          begin
            { sort entries by weight }
            QuickSort(0,High(constentries));
            { assign only the constants with the highest weight to a register }
            for i:=High(constentries) downto 0 do
              begin
                if (constentries[i].valuenode.nodetype=realconstn) and
                   { if there is a call, we need most likely to save/restore a register }
                  ((constentries[i].weight>3) or
                  ((constentries[i].weight>1) and not(pi_do_call in current_procinfo.flags)))
                then
                  begin
                    if fpu_regs_assigned>=max_fpu_regs_assigned then
                      continue;
                    old_current_filepos:=current_filepos;
                    current_filepos:=current_procinfo.entrypos;
                    if not(assigned(createblock)) then
                      begin
                        rootblock:=internalstatements(statements);
                        createblock:=internalstatements(creates);
                        deleteblock:=internalstatements(deletes);
                      end;
                     constentries[i].temp:=ctempcreatenode.create(constentries[i].valuenode.resultdef,
                       constentries[i].valuenode.resultdef.size,tt_persistent,true);
                     addstatement(creates,constentries[i].temp);
                     addstatement(creates,cassignmentnode.create_internal(ctemprefnode.create(constentries[i].temp),constentries[i].valuenode));
                     addstatement(deletes,ctempdeletenode.create(constentries[i].temp));
                     current_filepos:=old_current_filepos;
                     foreachnodestatic(pm_postprocess,rootnode,@replaceconsts,@constentries[i]);
                     inc(fpu_regs_assigned);
                  end
                else if (CSEOnReference(constentries[i].valuenode) or CSEOnVMTAddr(constentries[i].valuenode)) and
                   { if there is a call, we need most likely to save/restore a register }
                  ((constentries[i].weight>2) or
                  ((constentries[i].weight>1) and not(pi_do_call in current_procinfo.flags)))
                then
                  begin
                    if int_regs_assigned>=max_int_regs_assigned then
                      continue;
                    old_current_filepos:=current_filepos;
                    current_filepos:=current_procinfo.entrypos;
                    if not(assigned(createblock)) then
                      begin
                        rootblock:=internalstatements(statements);
                        createblock:=internalstatements(creates);
                        deleteblock:=internalstatements(deletes);
                      end;
                     if CSEOnVMTAddr(constentries[i].valuenode) then
                       begin
                         constentries[i].temp:=ctempcreatenode.create(constentries[i].valuenode.resultdef,
                           constentries[i].valuenode.resultdef.size,tt_persistent,true);
                         addstatement(creates,constentries[i].temp);
                         addstatement(creates,cassignmentnode.create_internal(ctemprefnode.create(constentries[i].temp),
                           constentries[i].valuenode));
                       end
                     else
                       begin
                         constentries[i].temp:=ctempcreatenode.create(cpointerdef.getreusable(constentries[i].valuenode.resultdef),
                           voidpointertype.size,tt_persistent,true);
                         addstatement(creates,constentries[i].temp);
                         addstatement(creates,cassignmentnode.create_internal(ctemprefnode.create(constentries[i].temp),
                           caddrnode.create_internal_nomark(constentries[i].valuenode)));
                       end;
                     addstatement(deletes,ctempdeletenode.create(constentries[i].temp));
                     current_filepos:=old_current_filepos;
                     foreachnodestatic(pm_postprocess,rootnode,@replaceconsts,@constentries[i]);
                     inc(int_regs_assigned);
                  end;
              end;
          end;
        if assigned(createblock) then
          begin
            addstatement(statements,createblock);
            addstatement(statements,rootnode);
            addstatement(statements,deleteblock);
            rootnode:=rootblock;
            do_firstpass(rootnode);
            changed:=true;
          end;
  {$ifdef csedebug}
        writeln('====================================================================================');
        writeln('Const optimization result');
        writeln('====================================================================================');
        printnode(output,rootnode);
        writeln('====================================================================================');
        writeln;
  {$endif csedebug}
        result:=nil;
      end;

end.
