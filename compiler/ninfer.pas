{
    Copyright (c) 2026 by Thorsten Engler

    Types the integer operations of an expression a declaration takes its type from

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
{ FPC computes an integer operation in the native integer type and gives a folded one the
  smallest type that holds its value: types that depend on the target and on the value. The type
  of "var x := a + b" is the one Delphi gives a + b, and a + b is computed in it: a Longint, a
  Cardinal, an Int64 or a UInt64, as the operands need it; "and", "or" and "xor" can also have a
  smaller type.

  The parser builds the operations of such an expression through infer_operation. In it, an integer
  constant that has a type of its own (a typecast one, a named one declared from such a constant,
  the value of an intrinsic) is marked with nf_explicit. Any other, a literal or the result of an
  operation on constants, is typed by its value, and takes the type of the operand beside it if
  that type can hold it. }
unit ninfer;

{$i fpcdefs.inc}

interface

    uses
      symtype,
      node;

    { the type the integer expression n gives a declaration }
    function inferred_int_def(n:tnode):tdef;

    { the type two integer expressions have in common: that of an arithmetic operation on them, or
      of the variable of a loop from the one to the other }
    function inferred_common_int_def(l,r:tnode):tdef;

    { the type the numeric elements of the array constructor n have in common, nil if one is not
      numeric: "[b]" with a Byte b is an array of Byte, "[b, 1]" one of Longint }
    function inferred_element_def(n:tnode):tdef;

    { n is an identifier's value, a typecast or an intrinsic. infer_typecast is for before a typecast
      is folded, since the constant that is left does not show it, infer_operand for after that }
    procedure infer_typecast(var n:tnode);
    procedure infer_operand(n:tnode;isnamedconst:boolean);

    { n is a call of an intrinsic that gives a size or a length: a constant one is as a literal }
    procedure infer_size(var n:tnode);

    { n is Default(T) of a type parameter T that stands for def: gives n that type, as a value that is
      no constant, since the type of a constant follows from its value }
    procedure infer_default(var n:tnode;def:tdef);

    { makes n, if infer_default changed it, a constant again }
    procedure strip_infer_default(var n:tnode);

    { n is a new node, not type checked yet: if it is an integer operation, or one on real
      constants, type checks it }
    procedure infer_operation(var n:tnode);


implementation

    uses
      globtype,globals,verbose,constexp,
      symconst,symdef,symcpu,defutil,
      htypechk,pass_1,nutils,
      nbas,nadd,nmat,ncnv,ncon,ncal,nflw,nld,
      defcmp;


    { the type an operand of type def is computed in: Longint, unless its values need another }
    function int_class(def:tdef):tdef;
      begin
        if torddef(def).high>high(int64) then
          result:=u64inttype
        else if (torddef(def).low<low(longint)) or
           (torddef(def).high>high(cardinal)) then
          result:=s64inttype
        else if torddef(def).high<=high(longint) then
          result:=s32inttype
        else if torddef(def).low>=0 then
          result:=u32inttype
        else
          result:=s64inttype;
      end;


    { whether the integer expression n is a constant without a type of its own }
    function is_untyped_const(n:tnode):boolean;
      begin
        result:=(n.nodetype=ordconstn) and
          not(nf_explicit in n.flags);
      end;


    { the type of n by itself, the smallest one for a constant that has none }
    function int_def(n:tnode):tdef;
      begin
        if is_untyped_const(n) then
          int_to_type(tordconstnode(n).value,result)
        else
          result:=n.resultdef;
      end;


    { the type of n beside other }
    function int_operand_def(n,other:tnode):tdef;
      var
        otherdef : tdef;
      begin
        result:=int_def(n);
        if is_untyped_const(n) then
          begin
            otherdef:=int_def(other);
            if (tordconstnode(n).value>=torddef(otherdef).low) and
               (tordconstnode(n).value<=torddef(otherdef).high) then
              result:=otherdef;
          end;
      end;


    function inferred_int_def(n:tnode):tdef;
      begin
        result:=int_def(n);
        { a constant is a Longint at least }
        if (n.nodetype=ordconstn) and
           (is_untyped_const(n) or (result.size<4)) then
          result:=int_class(result);
      end;


    { the type an operation on operands of type ldef and rdef is computed in }
    function int_common_class(ldef,rdef:tdef):tdef;
      var
        lclass,rclass : tdef;
      begin
        lclass:=int_class(ldef);
        rclass:=int_class(rdef);
        if (lclass=u64inttype) or (rclass=u64inttype) then
          result:=u64inttype
        else if (lclass=s64inttype) or (rclass=s64inttype) then
          result:=s64inttype
        else if lclass=rclass then
          result:=lclass
        { a Cardinal and a signed type: neither holds the other's values }
        else if is_signed(ldef) or is_signed(rdef) then
          result:=s64inttype
        else
          result:=u32inttype;
      end;


    function inferred_common_int_def(l,r:tnode):tdef;
      begin
        result:=int_common_class(int_operand_def(l,r),int_operand_def(r,l));
      end;


    { the smallest type that holds the values of both }
    function int_union_def(ldef,rdef:tdef):tdef;
      begin
        if (ldef.size<4) and
           (rdef.size<4) then
          result:=get_common_intdef(torddef(ldef),torddef(rdef),true)
        else
          result:=int_common_class(ldef,rdef);
      end;


    { the type of "l and r", "l or r" and "l xor r" }
    function bitwise_def(nt:tnodetype;l,r:tnode):tdef;
      var
        ldef,rdef : tdef;
      begin
        ldef:=int_operand_def(l,r);
        rdef:=int_operand_def(r,l);
        if is_constintnode(l) and is_constintnode(r) then
          result:=int_common_class(ldef,rdef)
        else
          result:=int_union_def(ldef,rdef);
        { "and" with a Cardinal leaves no other bits }
        if (nt=andn) and
           (result=s64inttype) and
           (int_class(ldef).size=4) and
           (int_class(rdef).size=4) then
          result:=u32inttype;
      end;


    function inferred_element_def(n:tnode):tdef;

      function real_common_def(ldef,rdef:tdef):tdef;
        begin
          if equal_defs(ldef,rdef) then
            result:=ldef
          else if (ldef.typ=floatdef) and
             (rdef.typ=floatdef) and
             (tfloatdef(ldef).floattype in [s32real,s64real,s80real,sc80real,s128real]) and
             (tfloatdef(rdef).floattype in [s32real,s64real,s80real,sc80real,s128real]) then
            begin
              if ldef.size>rdef.size then
                result:=ldef
              else
                result:=rdef;
            end
          else
            result:=pbestrealtype^;
        end;

      var
        hp,el : tnode;
        def,intdef,realdef : tdef;
        mixed,signed,typedint,typedreal : boolean;
      begin
        result:=nil;
        intdef:=nil;
        realdef:=nil;
        mixed:=false;
        signed:=false;
        typedint:=false;
        typedreal:=false;
        hp:=n;
        while assigned(hp) do
          begin
            el:=tarrayconstructornode(hp).left;
            if not assigned(el) then
              exit;
            def:=el.resultdef;
            if is_integer(def) then
              begin
                { a constant does not adapt here: "[c, 1]" with a Cardinal c is an array of Int64 }
                def:=inferred_int_def(el);
                if is_signed(def) then
                  signed:=true;
                { of different types, one of the largest class }
                if not assigned(intdef) then
                  intdef:=def
                else if not equal_defs(intdef,def) then
                  begin
                    mixed:=true;
                    if torddef(int_class(def)).high>torddef(int_class(intdef)).high then
                      intdef:=def;
                  end;
                if not is_untyped_const(el) then
                  typedint:=true;
              end
            else if (def.typ=floatdef) or is_currency(def) then
              begin
                if not assigned(realdef) then
                  realdef:=def
                else
                  realdef:=real_common_def(realdef,def);
                if (el.nodetype<>realconstn) or
                   (nf_explicit in el.flags) then
                  typedreal:=true;
              end
            else
              exit;
            hp:=tarrayconstructornode(hp).right;
          end;
        { an integer that is no literal needs the best real type }
        if typedreal and not typedint then
          result:=realdef
        else if assigned(realdef) then
          result:=pbestrealtype^
        else if mixed then
          begin
            result:=int_class(intdef);
            { neither a Cardinal nor a signed type holds the other's values }
            if (result=u32inttype) and signed then
              result:=s64inttype;
          end
        else
          result:=intdef;
      end;


    procedure infer_typecast(var n:tnode);
      begin
        if (n.nodetype=typeconvn) and
           (nf_explicit in n.flags) then
          begin
            typecheckpass(n);
            if is_constnode(n) then
              include(n.flags,nf_explicit);
          end;
      end;


    procedure infer_operand(n:tnode;isnamedconst:boolean);
      var
        valuedef : tdef;
      begin
        if (n.nodetype<>ordconstn) or
           not assigned(n.resultdef) or
           not is_integer(n.resultdef) then
          exit;
        { a constant declared as "c = 5" is as the literal, and has the type that has: one declared
          from a typecast to just that type cannot be told from it. MaxInt is a Longint in Delphi }
        int_to_type(tordconstnode(n).value,valuedef);
        if not isnamedconst or
           (n.resultdef<>valuedef) or
           (tordconstnode(n).value=high(longint)) then
          include(n.flags,nf_explicit);
      end;


    { replaces the integer constant n by one without a type of its own }
    procedure make_untyped_const(var n:tnode);
      var
        hp : tnode;
      begin
        hp:=genintconstnode(tordconstnode(n).value);
        hp.fileinfo:=n.fileinfo;
        n.free;
        n:=hp;
        typecheckpass(n);
      end;


    procedure infer_size(var n:tnode);
      begin
        typecheckpass(n);
        if is_constintnode(n) then
          make_untyped_const(n);
      end;


    procedure infer_default(var n:tnode;def:tdef);
      var
        hp : tnode;
      begin
        typecheckpass(n);
        if not(def.typ in [orddef,floatdef,stringdef]) or
           not is_constnode(n) then
          exit;
        { the empty string has no type of its own }
        if n.resultdef<>def then
          begin
            n:=ctypeconvnode.create_internal(n,def);
            typecheckpass(n);
          end;
        { has a type already, so that the type check does not fold it }
        hp:=ctypeconvnode.create_internal(n,def);
        hp.fileinfo:=n.fileinfo;
        ttypeconvnode(hp).convtype:=tc_equal;
        hp.resultdef:=def;
        n:=hp;
      end;


    procedure strip_infer_default(var n:tnode);
      var
        hp : tnode;
      begin
        if (n.nodetype<>typeconvn) or
           not(nf_internal in n.flags) or
           (ttypeconvnode(n).convtype<>tc_equal) or
           not is_constnode(ttypeconvnode(n).left) or
           (ttypeconvnode(n).left.resultdef<>n.resultdef) then
          exit;
        hp:=ttypeconvnode(n).left;
        ttypeconvnode(n).left:=nil;
        n.free;
        n:=hp;
      end;


    { the operation n of type def, whose operands are constants of that type }
    procedure fold_operation(var n:tnode;def:tdef);
      var
        hp : tnode;
        nt : tnodetype;
        value : TConstExprInt;
      begin
        nt:=n.nodetype;
        { a division by -1 becomes a negation, whose value can be outside the type }
        if nt=divn then
          n.resultdef:=nil;
        { a shift takes the count and gives the bits its type has }
        hp:=n.simplify(nt in [shln,shrn]);
        if not assigned(hp) then
          exit;
        typecheckpass(hp);
        hp.fileinfo:=n.fileinfo;
        n.free;
        n:=hp;
        if n.nodetype<>ordconstn then
          exit;
        value:=tordconstnode(n).value;
        if (nt=notn) and
           (def=u32inttype) then
          tordconstnode(n).value:=value and $ffffffff;
        if (def.size=8) and
           (nt in [addn,subn,muln,divn,unaryminusn]) and
           ((value<torddef(def).low) or (value>torddef(def).high)) then
          Message(parser_e_arithmetic_operation_overflow);
        { an operation of 64 bits gives its type, a negated constant is a new one }
        if (def.size=8) and
           (nt<>unaryminusn) then
          begin
            inserttypeconv_internal(n,def);
            include(n.flags,nf_explicit);
          end
        else
          make_untyped_const(n);
      end;


{$ifdef cpu64bitalu}
    { the operation n of the 32-bit type def, with overflow checking: the code generators of 64-bit
      CPUs check 64-bit operations only }
    procedure check_overflow(var n:tnode;def:tdef);
      var
        block : tblocknode;
        stat : tstatementnode;
        temp : ttempcreatenode;
        wide : tdef;
      begin
        if (n.nodetype=muln) and (def=u32inttype) then
          wide:=u64inttype
        else
          wide:=s64inttype;
        inserttypeconv_internal(tunarynode(n).left,wide);
        if n.nodetype<>unaryminusn then
          inserttypeconv_internal(tbinarynode(n).right,wide);
        n.resultdef:=wide;
        exclude(n.localswitches,cs_check_overflow);
        block:=internalstatements(stat);
        block.fileinfo:=n.fileinfo;
        { no create_value: a copy of such a node loses the value in a PPU }
        temp:=ctempcreatenode.create(wide,wide.size,tt_persistent,true);
        addstatement(stat,temp);
        addstatement(stat,cassignmentnode.create_internal(ctemprefnode.create(temp),n));
        addstatement(stat,cifnode.create_internal(
          caddnode.create_internal(unequaln,
            ctemprefnode.create(temp),
            ctypeconvnode.create_internal(ctypeconvnode.create_internal(ctemprefnode.create(temp),def),wide)),
          ccallnode.createintern('fpc_overflow',nil),nil));
        addstatement(stat,ctempdeletenode.create_normal_temp(temp));
        addstatement(stat,ctypeconvnode.create_internal(ctemprefnode.create(temp),def));
        n:=block;
        typecheckpass(n);
      end;
{$endif cpu64bitalu}


    { n is an operation whose operands have type def: computes it in that type }
    procedure infer_typed_operation(var n:tnode;def:tdef;isconst:boolean);
      begin
        if isconst then
          begin
            n.resultdef:=def;
            fold_operation(n,def);
          end
{$ifdef cpu64bitalu}
        else if (def.size=4) and
           (cs_check_overflow in n.localswitches) and
           (n.nodetype in [addn,subn,muln,divn,unaryminusn]) then
          check_overflow(n,def)
{$endif cpu64bitalu}
        { some operations are left to their node, which computes them in the native integer type }
        else if
{$ifdef cpuno32bitops}
           (def.size<8) or
{$endif cpuno32bitops}
           ((n.nodetype=modn) and (mdnf_isomod in tmoddivnode(n).moddivnodeflags)) then
          begin
            typecheckpass(n);
            inserttypeconv_internal(n,def);
          end
        else
          n.resultdef:=def;
      end;


    procedure infer_int_binary(var n:tnode);
      var
        p : tbinarynode;
        def : tdef;
        isconst : boolean;
      begin
        p:=tbinarynode(n);
        set_varstate(p.left,vs_read,[vsf_must_be_valid]);
        set_varstate(p.right,vs_read,[vsf_must_be_valid]);
        isconst:=is_constintnode(p.left) and is_constintnode(p.right);
        if n.nodetype in [shln,shrn] then
          begin
            def:=int_class(int_def(p.left));
            { a constant count is taken modulo the number of bits, whatever the CPU does }
            if is_constintnode(p.right) then
              tordconstnode(p.right).value:=tordconstnode(p.right).value and (def.size*8-1);
            inserttypeconv(p.right,sinttype);
          end
        else
          begin
            if n.nodetype in [andn,orn,xorn] then
              def:=bitwise_def(n.nodetype,p.left,p.right)
            else
              def:=inferred_common_int_def(p.left,p.right);
            if (def=s64inttype) and
               (sinttype.size<8) and
               not is_64bitint(p.left.resultdef) and
               not is_64bitint(p.right.resultdef) and
               not isconst and
               (n.nodetype<>subn) then
              CGMessagePos(n.fileinfo,type_h_mixed_signed_unsigned);
            inserttypeconv_internal(p.right,def);
          end;
        inserttypeconv_internal(p.left,def);
        infer_typed_operation(n,def,isconst);
      end;


    procedure infer_int_unary(var n:tnode);
      var
        p : tunarynode;
        def : tdef;
        isconst : boolean;
      begin
        p:=tunarynode(n);
        isconst:=is_constintnode(p.left);
        { "not" keeps the type of a variable, whatever its size }
        if (n.nodetype=notn) and
           not isconst then
          begin
            typecheckpass(n);
            exit;
          end;
        set_varstate(p.left,vs_read,[vsf_must_be_valid]);
        def:=int_class(int_def(p.left));
        { a negated Cardinal needs a sign }
        if (n.nodetype=unaryminusn) and
           (def=u32inttype) then
          def:=s64inttype;
        if n.nodetype=unaryplusn then
          begin
            if not isconst then
              inserttypeconv_internal(p.left,def);
            n:=p.left;
            p.left:=nil;
            p.free;
            exit;
          end;
        inserttypeconv_internal(p.left,def);
        infer_typed_operation(n,def,isconst);
      end;


    { whether n is a real constant with a type of its own }
    function is_typed_real(n:tnode):boolean;
      begin
        result:=(n.nodetype=realconstn) and
          (nf_explicit in n.flags);
      end;


    procedure infer_operation(var n:tnode);
      var
        oldpos : tfileposinfo;
        typed : boolean;
      begin
        oldpos:=current_filepos;
        current_filepos:=n.fileinfo;
        case n.nodetype of
          addn,subn,muln,divn,modn,andn,orn,xorn,shln,shrn,slashn :
            begin
              typecheckpass(tbinarynode(n).left);
              typecheckpass(tbinarynode(n).right);
              if (n.nodetype=slashn) or
                 (tbinarynode(n).left.nodetype=realconstn) or
                 (tbinarynode(n).right.nodetype=realconstn) then
                begin
                  if is_constnode(tbinarynode(n).left) and
                     is_constnode(tbinarynode(n).right) then
                    begin
                      typed:=is_typed_real(tbinarynode(n).left) or
                        is_typed_real(tbinarynode(n).right);
                      typecheckpass(n);
                      if typed and
                         (n.nodetype=realconstn) then
                        include(n.flags,nf_explicit);
                    end;
                end
              else
                begin
                  maybe_call_procvar(tbinarynode(n).left,true);
                  maybe_call_procvar(tbinarynode(n).right,true);
                  if is_integer(tbinarynode(n).left.resultdef) and
                     is_integer(tbinarynode(n).right.resultdef) then
                    infer_int_binary(n);
                end;
            end;
          unaryminusn,unaryplusn,notn :
            begin
              typecheckpass(tunarynode(n).left);
              if is_integer(tunarynode(n).left.resultdef) then
                infer_int_unary(n);
            end;
          else
            ;
        end;
        current_filepos:=oldpos;
      end;

end.
