{
    Copyright (c) 2026 by Thorsten Engler

    Parses inline variable and constant declarations in statement blocks
    (modeswitch inlinevars)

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
unit pinlvar;

{$i fpcdefs.inc}

interface

    uses
      cclasses,
      globtype,
      symconst,symtype,symsym,symtable,
      defcmp,node;

    type

      { the declarations of one statement list, or of a declaration that is a statement on
        its own: their names are visible until the end of the list }
      pinlinescope = ^tinlinescope;
      tinlinescope = record
        { nil before the first declaration }
        names : tscopesymtable;
        decls : tfplist;
        { the number of statements of the list parsed so far }
        count : longint;
        { current_exceptblock as it was before a declaration of the list changed it }
        oldexceptblock : integer;
        exceptblockchanged : boolean;
      end;


    procedure init_inline_scope(out scope:tinlinescope);

    { a load of an inline variable for its declaration's own code, which may also write an
      inline constant }
    function inline_var_load(vs:tabstractnormalvarsym):tnode;

    { whether the managed vs is finalized at the end of its scope, by a try..finally around what
      follows its declaration }
    function inline_var_has_region(vs:tabstractnormalvarsym):boolean;

    { whether a goto may neither enter nor leave the part of a list behind a declaration of def }
    procedure inline_protect_jumps(def:tdef);

    { creates an inline variable (an inline constant if isconst) and makes its name visible in
      names, which it creates if there is none }
    function inline_var_declare(const orgname:TIDString;const namepos:tfileposinfo;def:tdef;isconst:boolean;var names:tscopesymtable):tabstractnormalvarsym;

    { creates an inline constant without storage whose value is p, which the caller frees, and
      makes its name visible in names, which it creates if there is none }
    procedure inline_const_declare(const orgname:TIDString;const namepos:tfileposinfo;p:tnode;var names:tscopesymtable);

    { the end of the statement list the names were declared in }
    procedure inline_forget_names(var names:tscopesymtable);

    { where the m_tp_procvar switch makes a procedural variable without parentheses a call,
      calls the procedural value of a function type that initializes an inline variable of
      inferred type, a bound of "for var" (forbound) or the collection of "for var .. in", so
      that the variable takes the function's result type }
    procedure inline_call_procvar_value(var n:tnode;forbound:boolean);

    { the type of the variable of "for var x := hfrom to hto" }
    function for_var_def(hfrom,hto:tnode):tdef;

    { the type of the variable of "for var x in expr" }
    function forin_element_def(expr:tnode):tdef;

    { reads the type of an inline variable, the current token being the colon before it }
    procedure inline_var_type(forloop:boolean;out def:tdef);

    { parses an inline "var" or "const" declaration of scope, inlist when it is a statement
      of scope's statement list; returns the node that initializes its variables }
    function inline_declaration(scope:pinlinescope;inlist:boolean):tnode;

    { ends scope }
    procedure close_inline_scope(var scope:tinlinescope;first:tnode);


implementation

    uses
       { common }
       cutils,
       { global }
       globals,verbose,constexp,compinnr,
       systems,
       { symtable }
       symbase,symdef,symcpu,symutil,defutil,
       { pass 1 }
       pass_1,
       nutils,ngenutil,nbas,ncnv,ncon,nld,nflw,ninl,nmem,ninfer,
       { parser }
       scanner,tokens,
       pbase,ptype,pexpr,pdecl,pdecsub,pparautl,procdefutil,
       { codegen }
       procinfo;


    type
      { one name of a "var" or "const" declaration of a statement block }
      pinlinedecl = ^tinlinedecl;
      tinlinedecl = record
        vs : tabstractnormalvarsym;
        { the statement of the declaration's node that initializes vs if it is managed; an
          initial value and the further names of the declaration follow }
        initstatement : tstatementnode;
        { 1-based position in its statement list of the statement holding the declaration;
          0 when the declaration is a statement on its own (the branch of an if, ...) }
        listindex : longint;
      end;


    procedure init_inline_scope(out scope:tinlinescope);
      begin
        scope.names:=nil;
        scope.decls:=nil;
        scope.count:=0;
        scope.oldexceptblock:=0;
        scope.exceptblockchanged:=false;
      end;


    function inline_var_load(vs:tabstractnormalvarsym):tnode;
      begin
        result:=cloadnode.create(vs,vs.owner);
        include(tloadnode(result).loadnodeflags,loadnf_isinternal_ignoreconst);
      end;


    function inline_var_has_region(vs:tabstractnormalvarsym):boolean;
      begin
        result:=false;
        { an [Unsafe] reference is never released, and some targets finalize nothing }
        if vs.is_unsafe_ref or
           (target_info.system in systems_garbage_collected_managed_types) then
          exit;
        { one that an anonymous function uses lives as long as the function }
        result:=not vs.is_captured;
      end;


    { as if the declaration were in a try..finally of its own, whether it gets one or not }
    procedure inline_protect_jumps(def:tdef);
      begin
        if is_managed_type(def) then
          begin
            inc(exceptblockcounter);
            current_exceptblock:=exceptblockcounter;
          end;
      end;


    { makes the name of sym visible in names, which it creates if there is none; st, the
      routine's symtable, owns sym }
    procedure inline_insert_sym(sym:tsym;st:tsymtable;const namepos:tfileposinfo;var names:tscopesymtable);
      var
        oldfilepos : tfileposinfo;
      begin
        oldfilepos:=current_filepos;
        current_filepos:=namepos;
        sym.fileinfo:=namepos;
        if not assigned(names) then
          begin
            names:=tscopesymtable.create(st);
            names.push;
          end;
        names.addsym(sym);
        st.insertsym(sym,false);
        current_filepos:=oldfilepos;
      end;


    function inline_var_declare(const orgname:TIDString;const namepos:tfileposinfo;def:tdef;isconst:boolean;var names:tscopesymtable):tabstractnormalvarsym;
      var
        st : tsymtable;
        vsp : tvarspez;
      begin
        { the locals of a unit's initialization or finalization and of the main program
          are in the static symtable }
        st:=current_procinfo.procdef.localst;
        if isconst then
          vsp:=vs_const
        else
          vsp:=vs_value;
        if st.symtabletype=localsymtable then
          result:=clocalvarsym.create(orgname,vsp,def,[])
        else
          result:=cstaticvarsym.create(orgname,vsp,def,[]);
        result.is_blocklocal:=true;
        { the name the symtable keeps it under is made of its id }
        result.register_sym;
        inline_insert_sym(result,st,namepos,names);
        if (result.typ=staticvarsym) and (def.typ<>errordef) then
          cnodeutils.insertbssdata(tstaticvarsym(result));
      end;


    procedure inline_const_declare(const orgname:TIDString;const namepos:tfileposinfo;p:tnode;var names:tscopesymtable);
      var
        sym : tconstsym;
        oldtokenpos : tfileposinfo;
      begin
        oldtokenpos:=current_tokenpos;
        current_tokenpos:=namepos;
        sym:=create_constant_sym(orgname,p);
        current_tokenpos:=oldtokenpos;
        { an error is reported already }
        if not assigned(sym) then
          exit;
        sym.is_blocklocal:=true;
        inline_insert_sym(sym,current_procinfo.procdef.localst,namepos,names);
      end;


    { whether an inline constant with the initial value n is a constant without storage, one that
      can be used in a constant expression. In Delphi it never is }
    function inline_is_true_const(n:tnode):boolean;
      begin
        result:=false;
        if m_delphi in current_settings.modeswitches then
          exit;
        case n.nodetype of
          ordconstn,
          setconstn:
{$ifdef jvm}
            { enumerations and sets are objects created at run time }
            result:=not(n.resultdef.typ in [enumdef,setdef]);
{$else jvm}
            result:=true;
{$endif jvm}
          stringconstn,
          realconstn,
          pointerconstn,
          niln:
            result:=true;
          inlinen:
            { of a generic parameter: the value is known once it is specialized }
            result:=parse_generic and
              (tinlinenode(n).inlinenumber in [in_sizeof_x,in_bitsizeof_x]);
          else
            result:=nf_generic_para in n.flags;
        end;
      end;


    procedure inline_forget_names(var names:tscopesymtable);
      begin
        if assigned(names) then
          begin
            symtablestack.remove(names);
            names.free;
            names:=nil;
          end;
      end;


    { the default string and character types of the current mode }
    function inline_string_def:tdef;
      begin
        if cs_refcountedstrings in current_settings.localswitches then
          begin
            if m_default_unicodestring in current_settings.modeswitches then
              result:=cunicodestringtype
            else
              result:=cansistringtype;
          end
        else
          result:=cshortstringtype;
      end;


    function inline_char_def(const v:TConstExprInt):tdef;
      begin
        if (m_default_unicodestring in current_settings.modeswitches) or (v>255) then
          result:=cwidechartype
        else
          result:=cansichartype;
      end;


    { the function reference type of the anonymous function pd, as "reference to" with pd's
      signature would declare it }
    function inline_funcref_def(pd:tprocdef):tdef;
      var
        oldsymtablestack : tsymtablestack;
      begin
        { as for a declared one ("reference to" needs the modeswitch) }
        if not(m_function_references in current_settings.modeswitches) then
          begin
            Message(parser_e_inline_var_no_type);
            exit(generrordef);
          end;
        { not owned by any symtable: adjust_funcref frees it once it made the interface }
        oldsymtablestack:=symtablestack;
        symtablestack:=nil;
        result:=pd.getcopyas(procvardef,pc_normal_no_hidden,'',false);
        symtablestack:=oldsymtablestack;
        tprocvardef(result).parast.symtablelevel:=normal_function_level;
        tprocvardef(result).procoptions:=tprocvardef(result).procoptions-[po_anonymous,po_delphi_nested_cc]+[po_is_function_ref];
        if adjust_funcref(result,nil,nil) and (current_scanner.replay_stack_depth=0) then
          result.register_def;
      end;


    { the type of an element of an array constructor whose elements have type def; the
      elements of one of anonymous functions are function references of the first one's
      signature. A character or string element that is not a constant keeps its type }
    function inline_element_def(def:tdef;allconst:boolean):tdef;
      begin
        result:=def;
        if (def.typ=procdef) and (po_anonymous in tprocdef(def).procoptions) then
          result:=inline_funcref_def(tprocdef(def))
        else if not allconst then
          exit
        else if is_anychar(def) then
          begin
            if not is_widechar(def) then
              result:=inline_char_def(0);
          end
        else if is_chararray(def) or is_shortstring(def) then
          result:=inline_string_def;
      end;


    { whether every element of the array constructor n is a constant }
    function inline_all_const_elements(n:tnode):boolean;
      var
        hp : tnode;
      begin
        result:=true;
        if n.nodetype<>arrayconstructorn then
          exit;
        hp:=n;
        while assigned(hp) and (hp.nodetype=arrayconstructorn) do
          begin
            if assigned(tarrayconstructornode(hp).left) and
               not is_constnode(tarrayconstructornode(hp).left) then
              exit(false);
            hp:=tarrayconstructornode(hp).right;
          end;
      end;


    { the string type that holds all elements of the array constructor n, if the first one is a
      character and a string follows: "['a', 'bob']" is an array of strings, as "['bob', 'a']" is.
      Nil for any other constructor }
    function inline_text_element_def(n:tnode):tdef;
      var
        hp,el : tnode;
        def : tdef;
        wide : boolean;
      begin
        result:=nil;
        if not assigned(tarrayconstructornode(n).left) or
           not is_anychar(tarrayconstructornode(n).left.resultdef) then
          exit;
        wide:=false;
        hp:=n;
        while assigned(hp) do
          begin
            el:=tarrayconstructornode(hp).left;
            def:=el.resultdef;
            if is_anychar(def) then
              begin
                if el.nodetype=ordconstn then
                  wide:=wide or (tordconstnode(el).value>255)
                else
                  wide:=wide or is_widechar(def);
              end
            else if is_conststring_array(def) or
               ((el.nodetype=stringconstn) and
                not(nf_explicit in el.flags) and
                (tstringconstnode(el).cst_type in [cst_conststring,cst_shortstring])) then
              begin
                { a constant adapts to a string type that is not limited in length }
                if not assigned(result) or is_shortstring(result) then
                  result:=inline_string_def;
              end
            else if def.typ<>stringdef then
              exit(nil)
            else if not assigned(result) then
              result:=def
            else if not equal_defs(result,def) then
              begin
                if is_shortstring(def) then
                  begin
                    if is_shortstring(result) then
                      result:=cshortstringtype;
                  end
                else if is_shortstring(result) then
                  result:=def
                else
                  { also for two ansistrings of different code pages }
                  result:=cunicodestringtype;
              end;
            hp:=tarrayconstructornode(hp).right;
          end;
        if assigned(result) and wide and not is_wide_or_unicode_string(result) then
          result:=cunicodestringtype;
      end;


    { whether def is what a type parameter of the routine being compiled, of a routine it is
      nested in, or of a structure one of them belongs to stands for in this specialization }
    function is_specialized_param_def(def:tdef):boolean;forward;


    { the type a value of type def, which is no constant without a type, gives a variable: in
      Delphi an Extended for every real value but one of a type parameter. Currency and Comp stay
      what they are, as in Delphi for Win64 }
    function inline_value_def(def:tdef):tdef;
      begin
        result:=def;
        if (m_delphi in current_settings.modeswitches) and
           (def.typ=floatdef) and
           not is_currency(def) and
           not is_fpucomp(def) and
           not is_specialized_param_def(def) then
          result:=pbestrealtype^;
      end;


    { the type of the elements of the array constructor n, nil or void if it has none }
    function constructor_element_def(n:tnode):tdef;
      begin
        result:=tarraydef(n.resultdef).elementdef;
        if n.nodetype=arrayconstructorn then
          begin
            result:=inferred_element_def(n);
            if assigned(result) then
              exit(inline_value_def(result));
            result:=inline_text_element_def(n);
            if assigned(result) then
              exit;
            result:=tarraydef(n.resultdef).elementdef;
          end;
        if assigned(result) and not is_void(result) then
          result:=inline_value_def(inline_element_def(result,inline_all_const_elements(n)));
      end;


    function is_specialized_param_def(def:tdef):boolean;
      var
        pi : tprocinfo;
        sdef : tstoreddef;
        i : longint;
        sym : tsym;
      begin
        result:=false;
        pi:=current_procinfo;
        while assigned(pi) do
          begin
            sdef:=pi.procdef;
            while assigned(sdef) do
              begin
                if assigned(sdef.genericparas) then
                  for i:=0 to sdef.genericparas.count-1 do
                    begin
                      sym:=tsym(sdef.genericparas[i]);
                      if (sym.typ=typesym) and (ttypesym(sym).typedef=def) then
                        exit(true);
                    end;
                if assigned(sdef.owner) and
                   (sdef.owner.symtabletype in [objectsymtable,recordsymtable]) then
                  sdef:=tstoreddef(sdef.owner.defowner)
                else
                  sdef:=nil;
              end;
            pi:=pi.parent;
          end;
      end;


    procedure inline_call_procvar_value(var n:tnode;forbound:boolean);
      var
        resdef : tdef;
      begin
        if not(m_tp_procvar in current_settings.modeswitches) or
           not assigned(n.resultdef) then
          exit;
        case n.resultdef.typ of
          procvardef:
            begin
              if is_block(n.resultdef) then
                exit;
              resdef:=tprocvardef(n.resultdef).returndef;
            end;
          objectdef:
            begin
              if not is_funcref(n.resultdef) then
                exit;
              resdef:=get_invoke_procdef(tobjectdef(n.resultdef)).returndef;
            end;
          else
            exit;
        end;
        if is_void(resdef) then
          exit;
        { a loop converts a bound to its variable's type, and that conversion calls a
          procedural result once more: such a bound is left as it is, and so refused }
        if forbound and ((resdef.typ=procvardef) or is_invokable(resdef)) then
          exit;
        { the result of a call is not called again ("var x := f", f returning a procedural type,
          gives x that type), but any other value is: a variable, a field, an element, a
          dereference, a typecast, a property, a conditional expression }
        if (n.nodetype=calln) and not(nf_isproperty in n.flags) then
          exit;
        { a value of a type parameter keeps it, as the generic's template does }
        if is_specialized_param_def(n.resultdef) then
          exit;
        maybe_call_procvar(n,true);
      end;


    { whether n is the address of an overloaded routine that nothing selected an overload of:
      its type is the one of the overload declared first. A typecast gives it a type. (In a
      mode with tp procvars the address is a plain pointer) }
    function is_overloaded_proc_addr(n:tnode):boolean;
      var
        hp : tnode;
      begin
        result:=false;
        if (n.nodetype<>typeconvn) or
           (n.resultdef.typ<>procvardef) or
           (ttypeconvnode(n).convtype<>tc_proc_2_procvar) or
           { a typecast to an equal type leaves only its type, which has a name, unlike the
             one made for the address }
           assigned(n.resultdef.typesym) then
          exit;
        hp:=ttypeconvnode(n).left;
        result:=(hp.nodetype=loadn) and
          (tloadnode(hp).symtableentry.typ=procsym) and
          (tprocsym(tloadnode(hp).symtableentry).procdeflist.count>1);
      end;


    { the type "var x := n" gives x, following Delphi's rules: a constant takes its type
      from its value, an array constructor makes a dynamic array, an anonymous function makes a
      function reference; generrordef, with an error given, if n has no type a variable can take }
    function inline_var_def(n:tnode):tdef;
      var
        eldef : tdef;
      begin
        result:=n.resultdef;
        if not assigned(result) or (result.typ=errordef) then
          exit(generrordef);
        if (result.typ=procdef) and (po_anonymous in tprocdef(result).procoptions) then
          exit(inline_funcref_def(tprocdef(result)));
        if n.nodetype=typen then
          begin
            if is_class(result) then
              exit(cclassrefdef.create(result));
            Message(parser_e_inline_var_no_type);
            exit(generrordef);
          end;
        if is_void(result) or (result.typ=procdef) or is_overloaded_proc_addr(n) then
          begin
            Message(parser_e_inline_var_no_type);
            exit(generrordef);
          end;
        { a string constant, also one folded from characters ('a'+'b', which FPC types as
          a shortstring), unless it is typecast explicitly }
        if (n.nodetype=stringconstn) and
           not(nf_explicit in n.flags) and
           (tstringconstnode(n).cst_type in [cst_conststring,cst_shortstring]) then
          exit(inline_string_def);
        case result.typ of
          orddef:
            if is_integer(result) then
              result:=inferred_int_def(n)
            else if is_anychar(result) and not(nf_explicit in n.flags) then
              begin
                if n.nodetype=ordconstn then
                  result:=inline_char_def(tordconstnode(n).value)
                { a character of a string constant, 'abc'[1] (indexing types a constant longer
                  than 255 characters as an ansistring), unless the constant is typecast
                  explicitly: shortstring('ab')[1] is an ansichar }
                else if (n.nodetype=vecn) and
                   (tvecnode(n).left.nodetype=stringconstn) and
                   not(nf_explicit in tvecnode(n).left.flags) and
                   (tstringconstnode(tvecnode(n).left).cst_type in [cst_conststring,cst_shortstring,cst_ansistring]) then
                  result:=inline_char_def(0);
              end;
          floatdef:
            if (n.nodetype=realconstn) and
               not(nf_explicit in n.flags) then
              result:=pbestrealtype^
            else
              result:=inline_value_def(result);
          arraydef:
            if is_array_constructor(result) then
              begin
                eldef:=constructor_element_def(n);
                if assigned(eldef) and (eldef.typ=errordef) then
                  exit(generrordef);
                { a routine other than an anonymous function is no type an element can have }
                if not assigned(eldef) or is_void(eldef) or (eldef.typ=procdef) then
                  begin
                    Message(parser_e_inline_var_no_type);
                    exit(generrordef);
                  end;
                result:=carraydef.create(0,-1,sizesinttype);
                include(tarraydef(result).arrayoptions,ado_IsDynamicArray);
                tarraydef(result).elementdef:=eldef;
              end
            { a statement expression of string constants has the type of the longest of them,
              a string constant's char array: a string, as the constant on its own is (a
              variable declared with that array type, "type of 'abc'", is no blockn) }
            else if (n.nodetype=blockn) and is_conststring_array(result) then
              result:=inline_string_def;
          setdef:
            { an empty set, [] + [], has no element type }
            if not assigned(tsetdef(result).elementdef) then
              begin
                Message(parser_e_inline_var_no_type);
                exit(generrordef);
              end;
          else
            ;
        end;
      end;


    { the common type of the bounds }
    function for_var_def(hfrom,hto:tnode):tdef;
      var
        todef : tdef;
      begin
        if (hfrom.resultdef.typ=errordef) or (hto.resultdef.typ=errordef) then
          exit(generrordef);
        if is_integer(hfrom.resultdef) and is_integer(hto.resultdef) then
          result:=inferred_common_int_def(hfrom,hto)
        else
          begin
            result:=inline_var_def(hfrom);
            { characters: a wide bound makes the counter wide, as in Delphi }
            if is_anychar(result) and not is_widechar(result) and is_anychar(hto.resultdef) then
              begin
                todef:=inline_var_def(hto);
                if is_widechar(todef) then
                  result:=todef;
              end;
          end;
      end;


    function forin_element_def(expr:tnode):tdef;
      var
        pd : tprocdef;
        helperdef : tobjectdef;
        current : tpropertysym;
        ambiguous : boolean;
      begin
        result:=nil;
        if expr.resultdef.typ=errordef then
          exit(generrordef);
        { in a generic, the type is known once it is specialized }
        if expr.resultdef.typ=undefineddef then
          exit(expr.resultdef);
        if expr.nodetype=typen then
          result:=expr.resultdef
        { the loop takes an enumerator operator before anything else; two that take the value
          equally well and differ in their Current leave the type to the declaration }
        else if assigned(search_enumerator_operator(expr.resultdef,nil,result,ambiguous)) then
          begin
            if ambiguous then
              begin
                Message(parser_e_inline_var_no_type);
                result:=generrordef;
              end;
            exit;
          end
        { a string constant, unless it is typecast explicitly: then its string type decides }
        else if (expr.nodetype=stringconstn) and
           not(nf_explicit in expr.flags) and
           (tstringconstnode(expr).cst_type in [cst_conststring,cst_shortstring,cst_ansistring]) then
          result:=inline_char_def(0)
        else
          case expr.resultdef.typ of
            stringdef:
              if is_wide_or_unicode_string(expr.resultdef) then
                result:=cwidechartype
              else
                result:=cansichartype;
            arraydef:
              if is_array_constructor(expr.resultdef) then
                begin
                  result:=constructor_element_def(expr);
                  if assigned(result) and is_void(result) then
                    result:=nil;
                end
              else
                result:=tarraydef(expr.resultdef).elementdef;
            setdef:
              result:=tsetdef(expr.resultdef).elementdef;
            objectdef,recorddef:
              begin
                pd:=nil;
                if search_last_objectpascal_helper(tabstractrecorddef(expr.resultdef),nil,helperdef) then
                  repeat
                    pd:=helperdef.search_enumerator_get;
                    helperdef:=helperdef.childof;
                  until (pd<>nil) or (helperdef=nil);
                if pd=nil then
                  pd:=tabstractrecorddef(expr.resultdef).search_enumerator_get;
                if pd<>nil then
                  begin
                    current:=tpropertysym(tabstractrecorddef(pd.returndef).search_enumerator_current);
                    if assigned(current) then
                      result:=current.propdef;
                  end;
              end;
            else
              ;
          end;
        if not assigned(result) then
          begin
            Message(parser_e_inline_var_no_type);
            result:=generrordef;
          end;
        result:=inline_value_def(result);
      end;


    { as a var section reads it: "^T" is a pointer type, and an anonymous procedure type takes
      its directives and calling convention; in a for loop a type identifier is read on its
      own, so that the "in" after it is not taken as part of the type }
    procedure inline_var_type(forloop:boolean;out def:tdef);
      var
        old_block_type : tblock_type;
        typepos : tfileposinfo;
      begin
        old_block_type:=block_type;
        { before the colon is consumed: the token after it is scanned as part of a type }
        block_type:=bt_var_type;
        consume(_COLON);
        typepos:=current_tokenpos;
        if forloop and (current_scanner.token=_ID) and (current_scanner.idtoken<>_REFERENCE) then
          single_type(def,[stoAllowSpecialization])
        else
          read_anon_type(def,false,nil);
        block_type:=old_block_type;
        maybe_guarantee_record_typesym(def,current_procinfo.procdef.localst);
        if ((def.typ=procvardef) or is_funcref(def)) and (def.typesym=nil) then
          begin
            parse_proctype_directives(def,true);
            if (def.typ=procvardef) and (po_is_function_ref in tprocvardef(def).procoptions) then
              begin
                if not(m_function_references in current_settings.modeswitches) and
                   not(po_is_block in tprocvardef(def).procoptions) then
                  messagepos(typepos,sym_e_error_in_type_def)
                else
                  begin
                    adjust_funcref(def,nil,nil);
                    if current_scanner.replay_stack_depth=0 then
                      def.register_def;
                  end;
              end;
            if def.typ=procvardef then
              handle_calling_convention(def,hcc_default_actions_intf)
            else
              handle_calling_convention(def,hcc_default_actions_intf_struct);
          end;
      end;


    function inline_declaration(scope:pinlinescope;inlist:boolean):tnode;
      var
        isconst : boolean;
        orgnames : array of TIDString;
        namepos : array of tfileposinfo;
        hdef : tdef;
        initexpr,
        assignnode,
        target : tnode;
        decl : pinlinedecl;
        vars : array of tabstractnormalvarsym;
        stat : tstatementnode;
        i : longint;
        attrs : trtti_attribute_list;
        oldblocktype : tblock_type;

        procedure declare_names;
          var
            k : longint;
          begin
            setlength(vars,length(orgnames));
            for k:=0 to high(vars) do
              vars[k]:=inline_var_declare(orgnames[k],namepos[k],hdef,isconst,scope^.names);
            { a list of attributes is for every variable the declaration names, as in a var section }
            if not assigned(attrs) then
              exit;
            for k:=0 to high(vars)-1 do
              trtti_attribute_list.copyandbind(attrs,vars[k].rtti_attribute_list);
            trtti_attribute_list.bind(attrs,vars[high(vars)].rtti_attribute_list);
            for k:=0 to high(vars) do
              vars[k].check_weak_attribute;
          end;

      begin
        isconst:=current_scanner.token=_CONST;
        consume(current_scanner.token);
        attrs:=nil;
        if not isconst and
           (current_scanner.token=_LECKKLAMMER) and
           (m_prefixed_attributes in current_settings.modeswitches) then
          begin
            { the attribute classes are read as types, as in a type section }
            oldblocktype:=block_type;
            block_type:=bt_type;
            while current_scanner.token=_LECKKLAMMER do
              parse_rttiattributes(attrs);
            block_type:=oldblocktype;
          end;
        orgnames:=nil;
        namepos:=nil;
        { an inline constant declares a single name }
        repeat
          setlength(orgnames,length(orgnames)+1);
          setlength(namepos,length(namepos)+1);
          orgnames[high(orgnames)]:=current_scanner.orgpattern;
          namepos[high(namepos)]:=current_tokenpos;
          consume(_ID);
        until isconst or not try_to_consume(_COMMA);
        vars:=nil;
        assignnode:=nil;
        if current_scanner.token=_COLON then
          begin
            inline_var_type(false,hdef);
            { the names are visible in the initial value }
            declare_names;
            if isconst or (current_scanner.token in [_ASSIGNMENT,_EQ]) then
              begin
                { typechecked, so that the initial value is read for the variable's type (a
                  procedure variable takes "Foo" as the routine, not as a call); only when
                  there is an initial value, since the typecheck counts a use }
                target:=inline_var_load(vars[0]);
                typecheckpass(target);
                if isconst then
                  assignnode:=assignment_to(target,_EQ)
                else
                  begin
                    if length(orgnames)>1 then
                      Message(parser_e_inline_var_multi_init);
                    assignnode:=assignment_to(target,_ASSIGNMENT);
                  end;
              end;
          end
        else
          begin
            if isconst then
              consume(_EQ)
            else
              consume(_ASSIGNMENT);
            if length(orgnames)>1 then
              Message(parser_e_inline_var_multi_init);
            initexpr:=comp_expr([ef_accept_equal,ef_infer_type]);
            inline_call_procvar_value(initexpr,false);
            { only in Delphi an inline constant is always a variable, with a type }
            if isconst and
               not(m_delphi in current_settings.modeswitches) then
              strip_infer_default(initexpr);
            if isconst and
               not(tnf_error in initexpr.transientflags) and
               inline_is_true_const(initexpr) then
              begin
                inline_const_declare(orgnames[0],namepos[0],initexpr,scope^.names);
                initexpr.free; // no nil needed
                exit(cnothingnode.create);
              end;
            { an error in the expression is reported already }
            if tnf_error in initexpr.transientflags then
              hdef:=generrordef
            else
              hdef:=inline_var_def(initexpr);
            declare_names;
            if hdef.typ=errordef then
              initexpr.free // no nil needed
            else
              assignnode:=cassignmentnode.create(inline_var_load(vars[0]),initexpr);
          end;
        if inlist then
          begin
            if not scope^.exceptblockchanged then
              begin
                scope^.oldexceptblock:=current_exceptblock;
                scope^.exceptblockchanged:=true;
              end;
            inline_protect_jumps(hdef);
          end;
        if not assigned(scope^.decls) then
          scope^.decls:=tfplist.create;
        { every name is a declaration of its own, with a statement of its own for its
          initialization: close_inline_scope then makes the finalization of an earlier name
          enclose the initialization and the finalization of a later one }
        result:=internalstatements(stat);
        for i:=0 to high(vars) do
          begin
            if i>0 then
              addstatement(stat,cnothingnode.create);
            new(decl);
            decl^.vs:=vars[i];
            decl^.initstatement:=stat;
            if inlist then
              decl^.listindex:=scope^.count+1
            else
              decl^.listindex:=0;
            scope^.decls.add(decl);
            if (i=0) and assigned(assignnode) then
              addstatement(stat,assignnode);
          end;
      end;


    { its managed variables are initialized where they are declared and finalized at the end
      of the list (a try..finally the compiler builds: an explicit frame, which also runs on
      Exit, Break and Continue), and their names are no longer visible; first is
      the first statement of the list, nil for a declaration that is a statement on its own }
    procedure close_inline_scope(var scope:tinlinescope;first:tnode);
      var
        i,maxindex : longint;
        decl : pinlinedecl;
        vs : tabstractnormalvarsym;
        initblock,finnode,rest,n : tnode;
        initstat,stmt,last : tstatementnode;
        liststmts : array of tstatementnode;
        savedrefs : longint;
        savedstate : tvarstate;
        savedaddrtaken : boolean;
      begin
        if not assigned(scope.decls) then
          begin
            { constants without storage have a name only }
            inline_forget_names(scope.names);
            exit;
          end;
        { the statements of the list that hold its declarations: the declarations are closed
          from the last to the first, and closing one changes only what follows its own
          statement }
        maxindex:=0;
        for i:=0 to scope.decls.count-1 do
          if pinlinedecl(scope.decls[i])^.listindex>maxindex then
            maxindex:=pinlinedecl(scope.decls[i])^.listindex;
        liststmts:=nil;
        setlength(liststmts,maxindex);
        stmt:=tstatementnode(first);
        for i:=0 to maxindex-1 do
          begin
            if not assigned(stmt) then
              internalerror(2026101202);
            liststmts[i]:=stmt;
            stmt:=tstatementnode(stmt.right);
          end;
        { the last declaration first, so the finalization of an earlier one encloses it }
        for i:=scope.decls.count-1 downto 0 do
          begin
            decl:=pinlinedecl(scope.decls[i]);
            vs:=decl^.vs;
            if not is_managed_type(vs.vardef) then
              continue;
            { this initialization and finalization are no use of the variable: building and
              typechecking them, which reads and writes it and passes its address, must
              neither hide that it is not used, nor report it as read before it is written,
              nor keep a function result from being written into it directly }
            savedrefs:=vs.refs;
            savedstate:=vs.varstate;
            savedaddrtaken:=vs.addr_taken;
            vs.varstate:=vs_initialised;
            initblock:=internalstatements(initstat);
            { a variable an anonymous function uses lives as long as the function: its
              declaration run again releases the previous value }
            if vs.is_captured and not vs.is_unsafe_ref then
              addstatement(initstat,cnodeutils.finalize_data_node(inline_var_load(vs)));
            addstatement(initstat,cnodeutils.initialize_data_node(inline_var_load(vs),false));
            typecheckpass(initblock);
            decl^.initstatement.left.free;
            decl^.initstatement.left:=initblock;
            finnode:=nil;
            if inline_var_has_region(vs) then
              begin
                finnode:=cnodeutils.finalize_data_node(inline_var_load(vs));
                typecheckpass(finnode);
              end;
            vs.refs:=savedrefs;
            vs.varstate:=savedstate;
            vs.addr_taken:=savedaddrtaken;
            if not assigned(finnode) then
              continue;
            { what follows the initialization is protected, the initial value included: when it
              raises, the initialized variable is finalized }
            rest:=decl^.initstatement.right;
            decl^.initstatement.right:=nil;
            if decl^.listindex=0 then
              { nothing follows in the scope }
              stmt:=decl^.initstatement
            else
              begin
                stmt:=liststmts[decl^.listindex-1];
                if assigned(rest) then
                  begin
                    last:=tstatementnode(rest);
                    while assigned(last.right) do
                      last:=tstatementnode(last.right);
                    last.right:=stmt.right;
                  end
                else
                  rest:=stmt.right;
              end;
            if assigned(rest) then
              n:=create_cleanup_region(cblocknode.create(rest),finnode)
            else
              n:=finnode;
            n:=cstatementnode.create(n,nil);
            typecheckpass(n);
            stmt.right:=n;
          end;
        { the end of the scope }
        for i:=0 to scope.decls.count-1 do
          dispose(pinlinedecl(scope.decls[i]));
        scope.decls.free;
        scope.decls:=nil;
        inline_forget_names(scope.names);
        if scope.exceptblockchanged then
          current_exceptblock:=scope.oldexceptblock;
      end;

end.
