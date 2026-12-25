{
    Tail recursion optimization

    Copyright (c) 2006 by Florian Klaempfl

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
unit opttail;

{$i fpcdefs.inc}

  interface

    uses
      symdef,node;

    procedure do_opttail(var n : tnode;p : tprocdef);

  implementation

    uses
      globtype,constexp,
      symconst,symtype,symbase,symsym,
      defcmp,defutil,
      nutils,nbas,nflw,ncal,nld,ncnv,nmem,
      pass_1,
      paramgr;

    function is_no_temp_cleanup(var n: tnode; arg: pointer): foreachnoderesult;
      begin
        if n.nodetype in [tempdeleten,blockn,statementn,temprefn,nothingn] then
          result:=fen_false
        else
          result:=fen_norecurse_true;
      end;


    { is the address of the argument passed for this parameter? }
    function is_passed_by_address(para: tparavarsym; p: tabstractprocdef): boolean;
      begin
        result:=(para.varspez in [vs_var,vs_out,vs_constref]) or
          ((para.varspez=vs_const) and
           paramanager.push_addr_param(para.varspez,para.vardef,p.proccalloption)) or
          ((para.varspez=vs_value) and
           is_open_array(para.vardef));
      end;


    { is sym a variable in the stack frame of p? An open array by value is one:
      it is a copy }
    function is_in_frame(sym: tsym; p: tprocdef): boolean;
      begin
        case sym.typ of
          localvarsym:
            result:=sym.owner=p.localst;
          paravarsym:
            result:=(sym.owner=p.parast) and
              ((tparavarsym(sym).varspez=vs_value) or
               not is_passed_by_address(tparavarsym(sym),p));
          else
            result:=false;
        end;
      end;


    { does st have a variable that cannot be used again after the jump? A pointer
      or a nested routine can still refer to it, or it has a managed type: it has
      to start empty then, and its data ends with it }
    function has_unsupported_variable(st: tsymtable; p: tprocdef): boolean;
      var
        i: longint;
        sym: tsym;
      begin
        result:=true;
        for i:=0 to st.symlist.count-1 do
          begin
            sym:=tsym(st.symlist[i]);
            { of a parameter that is passed by its address, a nested routine reads
              this address from the frame }
            if (sym.typ in [localvarsym,paravarsym]) and
               tabstractvarsym(sym).different_scope then
              exit;
            if is_in_frame(sym,p) and
               (tabstractvarsym(sym).addr_taken or
                is_managed_type(tabstractvarsym(sym).vardef)) then
              exit;
          end;
        result:=false;
      end;


    { can p go on with the address of n, the argument for para, if the call becomes
      a jump? Then n must not be in the stack frame, which is used again. If para
      is an open array by value, n has to be the copy that p has }
    function can_keep_address(n: tnode; para: tparavarsym; p: tprocdef): boolean;
      var
        needscopy: boolean;
      begin
        result:=false;
        needscopy:=para.varspez=vs_value;
        repeat
          case n.nodetype of
            derefn:
              begin
                n:=tderefnode(n).left;
                while n.nodetype=typeconvn do
                  n:=ttypeconvnode(n).left;
                { slices are loaded this way }
                if n.nodetype=addrn then
                  n:=taddrnode(n).left
                { the data of a dynamic array or a string lives as long as the
                  variable }
                else if not is_managed_type(n.resultdef) then
                  begin
                    result:=not needscopy;
                    exit;
                  end;
              end;
            subscriptn:
              begin
                n:=tsubscriptnode(n).left;
                if is_implicit_pointer_object_type(n.resultdef) then
                  begin
                    result:=not needscopy;
                    exit;
                  end;
              end;
            vecn:
              begin
                { p releases its copy by the address that the parameter has at the
                  end, so this must stay the address of the first element }
                if needscopy and not is_constintvalue(tvecnode(n).right,0) then
                  exit;
                n:=tvecnode(n).left;
                if n.resultdef.typ=pointerdef then
                  begin
                    result:=not needscopy;
                    exit;
                  end;
              end;
            typeconvn:
              begin
                if not(ttypeconvnode(n).convtype in [tc_equal,tc_elem_2_openarray,tc_dynarray_2_openarray]) then
                  exit;
                n:=ttypeconvnode(n).left;
              end;
            loadn:
              begin
                if needscopy then
                  result:=tloadnode(n).symtableentry=para
                else
                  result:=(tloadnode(n).symtableentry.typ in [staticvarsym,localvarsym,paravarsym]) and
                    not is_in_frame(tloadnode(n).symtableentry,p);
                exit;
              end;
            else
              exit;
          end;
        until false;
      end;


    function is_load_of(var n: tnode; arg: pointer): foreachnoderesult;
      begin
        if (n.nodetype=loadn) and (tloadnode(n).symtableentry=tsym(arg)) then
          result:=fen_norecurse_true
        else
          result:=fen_false;
      end;


    { does n take the address of the open array arg or of an element, or pass it to
      another parameter than arg? }
    function is_element_address(var n: tnode; arg: pointer): foreachnoderesult;
      var
        para: tparavarsym;
      begin
        result:=fen_false;
        if n.nodetype=callparan then
          begin
            para:=tcallparanode(n).parasym;
            if assigned(para) and
               (para<>tparavarsym(arg)) and
               is_passed_by_address(para,tabstractprocdef(para.owner.defowner)) and
               foreachnodestatic(tcallparanode(n).left,@is_load_of,arg) then
              result:=fen_norecurse_true;
          end
        else if (nf_address_taken in n.flags) and foreachnodestatic(n,@is_load_of,arg) then
          result:=fen_norecurse_true;
      end;


    { is a value of this type kept in registers while it is calculated? }
    function is_register_value(def: tdef): boolean;
      begin
        result:=(def.typ in [orddef,enumdef,floatdef,pointerdef,classrefdef]) or
          is_smallset(def) or
          ((def.typ=procvardef) and tprocvardef(def).is_addressonly) or
          (is_implicit_pointer_object_type(def) and not is_managed_type(def));
      end;


    { can the value of n be a pointer into a temp? Such a pointer is valid until
      the call returns, but after the jump, the next call changes the temp. A temp
      is needed for a value that is not kept in registers, such as the result of a
      function that returns a record, and can be needed for an argument that is
      passed by its address }
    function can_use_temp(var n: tnode; arg: pointer): foreachnoderesult;
      var
        found: boolean;
      begin
        case n.nodetype of
          tempcreaten:
            found:=(ti_addr_taken in ttempcreatenode(n).tempflags) or
              not is_register_value(ttempcreatenode(n).tempinfo^.typedef);
          callparan:
            found:=assigned(tcallparanode(n).parasym) and
              is_passed_by_address(tcallparanode(n).parasym,tabstractprocdef(tcallparanode(n).parasym.owner.defowner));
          { variables, constants, and nodes without a value of their own }
          loadn,temprefn,derefn,subscriptn,vecn,
          stringconstn,setconstn,guidconstn,
          blockn,statementn,nothingn:
            found:=false;
          typeconvn:
            case ttypeconvnode(n).convtype of
              tc_elem_2_openarray,tc_dynarray_2_openarray,tc_nil_2_methodprocvar:
                found:=false;
              { a record or an array can be made of an expression }
              tc_equal:
                found:=is_register_value(ttypeconvnode(n).left.resultdef) and
                  not is_register_value(n.resultdef);
              else
                found:=not is_register_value(n.resultdef);
            end;
          else
            found:=assigned(n.resultdef) and
              not is_void(n.resultdef) and
              not is_register_value(n.resultdef);
        end;
        if found then
          result:=fen_norecurse_true
        else
          result:=fen_false;
      end;


    procedure do_opttail(var n : tnode;p : tprocdef);

      var
        labelnode : tlabelnode;

      function find_and_replace_tailcalls(var n : tnode) : boolean;

        var
          usedcallnode : tcallnode;

        function has_unsupported_paras(call: tcallnode): boolean;
          var
            n: tcallparanode;
          begin
            result:=foreachnodestatic(tnode(call.callinitblock),@can_use_temp,nil);
            if result then
              exit;
            n:=tcallparanode(call.left);
            while assigned(n) do
              begin
                if assigned(n.fparacopyback) or
                   foreachnodestatic(tnode(n.fparainit),@can_use_temp,nil) or
                   foreachnodestatic(n.left,@can_use_temp,nil) or
                   (is_passed_by_address(n.parasym,p) and
                    not can_keep_address(n.left,n.parasym,p)) then
                  begin
                    result:=true;
                    exit;
                  end;
                n:=tcallparanode(n.right);
              end;
          end;

        function is_optimizable_recursivecall(n : tnode) : boolean;
          begin
            result:=
              (n.nodetype=calln) and
              (tcallnode(n).procdefinition=p) and
              (not assigned(tcallnode(n).methodpointer)) and
              (not has_unsupported_paras(tcallnode(n))) and
              { the cleanup is skipped by the jump, so it may only release
                temps, but not e.g. the copy of a value parameter made by
                the caller }
              not(foreachnodestatic(tnode(tcallnode(n).callcleanupblock),@is_no_temp_cleanup,nil));
            if result then
              usedcallnode:=tcallnode(n)
            else
              { obsolete type cast? }
              result:=((n.nodetype=typeconvn) and (ttypeconvnode(n).convtype=tc_equal) and is_optimizable_recursivecall(ttypeconvnode(n).left));
          end;

        function is_resultassignment(n : tnode) : boolean;
          begin
            result:=((n.nodetype=loadn) and (tloadnode(n).symtableentry=p.funcretsym)) or
              ((n.nodetype=typeconvn) and (ttypeconvnode(n).convtype=tc_equal) and is_resultassignment(ttypeconvnode(n).left));
          end;

        var
          calcnodes,
          copynodes,
          hp : tnode;
          nodes,
          calcstatements,
          copystatements : tstatementnode;
          paranode : tcallparanode;
          tempnode : ttempcreatenode;
          loadnode : tloadnode;
          oldnodetree : tnode;
          useaddr : boolean;
        begin
          { no tail call found and replaced so far }
          result:=false;
          if n=nil then
            exit;
          usedcallnode:=nil;
          case n.nodetype of
            statementn:
              begin
                hp:=n;
                { search last node }
                while assigned(tstatementnode(hp).right) do
                  hp:=tstatementnode(hp).right;
                result:=find_and_replace_tailcalls(tstatementnode(hp).left);
              end;
            ifn:
              begin
                result:=find_and_replace_tailcalls(tifnode(n).right);
                { avoid short bool eval here }
                result:=find_and_replace_tailcalls(tifnode(n).t1) or result;
              end;
            calln,
            assignn:
              begin
                if ((n.nodetype=calln) and is_optimizable_recursivecall(n) and is_void(n.resultdef)) or
                   ((n.nodetype=assignn) and is_resultassignment(tbinarynode(n).left) and
                   is_optimizable_recursivecall(tbinarynode(n).right)) then
                  begin
                    { found one! }
                    {
                    writeln('tail recursion optimization for ',p.mangledname);
                    printnode(output,n);
                    }
                    { create assignments for all parameters }

                    { this is hairy to do because one parameter could be used to calculate another one, so
                      assign them first to temps and then add them }

                    calcnodes:=internalstatements(calcstatements);
                    copynodes:=internalstatements(copystatements);
                    paranode:=tcallparanode(usedcallnode.left);
                    while assigned(paranode) do
                      begin
                        if assigned(paranode.fparainit) then
                          begin
                            addstatement(calcstatements,paranode.fparainit);
                            paranode.fparainit:=nil;
                          end;
                        useaddr:=is_passed_by_address(paranode.parasym,p);
                        if useaddr then
                          begin
                            tempnode:=ctempcreatenode.create(voidpointertype,voidpointertype.size,tt_persistent,true);
                            addstatement(calcstatements,tempnode);
                            addstatement(calcstatements,
                              cassignmentnode.create(
                                ctemprefnode.create(tempnode),
                                caddrnode.create_internal(paranode.left)
                                ));
                          end
                        else
                          begin
                            tempnode:=ctempcreatenode.create(paranode.left.resultdef,paranode.left.resultdef.size,tt_persistent,true);
                            addstatement(calcstatements,tempnode);
                            addstatement(calcstatements,
                              cassignmentnode.create_internal(
                                ctemprefnode.create(tempnode),
                                paranode.left
                                ));
                          end;

                        { "cast" away const varspezs }
                        loadnode:=cloadnode.create(paranode.parasym,paranode.parasym.owner);
                        include(tloadnode(loadnode).loadnodeflags,loadnf_isinternal_ignoreconst);

                        { load the address of the symbol instead of symbol }
                        if useaddr then
                          include(tloadnode(loadnode).loadnodeflags,loadnf_load_addr);
                        addstatement(copystatements,
                          cassignmentnode.create_internal(
                            loadnode,
                            ctemprefnode.create(tempnode)
                            ));
                        addstatement(copystatements,ctempdeletenode.create_normal_temp(tempnode));

                        { reused }
                        paranode.left:=nil;
                        paranode:=tcallparanode(paranode.right);
                      end;

                    oldnodetree:=n;
                    n:=internalstatements(nodes);

                    if assigned(usedcallnode.callinitblock) then
                      begin
                        addstatement(nodes,usedcallnode.callinitblock);
                        usedcallnode.callinitblock:=nil;
                      end;

                    addstatement(nodes,calcnodes);
                    addstatement(nodes,copynodes);

                    { create goto }
                    addstatement(nodes,cgotonode.create(labelnode.labsym));

                    if assigned(usedcallnode.callcleanupblock) then
                      begin
                        { callcleanupblock should contain only temp. node clean up }
                        checktreenodetypes(usedcallnode.callcleanupblock,
                          [tempdeleten,blockn,statementn,temprefn,nothingn]);
                        addstatement(nodes,usedcallnode.callcleanupblock);
                        usedcallnode.callcleanupblock:=nil;
                      end;

                    oldnodetree.free;
                    oldnodetree := nil;

                    do_firstpass(n);
                    result:=true;
                  end;
              end;
            blockn:
              result:=find_and_replace_tailcalls(tblocknode(n).left);
            else
              ;
          end;
        end;

      var
        s : tstatementnode;
        oldnodes : tnode;
        i : longint;
        labelsym : tlabelsym;
      begin
        { a routine's capturer is allocated and populated with captured
          parameters once at routine entry (before the label we would jump to),
          while the body reads those copies; turning a tail call into a jump
          would leave captured parameters unchanged and reuse the same capturer
          across recursive invocations for captured locals }
        if p.has_capturer then
          begin
{$ifdef debug_opttail}
        writeln('====================================================================================');
        writeln('callnode: ',p.gettypename,' tail call opt disabled because routine has a capturer');
        writeln('====================================================================================');
{$endif debug_opttail}
            exit;
          end;

        { check if the parameters actually would support tail recursion elimination }
        for i:=0 to p.paras.count-1 do
          with tparavarsym(p.paras[i]) do
            if (varspez=vs_out) or
               { parameters requiring tables are too complicated to handle
                 and slow down things anyways so a tail recursion call
                 makes no sense
               }
               is_managed_type(vardef) or
               { p goes on with the same copy after the jump }
               ((varspez=vs_value) and is_open_array(vardef) and
                foreachnodestatic(n,@is_element_address,p.paras[i])) or
               { the jump cannot assign a new copy }
               ((varspez=vs_value) and is_array_of_const(vardef)) then
              begin
{$ifdef debug_opttail}
        writeln('====================================================================================');
        write('callnode: ',p.gettypename,' tail call opt disabled because parameter ',i,' ',realname,' ');
        if is_managed_type(vardef) then
          write('is managed ')
        else if (varspez=vs_out) then
          write('is out parameter');
        writeln;
        writeln('====================================================================================');
{$endif debug_opttail}
                exit;
              end;

        { the jump uses the stack frame again, but until the call returns, its
          variables can still be accessed through a pointer or by a nested
          routine }
        if has_unsupported_variable(p.localst,p) or
           has_unsupported_variable(p.parast,p) then
          begin
{$ifdef debug_opttail}
        writeln('====================================================================================');
        writeln('callnode: ',p.gettypename,' tail call opt disabled because its stack frame cannot be used again');
        writeln('====================================================================================');
{$endif debug_opttail}
            exit;
          end;

        labelsym:=clabelsym.create('$opttail');
        labelnode:=clabelnode.create(cnothingnode.create,labelsym);
        if find_and_replace_tailcalls(n) then
          begin
{$ifdef debug_opttail}
        writeln('====================================================================================');
        writeln('Tail call optimization found:');
        writeln('====================================================================================');
        write('callnode: ',p.gettypename);
        writeln('====================================================================================');
{$endif debug_opttail}
            oldnodes:=n;
            n:=internalstatements(s);
            addstatement(s,labelnode);
            addstatement(s,oldnodes);
{$ifdef debug_opttail}
        writeln('====================================================================================');
        write('Tail call replaced by: ');
        printnode(output,n);
        writeln('====================================================================================');
        writeln;
{$endif debug_opttail}
          end
        else
          labelnode.free;
          labelnode := nil;
      end;

end.

