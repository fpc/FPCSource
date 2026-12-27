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
      globtype,
      symconst,symtype,symsym,
      defcmp,defutil,
      nutils,nbas,nflw,ncal,nld,ncnv,nmem,
      pass_1,
      paramgr;

    { is the address of the argument assigned to the parameter? }
    function is_passed_by_address(para: tparavarsym; p: tprocdef): boolean;
      begin
        result:=(para.varspez<>vs_value) and
          paramanager.push_addr_param(para.varspez,para.vardef,p.proccalloption);
      end;


    { is n a variable and not a value that needs a temp to have an address? }
    function is_variable(n: tnode): boolean;
      begin
        while (n.nodetype in [subscriptn,vecn]) or
              ((n.nodetype=typeconvn) and
               (ttypeconvnode(n).convtype in [tc_equal,tc_elem_2_openarray,tc_dynarray_2_openarray])) do
          n:=tunarynode(n).left;
        result:=n.nodetype in [loadn,derefn];
      end;


    procedure do_opttail(var n : tnode;p : tprocdef);

      var
        labelnode : tlabelnode;

      function find_and_replace_tailcalls(var n : tnode) : boolean;

        var
          usedcallnode : tcallnode;

        { the jump ends the life time of all temps used by the call, so no
          argument may be able to refer to one }
        function has_unsupported_paras(call: tcallnode): boolean;
          var
            n: tcallparanode;
            byaddr: boolean;
          begin
            result:=true;
            if assigned(call.callinitblock) or assigned(call.callcleanupblock) then
              exit;
            n:=tcallparanode(call.left);
            while assigned(n) do
              begin
                byaddr:=is_passed_by_address(n.parasym,p);
                if assigned(n.fparainit) or
                   assigned(n.fparacopyback) or
                   (byaddr and not is_variable(n.left)) or
                   ((byaddr or not(n.parasym.vardef.typ in [orddef,enumdef,floatdef,setdef])) and
                    has_node_of_type(n.left,[calln,tempcreaten])) then
                  exit;
                n:=tcallparanode(n.right);
              end;
            result:=false;
          end;

        function is_optimizable_recursivecall(n : tnode) : boolean;
          begin
            result:=
              (n.nodetype=calln) and
              (tcallnode(n).procdefinition=p) and
              (not assigned(tcallnode(n).methodpointer)) and
              (not has_unsupported_paras(tcallnode(n)));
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

                    addstatement(nodes,calcnodes);
                    addstatement(nodes,copynodes);

                    { create goto }
                    addstatement(nodes,cgotonode.create(labelnode.labsym));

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
               { the jump cannot make a new copy }
               ((varspez=vs_value) and is_special_array(vardef)) or
               { the old value can still be accessed by a pointer or a nested
                 routine }
               different_scope or
               (addr_taken and not is_passed_by_address(tparavarsym(p.paras[i]),p)) then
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

        { check if the local variables should prevent tail recursion elimination:
          they are used again after the jump }
        for i:=0 to p.localst.symlist.count-1 do
          if tsym(p.localst.symlist[i]).typ=localvarsym then
            with tlocalvarsym(p.localst.symlist[i]) do
              if addr_taken or different_scope or is_managed_type(vardef) then
                begin
{$ifdef debug_opttail}
        writeln('====================================================================================');
        writeln('callnode: ',p.gettypename,' tail call opt disabled because of local ',i,' ',realname);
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

