{
    Copyright (c) 1998-2002 by Florian Klaempfl

    Does the parsing of the statements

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
unit pstatmnt;

{$i fpcdefs.inc}

interface

    uses
      tokens,node;


    function statement_block(starttoken : ttoken) : tnode;

    { parses an if-, case- or try-expression, if modeswitch statementexpressions is enabled }
    function statement_expr(var p1 : tnode) : boolean;

    { reads an assembler block }
    function assembler_block : tnode;


implementation

    uses
       { common }
       cutils,cclasses,
       { global }
       globtype,globals,verbose,constexp,
       systems,
       { aasm }
       cpubase,aasmtai,aasmdata,aasmbase,
       { symtable }
       symconst,symbase,symtype,symdef,symsym,symtable,defutil,defcmp,
       paramgr,
       { pass 1 }
       pass_1,htypechk,
       nutils,ngenutil,nbas,ncal,nmem,nset,ncnv,ncon,nld,nflw,ninl,
       { parser }
       scanner,
       pbase,ptype,pexpr,pinlvar,
       { codegen }
       procinfo,cgbase,
{$ifdef x86_64}
       win64unw,
{$endif x86_64}
       { assembler reader }
       rabase,
       { scanner }
       switches;


    { listscope: the scope of the statement list the statement belongs to, nil if it is not
      a statement of a list }
    function statement(listscope:pinlinescope=nil) : tnode;forward;


    function is_anonymous_procdef(def : tdef) : boolean;
      begin
        result:=assigned(def) and
                (def.typ=procdef) and
                (po_anonymous in tprocdef(def).procoptions);
      end;


    { returns the common type of olddef and the type of branchtree,
      oldtree is the node that determines the type }
    function branch_type(olddef : tdef; branchtree : tnode; var oldtree : tnode) : tdef;

      function commonancestor(c1,c2 : tobjectdef; var a : tdef) : boolean;
        var
          curr, check : tobjectdef;
        begin
          result:=false;
          curr:=c1;
          while assigned(curr) do
            begin
              check:=c2;
              while assigned(check) do
                begin
                  if check=curr then
                    begin
                      result:=true;
                      a:=curr;
                      exit;
                    end;
                  check:=check.childof;
                end;
              curr:=curr.childof;
            end;
        end;

      function is_constructor_branch(n : tnode) : boolean;
        begin
          result:=assigned(n) and
            (n.nodetype=arrayconstructorn) and
            is_array_constructor(n.resultdef);
        end;

      function is_empty_constructor_branch(n : tnode) : boolean;
        begin
          result:=is_constructor_branch(n) and
            not assigned(tarrayconstructornode(n).left);
        end;

      { a bare [..] has an array constructor def, which cannot be the type
        of the result temp -> use a set if possible, otherwise a dynamic array }
      function constructor_def(n : tnode) : tdef;

        { true if all constant elements fit into a set }
        function constants_fit_set : boolean;
          var
            hp, ele : tnode;
          begin
            result:=true;
            hp:=n;
            while assigned(hp) do
              begin
                ele:=tarrayconstructornode(hp).left;
                if assigned(ele) and (ele.nodetype=arrayconstructorrangen) then
                  begin
                    if (tarrayconstructorrangenode(ele).left.nodetype=ordconstn) and
                        ((tordconstnode(tarrayconstructorrangenode(ele).left).value<0) or
                         (tordconstnode(tarrayconstructorrangenode(ele).left).value>255)) then
                      exit(false);
                    ele:=tarrayconstructorrangenode(ele).right;
                  end;
                if assigned(ele) and
                    (ele.nodetype=ordconstn) and
                    ((tordconstnode(ele).value<0) or
                     (tordconstnode(ele).value>255)) then
                  exit(false);
                hp:=tarrayconstructornode(hp).right;
              end;
          end;

        { report the first element, whose type differs from the first element,
          e.g. [1,'a'] }
        procedure report_mixed_types;
          var
            hp : tnode;
            firstdef : tdef;
          begin
            firstdef:=tarrayconstructornode(n).left.resultdef;
            hp:=tarrayconstructornode(n).right;
            while assigned(hp) do
              begin
                if compare_defs(firstdef,tarrayconstructornode(hp).left.resultdef,
                    tarrayconstructornode(hp).left.nodetype)=te_incompatible then
                  begin
                    MessagePos1(tarrayconstructornode(hp).left.fileinfo,type_e_wrong_type_in_array_constructor,
                      tarrayconstructornode(hp).left.resultdef.typename);
                    exit;
                  end;
                hp:=tarrayconstructornode(hp).right;
              end;
            MessagePos1(n.fileinfo,type_e_wrong_type_in_array_constructor,firstdef.typename);
          end;

        var
          hp : tnode;
          eledef : tdef;
          arrdef : tarraydef;
        begin
          result:=n.resultdef;
          if ((tarraydef(n.resultdef).arrayoptions*[ado_IsVariant,ado_IsArrayOfConst])<>[]) and
              assigned(tarrayconstructornode(n).left) then
            begin
              report_mixed_types;
              exit(generrordef);
            end;
          if constants_fit_set and arrayconstructor_can_be_set(n) then
            begin
              hp:=arrayconstructor_to_set(n.getcopy,true);
              result:=hp.resultdef;
              hp.free;
              exit;
            end;
          eledef:=tarraydef(n.resultdef).elementdef;
          if (eledef=nil) or
              (eledef.typ=undefineddef) or
              is_void(eledef) then
            exit;
          { constants have the smallest fitting type, e.g. [1000] is smallint
            -> widen to the default integer types }
          if is_integer(eledef) and (eledef.typ=orddef) then
            begin
              if (torddef(eledef).low>=low(longint)) and
                  (torddef(eledef).high<=high(longint)) then
                eledef:=s32inttype
              else if torddef(eledef).high<=high(int64) then
                eledef:=s64inttype;
            end;
          arrdef:=carraydef.create(0,-1,sizesinttype);
          include(arrdef.arrayoptions,ado_IsDynamicArray);
          arrdef.elementdef:=eledef;
          result:=arrdef;
        end;

      var
        branchdef : tdef;
        cmp : tequaltype;
        bcons, ocons : boolean;
      begin
        if not assigned(branchtree) or
            not assigned(branchtree.resultdef) or
            (branchtree.resultdef.typ=errordef) then
          exit(olddef);

        branchdef:=branchtree.resultdef;
        bcons:=is_constructor_branch(branchtree);
        if not assigned(olddef) then
          begin
            oldtree:=branchtree;
            if bcons then
              exit(constructor_def(branchtree));
            exit(branchdef);
          end;

        { bare [..] branches: a concrete type of another branch wins }
        ocons:=is_constructor_branch(oldtree);
        if bcons and not ocons then
          exit(olddef);
        if ocons and not bcons then
          begin
            oldtree:=branchtree;
            exit(branchdef);
          end;
        if bcons and ocons then
          begin
            if is_empty_constructor_branch(branchtree) then
              exit(olddef);
            branchdef:=constructor_def(branchtree);
            if is_empty_constructor_branch(oldtree) then
              begin
                oldtree:=branchtree;
                exit(branchdef);
              end;
            if (olddef.typ=setdef) and is_dynamic_array(branchdef) then
              begin
                oldtree:=branchtree;
                exit(branchdef);
              end;
            if is_dynamic_array(olddef) and (branchdef.typ=setdef) then
              exit(olddef);
            if is_dynamic_array(olddef) and is_dynamic_array(branchdef) then
              begin
                { use the bigger element type }
                cmp:=compare_defs(tarraydef(olddef).elementdef,tarraydef(branchdef).elementdef,nothingn);
                if (cmp<te_equal) and
                    (cmp>compare_defs(tarraydef(branchdef).elementdef,tarraydef(olddef).elementdef,nothingn)) then
                  begin
                    oldtree:=branchtree;
                    exit(branchdef);
                  end;
                exit(olddef);
              end;
            if (olddef.typ<>setdef) or (branchdef.typ<>setdef) then
              exit(olddef);
            { two sets: combine below }
          end;

        { anonymous functions get their type when the statement expression
          is converted to a procvar or function reference, see ncnv }
        if is_anonymous_procdef(olddef) then
          exit(olddef);
        if is_anonymous_procdef(branchdef) then
          begin
            oldtree:=branchtree;
            exit(branchdef);
          end;

        { combining string/char types }
        { char and empty string: a char cannot be converted to an empty char array }
        if (is_anychar(olddef) and is_chararray(branchdef) and
              (tarraydef(branchdef).elecount=0)) or
            (is_anychar(branchdef) and is_chararray(olddef) and
              (tarraydef(olddef).elecount=0)) then
          begin
            if is_widechar(olddef) or is_widechar(branchdef) then
              result:=cwidestringtype
            else
              result:=cshortstringtype;
          end
        else if (is_anychar(olddef) or is_chararray(olddef)) and is_string(branchdef) then
          result:=branchdef
        else if is_widestring(branchdef) or is_widestring(olddef) or
                ((is_ansistring(olddef) or is_chararray(olddef)) and is_widechar(branchdef)) then
          result:=cwidestringtype
        else if is_unicodestring(branchdef) or is_unicodestring(olddef) then
          result:=cunicodestringtype
        else if is_char(olddef) and is_widechar(branchdef) then
          result:=cwidechartype
        { constant strings: use longest }
        else if is_chararray(olddef) and is_chararray(branchdef) then
          begin
            result:=olddef;
            if tarraydef(olddef).elecount<tarraydef(branchdef).elecount then
              result:=branchdef;
            { only a string constant node can be converted to another char array,
              e.g. not a nested statement expression -> use a string }
            if (branchdef<>olddef) and
                (((result=olddef) and not is_conststringnode(branchtree)) or
                 ((result=branchdef) and not is_conststringnode(oldtree))) then
              begin
                if (tarraydef(olddef).elecount<=255) and
                    (tarraydef(branchdef).elecount<=255) then
                  result:=cshortstringtype
                else
                  result:=cansistringtype;
              end;
          end
        { shortstrings: use longest }
        else if is_shortstring(olddef) and is_shortstring(branchdef) then
          begin
            result:=olddef;
            if tstringdef(olddef).len<tstringdef(branchdef).len then
              result:=branchdef;
          end
        { combine with variant results in a variant }
        else if (olddef.typ=variantdef) or (branchdef.typ=variantdef) then
          result:=cvarianttype
        else if (olddef.typ=objectdef) and (branchdef.typ=objectdef) and
                commonancestor(tobjectdef(olddef),tobjectdef(branchdef),result) then
          { result set by commonancestor }
        else
          begin
            { combine to biggest }
            result:=olddef;
            cmp:=compare_defs(olddef,branchdef,oldtree.nodetype);
            if (cmp<te_equal) and
                (cmp>compare_defs(branchdef,olddef,branchtree.nodetype)) then
              result:=branchdef;
          end;

        if result<>olddef then
          oldtree:=branchtree;
      end;


    { creates a temp for the result of a statement expression block }
    function create_stmt_expr_block(resdef : tdef; out statements : tstatementnode;
        out resultvar : ttempcreatenode) : tnode;
      begin
        result:=internalstatements(statements);
        resultvar:=ctempcreatenode.create(resdef,resdef.size,tt_persistent,
                                          not is_anonymous_procdef(resdef));
        addstatement(statements,resultvar);
      end;


    procedure finish_stmt_expr_block(statements : tstatementnode;
        resultvar : ttempcreatenode; valuenode : tnode);
      begin
        addstatement(statements,valuenode);
        addstatement(statements,ctempdeletenode.create_normal_temp(resultvar));
        addstatement(statements,ctemprefnode.create(resultvar));
      end;


    function if_stmt_expr : tnode;
      var
        ex, if_a, else_a, typenode : tnode;
        statements : tstatementnode;
        resultvar : ttempcreatenode;
        resdef : tdef;
      begin
        consume(_IF);
        ex:=comp_expr([ef_accept_equal]);
        consume(_THEN);
        if_a:=expr(true);
        consume(_ELSE);
        else_a:=expr(true);

        typenode:=nil;
        resdef:=branch_type(nil,if_a,typenode);
        resdef:=branch_type(resdef,else_a,typenode);
        if not assigned(resdef) then
          begin
            { errors have already been reported }
            ex.free;
            if_a.free;
            else_a.free;
            result:=cerrornode.create;
            exit;
          end;
        result:=create_stmt_expr_block(resdef,statements,resultvar);
        if is_anonymous_procdef(resdef) then
          finish_stmt_expr_block(statements,resultvar,cifnode.create(ex,if_a,else_a))
        else
          finish_stmt_expr_block(statements,resultvar,
            cifnode.create(ex,
              cassignmentnode.create(ctemprefnode.create(resultvar),if_a),
              cassignmentnode.create(ctemprefnode.create(resultvar),else_a)));
        exit;
      end;

    function if_statement : tnode;
      var
        ex, if_a, else_a : tnode;
      begin
        consume(_IF);
        ex:=comp_expr([ef_accept_equal]);
        consume(_THEN);

        if not(current_scanner.token in endtokens) then
          if_a:=statement
        else
          if_a:=nil;

        if try_to_consume(_ELSE) then
          else_a:=statement
        else
          else_a:=nil;
        result:=cifnode.create(ex,if_a,else_a);
      end;

    { creates a block (list) of statements, til the next END token }
    function statements_til_end : tnode;

      var
         first,last : tstatementnode;
         scope : tinlinescope;

      begin
         first:=nil;
         last:=nil;
         init_inline_scope(scope);
         while current_scanner.token<>_END do
           begin
              if first=nil then
                begin
                   last:=cstatementnode.create(statement(@scope),nil);
                   first:=last;
                end
              else
                begin
                   last.right:=cstatementnode.create(statement(@scope),nil);
                   last:=tstatementnode(last.right);
                end;
              inc(scope.count);
              if not try_to_consume(_SEMICOLON) then
                break;
              consume_emptystats;
           end;
         close_inline_scope(scope,first);
         consume(_END);
         statements_til_end:=cblocknode.create(first);
         if assigned(first) then
           statements_til_end.fileinfo:=first.fileinfo;
      end;


    { parses "case <expr> of" }
    function read_case_head(out casedef : tdef; out casedeferror, caseofstring : boolean) : tcasenode;
      var
        caseexpr : tnode;
      begin
        consume(_CASE);
        caseexpr:=comp_expr([ef_accept_equal]);
        { determines result type }
        do_typecheckpass(caseexpr);
        { variants must be accepted, but first they must be converted to integer }
        if caseexpr.resultdef.typ=variantdef then
          begin
            caseexpr:=ctypeconvnode.create_internal(caseexpr,sinttype);
            do_typecheckpass(caseexpr);
          end;
        set_varstate(caseexpr,vs_read,[vsf_must_be_valid]);
        casedeferror:=false;
        casedef:=caseexpr.resultdef;
        { case of string must be rejected in delphi-,tp7-,mac-pas modes. }
        caseofstring :=
          ([m_delphi, m_mac, m_tp7] * current_settings.modeswitches = []) and
          is_string(casedef);

        if (not assigned(casedef)) or
            ( not(is_ordinal(casedef)) and (not caseofstring) ) then
        begin
          CGMessage(type_e_ordinal_or_string_expr_expected);
          { create a valid tree }
          caseexpr.free;
          caseexpr:=cordconstnode.create(0,u32inttype,false);
          { set error flag so no rangechecks are done }
          casedeferror:=true;
         end;
        { Create casenode }
        result:=ccasenode.create(caseexpr);
        consume(_OF);
      end;


    { parses the labels of one case block, including the colon }
    procedure read_case_labels(casenode : tcasenode; casedef : tdef; blockid : longint;
        casedeferror, caseofstring : boolean);
      var
        p : tnode;
        hl1,hl2 : TConstExprInt;
        sl1,sl2 : tstringconstnode;
      begin
        repeat
          p:=expr(true);
          if is_widechar(casedef) then
            begin
              if (p.nodetype=rangen) then
                begin
                  trangenode(p).left:=ctypeconvnode.create(trangenode(p).left,cwidechartype);
                  trangenode(p).right:=ctypeconvnode.create(trangenode(p).right,cwidechartype);
                  do_typecheckpass(trangenode(p).left);
                  do_typecheckpass(trangenode(p).right);
                end
              else
                begin
                  p:=ctypeconvnode.create(p,cwidechartype);
                  do_typecheckpass(p);
                end;
            end
          else
            begin
              if is_char(casedef) and is_widechar(p.resultdef) then
                begin
                  if (p.nodetype=ordconstn) then
                    begin
                      p:=ctypeconvnode.create(p,cansichartype);
                      do_typecheckpass(p);
                    end
                  else if (p.nodetype=rangen) then
                    begin
                      trangenode(p).left:=ctypeconvnode.create(trangenode(p).left,cansichartype);
                      trangenode(p).right:=ctypeconvnode.create(trangenode(p).right,cansichartype);
                      do_typecheckpass(trangenode(p).left);
                      do_typecheckpass(trangenode(p).right);
                    end;
                end;
            end;
          hl1:=0;
          hl2:=0;
          sl1:=nil;
          sl2:=nil;
          if (p.nodetype=rangen) then
            begin
              { range }

              { type check for string case statements }
              if caseofstring and
                is_conststring_or_constcharnode(trangenode(p).left) and
                is_conststring_or_constcharnode(trangenode(p).right) then
              begin
                { we need stringconstnodes, even if expression contains single chars }
                sl1 := get_string_value(trangenode(p).left, tstringdef(casedef));
                sl2 := get_string_value(trangenode(p).right, tstringdef(casedef));
                if sl1.fullcompare(sl2) > 0 then
                  CGMessage(parser_e_case_lower_less_than_upper_bound);
              end

              { type checking for ordinal case statements }
              else if (not caseofstring) and
                is_subequal(casedef, trangenode(p).left.resultdef) and
                is_subequal(casedef, trangenode(p).right.resultdef) then
                begin
                  hl1:=get_ordinal_value(trangenode(p).left);
                  hl2:=get_ordinal_value(trangenode(p).right);
                  if hl1>hl2 then
                    CGMessage(parser_e_case_lower_less_than_upper_bound);
                  if not casedeferror then
                    begin
                      adaptrange(casedef,hl1,false,false,cs_check_range in current_settings.localswitches);
                      adaptrange(casedef,hl2,false,false,cs_check_range in current_settings.localswitches);
                    end;
                end
              else
                CGMessage(parser_e_case_mismatch);

              if caseofstring then
                casenode.addlabel(blockid,sl1,sl2)
              else
                casenode.addlabel(blockid,hl1,hl2);
            end
          else
            begin
              { single value }

              { type check for string / ordinal case statements }
              if (caseofstring and (not is_conststring_or_constcharnode(p))) or
                ((not caseofstring) and (not is_subequal(casedef, p.resultdef))) then
                CGMessage(parser_e_case_mismatch);

              if caseofstring then
                begin
                  sl1:=get_string_value(p, tstringdef(casedef));
                  casenode.addlabel(blockid,sl1,sl1);
                end
              else
                begin
                  hl1:=get_ordinal_value(p);
                  if not casedeferror then
                    adaptrange(casedef,hl1,false,false,cs_check_range in current_settings.localswitches);
                  casenode.addlabel(blockid,hl1,hl1);
                end;
            end;

          p.free;
          p := nil;
          sl1.free;
          sl1 := nil;
          sl2.free;
          sl2 := nil;

          if current_scanner.token=_COMMA then
            consume(_COMMA)
          else
            break;
        until false;
        consume(_COLON);
      end;


    procedure consume_case_else;
      begin
        if ([m_iso,m_extpas]*current_settings.modeswitches)<>[] then
          consume(_OTHERWISE)
        else if not try_to_consume(_ELSE) then
          consume(_OTHERWISE);
      end;


    function case_statement : tnode;
      var
        casedef : tdef;
        blockid : longint;
        casedeferror, caseofstring : boolean;
        casenode : tcasenode;
      begin
        casenode:=read_case_head(casedef,casedeferror,caseofstring);

        { Parse all case blocks }
        blockid:=0;
        repeat
          { maybe an instruction has more case labels }
          read_case_labels(casenode,casedef,blockid,casedeferror,caseofstring);

          { add instruction block }
          casenode.addblock(blockid,statement);

          { next block }
          inc(blockid);

          if not(current_scanner.token in [_ELSE,_OTHERWISE,_END]) then
            consume(_SEMICOLON);
        until (current_scanner.token in [_ELSE,_OTHERWISE,_END]);

        if (current_scanner.token in [_ELSE,_OTHERWISE]) then
          begin
            consume_case_else;
            casenode.addelseblock(statements_til_end);
          end
        else
          consume(_END);

        result:=casenode;
      end;


    function case_stmt_expr : tnode;
      var
        casedef : tdef;
        blockid : longint;
        casedeferror, caseofstring : boolean;
        casenode : tcasenode;
        resdef : tdef;
        typenode : tnode;
        i : longint;
        statements : tstatementnode;
        resultvar : ttempcreatenode;

      function read_branch : tnode;
        begin
          result:=expr(true);
          resdef:=branch_type(resdef,result,typenode);
        end;

      { true if the case labels cover all values of the case expression }
      function is_exhaustive : boolean;
        var
          lv,hv,typcount : TConstExprInt;
        begin
          if casedeferror then
            exit(true);
          if caseofstring then
            exit(false);
          getrange(casedef,lv,hv);
          { low/high value of c-style booleans are not suitable for calculating their "type count" }
          if is_cbool(casedef) then
            exit(false);

          typcount:=hv-lv;
          result:=not (casenode.labelcoverage<typcount);
        end;

      begin
        resdef:=nil;
        typenode:=nil;
        casenode:=read_case_head(casedef,casedeferror,caseofstring);

        { Parse all case branches }
        blockid:=0;
        repeat
          read_case_labels(casenode,casedef,blockid,casedeferror,caseofstring);
          casenode.addblock(blockid,read_branch);
          inc(blockid);

          if not(current_scanner.token in [_ELSE,_OTHERWISE,_END]) then
            consume(_SEMICOLON);
        until (current_scanner.token in [_ELSE,_OTHERWISE,_END]);

        if (current_scanner.token in [_ELSE,_OTHERWISE]) then
          begin
            consume_case_else;
            casenode.addelseblock(read_branch);
            try_to_consume(_SEMICOLON);
            consume(_END);
          end
        else
          begin
            consume(_END);
            if not is_exhaustive then
              Message(parser_e_stmt_expr_requires_else);
          end;

        if not assigned(resdef) then
          begin
            { errors have already been reported }
            casenode.free;
            result:=cerrornode.create;
            exit;
          end;
        result:=create_stmt_expr_block(resdef,statements,resultvar);
        if not is_anonymous_procdef(resdef) then
          begin
            for i:=0 to casenode.blocks.count-1 do
              pcaseblock(casenode.blocks[i])^.statement:=cassignmentnode.create(
                ctemprefnode.create(resultvar),pcaseblock(casenode.blocks[i])^.statement);
            if assigned(casenode.elseblock) then
              casenode.elseblock:=cassignmentnode.create(ctemprefnode.create(resultvar),casenode.elseblock);
          end;
        finish_stmt_expr_block(statements,resultvar,casenode);
      end;


    function repeat_statement : tnode;

      var
         first,last,p_e : tnode;
         scope : tinlinescope;

      begin
         consume(_REPEAT);

         first:=nil;
         last:=nil;
         init_inline_scope(scope);
         while current_scanner.token<>_UNTIL do
           begin
              if first=nil then
                begin
                   last:=cstatementnode.create(statement(@scope),nil);
                   first:=last;
                end
              else
                begin
                   tstatementnode(last).right:=cstatementnode.create(statement(@scope),nil);
                   last:=tstatementnode(last).right;
                end;
              inc(scope.count);
              if not try_to_consume(_SEMICOLON) then
                break;
              consume_emptystats;
           end;
         { a variable of the loop body is not visible in the condition }
         close_inline_scope(scope,first);
         consume(_UNTIL);

         first:=cblocknode.create(first);
         p_e:=comp_expr([ef_accept_equal]);
         result:=cwhilerepeatnode.create(p_e,first,false,true);
      end;


    function while_statement : tnode;

      var
         p_e,p_a : tnode;

      begin
         consume(_WHILE);
         p_e:=comp_expr([ef_accept_equal]);
         consume(_DO);
         p_a:=statement;
         result:=cwhilerepeatnode.create(p_e,p_a,true,false);
      end;

    { a helper function which is used both by "with" and "for-in loop" nodes }
    function skip_nodes_before_load(p: tnode): tnode;
      begin
        { ignore nodes that don't add instructions in the tree }
        while assigned(p) and
           { equal type conversions }
           (
            (p.nodetype=typeconvn) and
            (ttypeconvnode(p).convtype=tc_equal)
           ) or
           { constant array index }
           (
            (p.nodetype=vecn) and
            (tvecnode(p).right.nodetype=ordconstn)
           ) do
          p:=tunarynode(p).left;
        result:=p;
      end;

    function for_statement : tnode;

        procedure check_range(hp:tnode; fordef: tdef);
          begin
            if (hp.nodetype=ordconstn) and
               (fordef.typ<>errordef) and
               { the node was derived from a generic parameter so ignore range check }
               not(nf_generic_para in hp.flags) then
              adaptrange(fordef,tordconstnode(hp).value,false,false,true);
          end;

        { hfrom, hto and backward are read here unless hfrom is assigned }
        function for_loop_create(hloopvar,hfrom,hto: tnode; backward: boolean): tnode;
          var
             hp,
             hblock : tnode;
             loopvarsym : tabstractvarsym;
          begin
             { Check loop variable }
             loopvarsym:=nil;

             { variable must be an ordinal, int64 is not allowed for 32bit targets }
             if (
                 not(is_ordinal(hloopvar.resultdef))
    {$if not defined(cpu64bitaddr) and not defined(cpu64bitalu)}
                 or is_64bitint(hloopvar.resultdef)
    {$endif not cpu64bitaddr and not cpu64bitalu}
               ) and
               (hloopvar.resultdef.typ<>undefineddef)
               then
               begin
                 MessagePos(hloopvar.fileinfo,type_e_ordinal_expr_expected);
                 hloopvar.resultdef:=generrordef;
               end;

             hp:=hloopvar;
             while assigned(hp) and
                   (
                    { record/object fields and array elements are allowed }
                    { in tp7 mode only                                    }
                    (
                     (m_tp7 in current_settings.modeswitches) and
                     (
                      ((hp.nodetype=subscriptn) and
                       ((tsubscriptnode(hp).left.resultdef.typ=recorddef) or
                        is_object(tsubscriptnode(hp).left.resultdef))
                      ) or
                      { constant array index }
                      (
                       (hp.nodetype=vecn) and
                       is_constintnode(tvecnode(hp).right)
                      )
                     )
                    ) or
                    { equal typeconversions }
                    (
                     (hp.nodetype=typeconvn) and
                     (ttypeconvnode(hp).convtype=tc_equal)
                    )
                   ) do
               begin
                 { Use the recordfield for loopvarsym }
                 if not assigned(loopvarsym) and
                    (hp.nodetype=subscriptn) then
                   loopvarsym:=tsubscriptnode(hp).vs;
                 hp:=tunarynode(hp).left;
               end;

             if assigned(hp) and
                (hp.nodetype=loadn) then
               begin
                 case tloadnode(hp).symtableentry.typ of
                   staticvarsym,
                   localvarsym,
                   paravarsym :
                     begin
                       { we need a simple loadn:
                           1. The load must be in a global symtable or
                               in the same level as the para of the current proc.
                           2. value variables (no const,out or var)
                           3. No threadvar, readonly or typedconst
                       }
                       if (
                           (tloadnode(hp).symtable.symtablelevel=main_program_level) or
                           (tloadnode(hp).symtable.symtablelevel=current_procinfo.procdef.parast.symtablelevel)
                          ) and
                          (tabstractvarsym(tloadnode(hp).symtableentry).varspez=vs_value) and
                          ([vo_is_thread_var,vo_is_typed_const] * tabstractvarsym(tloadnode(hp).symtableentry).varoptions=[]) then
                         begin
                           { Assigning for-loop variable is only allowed in tp7 and macpas }
                           if ([m_tp7,m_mac] * current_settings.modeswitches = []) then
                             begin
                               if not assigned(loopvarsym) then
                                 loopvarsym:=tabstractvarsym(tloadnode(hp).symtableentry);
                               include(loopvarsym.varoptions,vo_is_loop_counter);
                             end;
                         end
                       else
                         begin
                           { Typed const is allowed in tp7 }
                           if not(m_tp7 in current_settings.modeswitches) or
                              not(vo_is_typed_const in tabstractvarsym(tloadnode(hp).symtableentry).varoptions) then
                             MessagePos(hp.fileinfo,type_e_illegal_count_var);
                         end;
                     end;
                   else
                     MessagePos(hp.fileinfo,type_e_illegal_count_var);
                 end;
               end
             else
               MessagePos(hloopvar.fileinfo,type_e_illegal_count_var);

             if not assigned(hfrom) then
               begin
                 hfrom:=comp_expr([ef_accept_equal]);

                 if try_to_consume(_DOWNTO) then
                   backward:=true
                 else
                   begin
                     consume(_TO);
                     backward:=false;
                   end;

                 hto:=comp_expr([ef_accept_equal]);
                 consume(_DO);
               end;

             { Check if the constants fit in the range }
             check_range(hfrom,hloopvar.resultdef);
             check_range(hto,hloopvar.resultdef);

             { first set the varstate for from and to, so
               uses of loopvar in those expressions will also
               trigger a warning when it is not used yet. This
               needs to be done before the instruction block is
               parsed to have a valid hloopvar }
             typecheckpass(hfrom);
             set_varstate(hfrom,vs_read,[vsf_must_be_valid]);
             typecheckpass(hto);
             set_varstate(hto,vs_read,[vsf_must_be_valid]);
             typecheckpass(hloopvar);
             { in two steps, because vs_readwritten may turn on vsf_must_be_valid }
             { for some subnodes                                                  }
             set_varstate(hloopvar,vs_written,[]);
             set_varstate(hloopvar,vs_read,[vsf_must_be_valid]);

             { ... now the instruction block }
             hblock:=statement;

             { variable is not used for loop counter anymore }
             if assigned(loopvarsym) then
               exclude(loopvarsym.varoptions,vo_is_loop_counter);

             result:=cfornode.create(hloopvar,hfrom,hto,hblock,backward);

             { only in tp and mac pascal mode, we care about the value of the loop counter on loop exit

               I am not sure though, if this is the right rule, at least in delphi the loop counter is undefined
               on loop exit, we assume the same in all FPC modes }
             if ([m_objfpc,m_fpc,m_delphi]*current_settings.modeswitches)<>[] then
               Include(tfornode(Result).loopflags,lnf_dont_mind_loopvar_on_exit);
          end;


          { expr is read here unless it is assigned; isinline: the loop declares its variable }
          function for_in_loop_create(hloopvar,expr: tnode; isinline: boolean): tnode;
            var
              hloopbody,hp: tnode;
              loopvarsym: tabstractvarsym;
            begin
              hp:=skip_nodes_before_load(hloopvar);
              if assigned(hp)and(hp.nodetype=loadn) then
                begin
                  loopvarsym:=tabstractvarsym(tloadnode(hp).symtableentry);
                  include(loopvarsym.varoptions,vo_is_loop_counter);
                end
              else
                loopvarsym:=nil;

              if not assigned(expr) then
                begin
                  expr:=comp_expr([ef_accept_equal]);
                  consume(_DO);
                end;

              set_varstate(hloopvar,vs_written,[]);
              set_varstate(hloopvar,vs_read,[vsf_must_be_valid]);

              hloopbody:=statement;
              if assigned(loopvarsym) then
                exclude(loopvarsym.varoptions,vo_is_loop_counter);
              { Delphi: "for var x in ['c','a','a']" iterates over an array, as "var x := [..]"
                makes one }
              result:=create_for_in_loop(hloopvar,hloopbody,expr,
                isinline and (m_delphi in current_settings.modeswitches));

              expr.free;
              expr := nil;
            end;


          { "for var x[: t] := a to b do" and "for var x[: t] in expr do": x is visible in
            the loop body only, and a managed x is finalized after the loop }
          function for_var_statement: tnode;
            var
              orgname : TIDString;
              namepos : tfileposinfo;
              hdef : tdef;
              hfrom,hto,expr,hloopvar,n : tnode;
              backward,isforin : boolean;
              vs : tabstractnormalvarsym;
              oldexceptblock : integer;
              stat : tstatementnode;
              names : tscopesymtable;
              exprflags : texprflags;
            begin
              consume(_VAR);
              orgname:=current_scanner.orgpattern;
              namepos:=current_tokenpos;
              consume(_ID);
              hdef:=nil;
              exprflags:=[ef_accept_equal];
              if current_scanner.token=_COLON then
                inline_var_type(true,hdef)
              else
                include(exprflags,ef_infer_type);
              hfrom:=nil;
              hto:=nil;
              expr:=nil;
              backward:=false;
              { the bounds and the collection are read before the variable is declared }
              isforin:=try_to_consume(_IN);
              if isforin then
                begin
                  expr:=comp_expr(exprflags);
                  consume(_DO);
                  if not assigned(hdef) then
                    begin
                      inline_call_procvar_value(expr,false);
                      hdef:=forin_element_def(expr);
                    end;
                end
              else
                begin
                  { anything else is reported as a missing ":=", as for an ordinary for loop }
                  consume(_ASSIGNMENT);
                  hfrom:=comp_expr(exprflags);
                  if try_to_consume(_DOWNTO) then
                    backward:=true
                  else
                    consume(_TO);
                  hto:=comp_expr(exprflags);
                  consume(_DO);
                  if not assigned(hdef) then
                    begin
                      inline_call_procvar_value(hfrom,true);
                      inline_call_procvar_value(hto,true);
                      hdef:=for_var_def(hfrom,hto);
                    end;
                end;
              names:=nil;
              vs:=inline_var_declare(orgname,namepos,hdef,false,names);
              hloopvar:=cloadnode.create(vs,vs.owner);
              typecheckpass(hloopvar);
              oldexceptblock:=current_exceptblock;
              inline_protect_jumps(hdef);
              if isforin then
                result:=for_in_loop_create(hloopvar,expr,true)
              else
                result:=for_loop_create(hloopvar,hfrom,hto,backward);
              current_exceptblock:=oldexceptblock;
              { finalized after the loop; one an anonymous function uses is not: the loop
                assigns it each iteration }
              if is_managed_type(hdef) and inline_var_has_region(vs) then
                begin
                  n:=internalstatements(stat);
                  addstatement(stat,cnodeutils.initialize_data_node(inline_var_load(vs),false));
                  addstatement(stat,create_cleanup_region(result,
                    cnodeutils.finalize_data_node(inline_var_load(vs))));
                  result:=n;
                end;
              inline_forget_names(names);
            end;


      var
         hloopvar: tnode;
      begin
         { parse loop header }
         consume(_FOR);

         if (current_scanner.token=_VAR) and
            (m_inline_vars in current_settings.modeswitches) then
           begin
             result:=for_var_statement;
             exit;
           end;

         hloopvar:=factor(false,[]);
         valid_for_loopvar(hloopvar,true);

         if try_to_consume(_ASSIGNMENT) then
           result:=for_loop_create(hloopvar,nil,nil,false)
         else if try_to_consume(_IN) then
           result:=for_in_loop_create(hloopvar,nil,false)
         else
           begin
             consume(_ASSIGNMENT); // fail
             result:=cerrornode.create;
           end;
      end;


    function _with_statement : tnode;

      var
         p   : tnode;
         i   : longint;
         st  : TSymtable;
         newblock : tblocknode;
         newstatement : tstatementnode;
         calltempnode,
         tempnode : ttempcreatenode;
         valuenode,
         hp,
         refnode  : tnode;
         hdef : tdef;
         helperdef : tobjectdef;
         hasimplicitderef : boolean;
         withsymtablelist : TFPObjectList;

         procedure pushobjchild(withdef,obj:tobjectdef);
         var
           parenthelperdef : tobjectdef;
         begin
           if not assigned(obj) then
             exit;
           pushobjchild(withdef,obj.childof);
           { we need to look for helpers that were defined for the parent
             class as well }
           search_last_objectpascal_helper(obj,current_structdef,parenthelperdef);
           { push the symtables of the helper's parents in reverse order }
           if assigned(parenthelperdef) then
             pushobjchild(withdef,parenthelperdef.childof);
           { keep the original tobjectdef as owner, because that is used for
             visibility of the symtable }
           st:=twithsymtable.create(withdef,obj.symtable.SymList,refnode.getcopy);
           symtablestack.push(st);
           withsymtablelist.add(st);
           { push the symtable of the helper }
           if assigned(parenthelperdef) then
             begin
               st:=twithsymtable.create(withdef,parenthelperdef.symtable.SymList,refnode.getcopy);
               symtablestack.push(st);
               withsymtablelist.add(st);
             end;
         end;


      begin
         calltempnode:=nil;
         p:=comp_expr([ef_accept_equal]);
         do_typecheckpass(p);

         if (p.nodetype=vecn) and
            (vnf_memseg in tvecnode(p).vecnodeflags) then
           CGMessage(parser_e_no_with_for_variable_in_other_segments);

         { "with procvar" can never mean anything, so always try
           to call it in case it returns a record/object/... }
         maybe_call_procvar(p,false);

         if (p.resultdef.typ in [objectdef,recorddef,classrefdef]) or
           ((p.resultdef.typ=undefineddef) and (df_generic in current_procinfo.procdef.defoptions)) then
          begin
            newblock:=nil;
            valuenode:=nil;
            tempnode:=nil;

            hp:=skip_nodes_before_load(p);
            if (hp.nodetype=loadn) and
               (
                (tloadnode(hp).symtable=current_procinfo.procdef.localst) or
                (tloadnode(hp).symtable=current_procinfo.procdef.parast) or
                (tloadnode(hp).symtable.symtabletype in [staticsymtable,globalsymtable])
               ) and
               { MacPas objects are mapped to classes, and the MacPas compilers
                 interpret with-statements with MacPas objects the same way
                 as records (the object referenced by the with-statement
                 must remain constant)
               }
               not(is_class(hp.resultdef) and
                   (m_mac in current_settings.modeswitches)) then
              begin
                { simple load, we can reference direct }
                refnode:=p;
              end
            else
              begin
                { complex load, load in temp first }
                newblock:=internalstatements(newstatement);
                { when we can't take the address of p, load it in a temp }
                { since we may need its address later on                 }
                if not valid_for_addr(p,false) then
                  begin
                    calltempnode:=ctempcreatenode.create(p.resultdef,p.resultdef.size,tt_persistent,true);
                    addstatement(newstatement,calltempnode);
                    addstatement(newstatement,cassignmentnode.create(
                        ctemprefnode.create(calltempnode),
                        p));
                    p:=ctemprefnode.create(calltempnode);
                    typecheckpass(p);
                  end;
                { several object types have implicit dereferencing }
                { is_implicit_pointer_object_type() returns true for records
                  on the JVM target because they are implemented as classes
                  there, but we definitely have to take their address here
                  since otherwise a deep copy is made and changes are made to
                  this copy rather than to the original one }
                hasimplicitderef:=
                  (is_implicit_pointer_object_type(p.resultdef) or
                   (p.resultdef.typ=classrefdef)) and
                  not((target_info.system in systems_jvm) and
                      ((p.resultdef.typ=recorddef) or
                       is_object(p.resultdef)));
                if hasimplicitderef then
                  hdef:=p.resultdef
                else
                  hdef:=cpointerdef.create(p.resultdef);
                { load address of the value in a temp }
                tempnode:=ctempcreatenode.create_withnode(hdef,sizeof(pint),tt_persistent,true,p);
                typecheckpass(tnode(tempnode));
                valuenode:=p;
                refnode:=ctemprefnode.create(tempnode);
                fillchar(refnode.fileinfo,sizeof(tfileposinfo),0);
                { add address call for valuenode and deref for refnode if this
                  is not done implicitly }
                if not hasimplicitderef then
                  begin
                    valuenode:=caddrnode.create_internal_nomark(valuenode);
                    include(taddrnode(valuenode).addrnodeflags,anf_typedaddr);
                    refnode:=cderefnode.create(refnode);
                    fillchar(refnode.fileinfo,sizeof(tfileposinfo),0);
                  end;
                addstatement(newstatement,tempnode);
                addstatement(newstatement,cassignmentnode.create(
                    ctemprefnode.create(tempnode),
                    valuenode));
                typecheckpass(refnode);
              end;
            { Note: the symtable of the helper is pushed after the following
                    "case", the symtables of the helper's parents are passed in
                    the "case" branches }
            withsymtablelist:=TFPObjectList.create(true);
            case p.resultdef.typ of
              objectdef :
                begin
                   { do we have a helper for this type? }
                   search_last_objectpascal_helper(tabstractrecorddef(p.resultdef),current_structdef,helperdef);
                   { push symtables of all parents in reverse order }
                   pushobjchild(tobjectdef(p.resultdef),tobjectdef(p.resultdef).childof);
                   { push symtables of all parents of the helper in reverse order }
                   if assigned(helperdef) then
                     pushobjchild(helperdef,helperdef.childof);
                   { push object symtable }
                   st:=twithsymtable.Create(tobjectdef(p.resultdef),tobjectdef(p.resultdef).symtable.SymList,refnode);
                   symtablestack.push(st);
                   withsymtablelist.add(st);
                 end;
              classrefdef :
                begin
                   { do we have a helper for this type? }
                   search_last_objectpascal_helper(tobjectdef(tclassrefdef(p.resultdef).pointeddef),current_structdef,helperdef);
                   { push symtables of all parents in reverse order }
                   pushobjchild(tobjectdef(tclassrefdef(p.resultdef).pointeddef),tobjectdef(tclassrefdef(p.resultdef).pointeddef).childof);
                   { push symtables of all parents of the helper in reverse order }
                   if assigned(helperdef) then
                     pushobjchild(helperdef,helperdef.childof);
                   { push object symtable }
                   st:=twithsymtable.Create(tobjectdef(tclassrefdef(p.resultdef).pointeddef),tobjectdef(tclassrefdef(p.resultdef).pointeddef).symtable.SymList,refnode);
                   symtablestack.push(st);
                   withsymtablelist.add(st);
                end;
              recorddef :
                begin
                   { do we have a helper for this type? }
                   search_last_objectpascal_helper(tabstractrecorddef(p.resultdef),current_structdef,helperdef);
                   { push symtables of all parents of the helper in reverse order }
                   if assigned(helperdef) then
                     pushobjchild(helperdef,helperdef.childof);
                   { push record symtable }
                   st:=twithsymtable.create(trecorddef(p.resultdef),trecorddef(p.resultdef).symtable.SymList,refnode);
                   symtablestack.push(st);
                   withsymtablelist.add(st);
                end;
              undefineddef :
                begin
                   if not(df_generic in current_procinfo.procdef.defoptions) then
                     internalerror(2012122802);
                   helperdef:=nil;
                   { push record symtable }
                   st:=twithsymtable.create(p.resultdef,nil,refnode);
                   symtablestack.push(st);
                   withsymtablelist.add(st);
                end;
              else
                internalerror(200601271);
            end;

            { push helper symtable }
            if assigned(helperdef) then
              begin
                st:=twithsymtable.Create(helperdef,helperdef.symtable.SymList,refnode.getcopy);
                symtablestack.push(st);
                withsymtablelist.add(st);
              end;

            if try_to_consume(_COMMA) then
              p:=_with_statement()
            else
              begin
                consume(_DO);
                if current_scanner.token<>_SEMICOLON then
                  p:=statement
                else
                  p:=cnothingnode.create;
              end;

            { remove symtables in reverse order from the stack }
            for i:=withsymtablelist.count-1 downto 0 do
              symtablestack.pop(TSymtable(withsymtablelist[i]));
            withsymtablelist.free;
            withsymtablelist := nil;

            { Finalize complex withnode with destroy of temp }
            if assigned(newblock) then
             begin
               addstatement(newstatement,p);
               if assigned(tempnode) then
                 addstatement(newstatement,ctempdeletenode.create(tempnode));
               if assigned(calltempnode) then
                 addstatement(newstatement,ctempdeletenode.create(calltempnode));
               p:=newblock;
             end;
            result:=p;
          end
         else
          begin
            Message1(parser_e_false_with_expr,p.resultdef.GetTypeName);
            p.free;
            p := nil;
            { try to recover from error }
            if try_to_consume(_COMMA) then
             begin
               hp:=_with_statement();
               if (hp=nil) then; { remove warning about unused }
             end
            else
             begin
               consume(_DO);
               { ignore all }
               if current_scanner.token<>_SEMICOLON then
                statement;
             end;
            result:=cerrornode.create;
          end;
      end;


    function with_statement : tnode;
      begin
         consume(_WITH);
         with_statement:=_with_statement();
      end;


    function raise_statement : tnode;
      var
         p,pobj,paddr,pframe : tnode;
      begin
         pobj:=nil;
         paddr:=nil;
         pframe:=nil;
         consume(_RAISE);
         if not(current_scanner.token in endtokens) then
           begin
              { object }
              pobj:=comp_expr([ef_accept_equal]);
              if try_to_consume(_AT) then
                begin
                   paddr:=comp_expr([ef_accept_equal]);
                   if try_to_consume(_COMMA) then
                     pframe:=comp_expr([ef_accept_equal]);
                end;
           end
         else
           begin
              if (block_type<>bt_except) then
                Message(parser_e_no_reraise_possible);
           end;
         if (po_noreturn in current_procinfo.procdef.procoptions) and (exceptblockcounter=0) then
           Message(parser_e_raise_with_noreturn_not_allowed);
         p:=craisenode.create(pobj,paddr,pframe);
         raise_statement:=p;
      end;


    procedure check_except_type_valid(var def: tdef);
      begin
        if not (is_class(def) or is_javaclass(def) or
            { skip showing error message the second time }
            (def.typ=errordef)) then
          begin
            Message1(type_e_class_type_expected,def.typename);
            def:=generrordef;
          end;
      end;


    { parses "on [name:] type do" and pushes the exception symtable }
    procedure read_on_head(out ot : tdef; out excepTSymtable : TSymtable);
      var
        sym : tlocalvarsym;
        objname,objrealname : TIDString;
        srsym : tsym;
        srsymtable : TSymtable;
        t : ttoken;
        unit_found : boolean;
      begin
        ot:=generrordef;
        excepTSymtable:=nil;
        consume(_ON);
        if current_scanner.token=_ID then
          begin
            objname:=current_scanner.pattern;
            objrealname:=current_scanner.orgpattern;
            { can't use consume_sym here, because we need already
              to check for the colon }
            searchsym(objname,srsym,srsymtable);
            consume(_ID);
            { is a explicit name for the exception given ? }
            if try_to_consume(_COLON) then
              begin
                single_type(ot,[]);
                check_except_type_valid(ot);
                sym:=clocalvarsym.create(objrealname,vs_value,ot,[]);
              end
            else
              begin
                { check if type is valid, must be done here because
                  with "e: Exception" the e is not necessary }

                { support unit.identifier }
                t:=NOTOKEN;
                unit_found:=try_consume_unitsym_no_specialize(srsym,srsymtable,t,[],objname);
                if srsym=nil then
                  begin
                    identifier_not_found(objrealname);
                    srsym:=generrorsym;
                  end;
                if unit_found then
                  consume(t);
                { check if type is valid, must be done here because
                  with "e: Exception" the e is not necessary }
                if (srsym.typ=typesym) then
                  begin
                    ot:=ttypesym(srsym).typedef;
                    parse_nested_types(ot,false,false,nil);
                    check_except_type_valid(ot);
                  end
                else
                  begin
                    Message(type_e_type_id_expected);
                    ot:=generrordef;
                  end;

                { create dummy symbol so we don't need a special
                  case in ncgflw, and so that we always know the
                  type }
                sym:=clocalvarsym.create('$exceptsym',vs_value,ot,[]);
              end;
            excepTSymtable:=tstt_excepTSymtable.create;
            excepTSymtable.defowner:=current_procinfo.procdef;
            excepTSymtable.insertsym(sym);
            symtablestack.push(excepTSymtable);
          end
        else
          consume(_ID);
        consume(_DO);
      end;


    { appends the on node hp to the list p_specific and pops the exception symtable }
    procedure add_on_node(hp : tnode; ot : tdef; excepTSymtable : TSymtable;
        var p_specific, last : tnode);
      begin
         if ot.typ=errordef then
           begin
              hp.free;
              hp:=cerrornode.create;
           end;
         if p_specific=nil then
           begin
              last:=hp;
              p_specific:=last;
           end
         else
           begin
              tonnode(last).left:=hp;
              last:=tonnode(last).left;
           end;
         { set the informations }
         { only if the creation of the onnode was successful, it's possible}
         { that last and hp are errornodes (JM)                            }
         if last.nodetype = onn then
           begin
             tonnode(last).excepttype:=tobjectdef(ot);
             tonnode(last).excepTSymtable:=excepTSymtable;
           end;
         { remove exception symtable }
         if assigned(excepTSymtable) then
           begin
             symtablestack.pop(excepTSymtable);
             if last.nodetype <> onn then
               begin
                 excepTSymtable.free;
                 excepTSymtable := nil;
               end;
           end;
      end;


    function try_statement : tnode;
      var
        p_try_block,p_finally_block,first,last,
        p_default,p_specific,hp : tnode;
        ot : tDef;
        old_block_type : tblock_type;
        excepTSymtable : TSymtable;
        oldcurrent_exceptblock: integer;
        filepostry,filepos_handler,filepos_on: tfileposinfo;
        scope : tinlinescope;
      begin
        p_default:=nil;
        p_specific:=nil;
        last:=nil;

        { read statements to try }
        consume(_TRY);
        filepostry:=current_filepos;
        first:=nil;
        inc(exceptblockcounter);
        oldcurrent_exceptblock := current_exceptblock;
        current_exceptblock := exceptblockcounter;
        old_block_type := block_type;
        block_type := bt_body;

        init_inline_scope(scope);
        while (current_scanner.token<>_FINALLY) and (current_scanner.token<>_EXCEPT) do
          begin
            if first=nil then
              begin
                last:=cstatementnode.create(statement(@scope),nil);
                first:=last;
              end
            else
              begin
                tstatementnode(last).right:=cstatementnode.create(statement(@scope),nil);
                last:=tstatementnode(last).right;
              end;
            inc(scope.count);
            if not try_to_consume(_SEMICOLON) then
              break;
            consume_emptystats;
          end;
        { a variable of the try part is not visible in the finally or except part }
        close_inline_scope(scope,first);
        p_try_block:=cblocknode.create(first);

        filepos_handler:=current_filepos;
        if try_to_consume(_FINALLY) then
          begin
            inc(exceptblockcounter);
            current_exceptblock := exceptblockcounter;
            p_finally_block:=statements_til_end;
            result:=ctryfinallynode.create(p_try_block,p_finally_block);
            result.fileinfo:=filepostry;
            ttryfinallynode(result).fileinfo_fin:=filepos_handler;
          end
        else
          begin
            consume(_EXCEPT);
            block_type:=bt_except;
            inc(exceptblockcounter);
            current_exceptblock := exceptblockcounter;
            if (current_scanner.idtoken=_ON) then
              { on: catch specific exceptions }
              begin
                last:=nil;
                repeat
                  filepos_on := current_filepos;
                  read_on_head(ot,excepTSymtable);
                  hp:=connode.create(nil,statement);
                  tonnode(hp).fileinfo := filepos_on;
                  add_on_node(hp,ot,excepTSymtable,p_specific,last);
                  if not try_to_consume(_SEMICOLON) then
                    break;
                  consume_emptystats;
                until (current_scanner.token in [_END,_ELSE]);
                if try_to_consume(_ELSE) then
                  p_default:=statements_til_end
                else
                  consume(_END);
              end
            else
              p_default:=statements_til_end;

            result:=ctryexceptnode.create(p_try_block,p_specific,p_default);
            ttryexceptnode(result).fileinfo_except:=filepos_handler;
          end;
        block_type:=old_block_type;
        current_exceptblock := oldcurrent_exceptblock;
      end;


    function try_stmt_expr : tnode;
      var
        resdef : tdef;
        typenode : tnode;

      function read_branch : tnode;
        begin
          result:=expr(true);
          resdef:=branch_type(resdef,result,typenode);
        end;

      { wraps the expressions of all on-branches into assignments to temp }
      procedure update_onnode_assignment(temp : ttempcreatenode; onnode : tnode);
        begin
          while assigned(onnode) and (onnode.nodetype=onn) do
            begin
              tonnode(onnode).right:=cassignmentnode.create(ctemprefnode.create(temp),tonnode(onnode).right);
              onnode:=tonnode(onnode).left;
            end;
        end;

      var
        p_try_block,p_finally_block,
        p_default,p_specific,last,hp : tnode;
        ot : tDef;
        old_block_type : tblock_type;
        excepTSymtable : TSymtable;
        oldcurrent_exceptblock: integer;
        trynode : ttryexceptnode;
        statements : tstatementnode;
        resultvar : ttempcreatenode;
      begin
        p_default:=nil;
        p_specific:=nil;
        last:=nil;
        resdef:=nil;
        typenode:=nil;

        { read expression to try }
        consume(_TRY);
        inc(exceptblockcounter);
        oldcurrent_exceptblock := current_exceptblock;
        current_exceptblock := exceptblockcounter;
        old_block_type := block_type;
        block_type := bt_body;

        p_try_block:=read_branch;

        if try_to_consume(_FINALLY) then
          begin
            Message(parser_e_stmt_expr_no_finally);
            { recover }
            inc(exceptblockcounter);
            current_exceptblock := exceptblockcounter;
            p_finally_block:=statements_til_end;
            p_try_block.free;
            p_finally_block.free;
            block_type:=old_block_type;
            current_exceptblock := oldcurrent_exceptblock;
            result:=cerrornode.create;
            exit;
          end;

        consume(_EXCEPT);
        block_type:=bt_except;
        inc(exceptblockcounter);
        current_exceptblock := exceptblockcounter;
        if (current_scanner.idtoken=_ON) then
          { on: catch specific exceptions }
          begin
            repeat
              read_on_head(ot,excepTSymtable);
              if ot.typ=errordef then
                { the on node is replaced by an error node, don't use it for the result type }
                hp:=connode.create(nil,expr(true))
              else
                hp:=connode.create(nil,read_branch);
              add_on_node(hp,ot,excepTSymtable,p_specific,last);
              if not try_to_consume(_SEMICOLON) then
                break;
              consume_emptystats;
            until (current_scanner.token in [_END,_ELSE]);
            if try_to_consume(_ELSE) then
              begin
                { else: catch the other exceptions }
                p_default:=read_branch;
                try_to_consume(_SEMICOLON);
                consume(_END);
              end
            else
              begin
                consume(_END);
                Message(parser_e_stmt_expr_requires_else);
              end;
          end
        else
          begin
            { default: catch all exceptions }
            p_default:=read_branch;
            try_to_consume(_SEMICOLON);
            consume(_END);
          end;
        block_type:=old_block_type;
        current_exceptblock := oldcurrent_exceptblock;

        trynode:=ttryexceptnode(ctryexceptnode.create(p_try_block,p_specific,p_default));
        if not assigned(resdef) then
          begin
            { errors have already been reported }
            trynode.free;
            result:=cerrornode.create;
            exit;
          end;
        result:=create_stmt_expr_block(resdef,statements,resultvar);
        if not is_anonymous_procdef(resdef) then
          begin
            trynode.left:=cassignmentnode.create(ctemprefnode.create(resultvar),trynode.left);
            update_onnode_assignment(resultvar,trynode.right);
            if assigned(trynode.t1) then
              trynode.t1:=cassignmentnode.create(ctemprefnode.create(resultvar),trynode.t1);
          end;
        finish_stmt_expr_block(statements,resultvar,trynode);
      end;


    function statement_expr(var p1 : tnode) : boolean;
      begin
        if not (m_statement_expressions in current_settings.modeswitches) then
          exit(false);
        result:=true;
        case current_scanner.token of
          _IF:
            p1:=if_stmt_expr;
          _CASE:
            p1:=case_stmt_expr;
          _TRY:
            p1:=try_stmt_expr;
          else
            result:=false;
        end;
      end;


    function _asm_statement : tnode;
      var
        asmstat : tasmnode;
        reg     : tregister;
        asmreader : tbaseasmreader;
        entrypos : tfileposinfo;
        hl : TAsmList;
      begin
         Inside_asm_statement:=true;
         asmstat:=nil;
         hl:=nil;

         { apply all switch changes as the assembler readers doesn't do so }
         flushpendingswitchesstate;

         if assigned(asmmodeinfos[current_settings.asmmode]) then
           begin
             asmreader:=asmmodeinfos[current_settings.asmmode]^.casmreader.create;
             entrypos:=current_filepos;
             hl:=asmreader.assemble as TAsmList;
             if (not hl.empty) then
               begin
{$ifdef x86_64}
                 leave_handlerdata(hl);
{$endif x86_64}
                 { mark boundaries of assembler block, this is necessary for optimizer }
                 hl.insert(tai_marker.create(mark_asmblockstart));
                 hl.concat(tai_marker.create(mark_asmblockend));
               end;
             asmstat:=casmnode.create(hl);
             asmstat.fileinfo:=entrypos;
             asmreader.free;
             asmreader := nil;
           end
         else
           Message(parser_f_assembler_reader_not_supported);

         { Mark procedure that it has assembler blocks }
         include(current_procinfo.flags,pi_has_assembler_block);
{$if defined(cpu8bitalu) or defined(cpu16bitalu)}
         { We assume the function result is always used in the TP mode }
         if (m_tp7 in current_settings.modeswitches) and
            not (po_assembler in current_procinfo.procdef.procoptions) and
            assigned(current_procinfo.procdef.funcretsym) then
           current_procinfo.procdef.funcretsym.IncRefCount;
{$endif}
         { Read first the _ASM statement }
         consume(_ASM);

         { Force an empty register list for pure assembler routines,
           so that pass2 won't allocate volatile registers for them. }
         if (po_assembler in current_procinfo.procdef.procoptions) then
           Include(asmstat.asmnodeflags,asmnf_has_registerlist);

         { END is read, got a list of changed registers? }
         if try_to_consume(_LECKKLAMMER) then
           begin
             if current_scanner.token<>_RECKKLAMMER then
              begin
                if po_assembler in current_procinfo.procdef.procoptions then
                  Message(parser_w_register_list_ignored);
                repeat
                  { it's possible to specify the modified registers }
                  if current_scanner.token=_CSTRING then
                    reg:=std_regnum_search(lower(current_scanner.cstringpattern))
                  else if current_scanner.token=_CCHAR then
                    reg:=std_regnum_search(lower(current_scanner.pattern))
                  else
                    reg:=NR_NO;
                  { is_extra_reg is not exported on all architectures from cpubase }
{$if defined(RISCV)}
                  if (reg=NR_NO) and (current_scanner.token=_CSTRING) then
                    reg:=is_extra_reg(upper(current_scanner.cstringpattern));
{$endif defined(RISCV)}
                  if reg<>NR_NO then
                    begin
                      if not(po_assembler in current_procinfo.procdef.procoptions) and assigned(hl) then
                        begin
                          hl.Insert(tai_regalloc.alloc(reg,nil));
                          hl.Insert(tai_regalloc.markused(reg));
                          hl.Concat(tai_regalloc.dealloc(reg,nil));
                        end;
                    end
                  else
                    Message(asmr_e_invalid_register);
                  if current_scanner.token=_CCHAR then
                    consume(_CCHAR)
                  else
                    consume(_CSTRING);
                  if not try_to_consume(_COMMA) then
                    break;
                until false;
                Include(asmstat.asmnodeflags,asmnf_has_registerlist);
              end;
             consume(_RECKKLAMMER);
           end;

         Inside_asm_statement:=false;
         _asm_statement:=asmstat;
      end;


    { Old Turbo Pascal INLINE(data/data/...) }
    function tp_inline_statement : tnode;
      var
        actype : taiconst_type;

      function eval_intconst: asizeint;
        var
          cv : Tconstexprint;
          def: tdef;
        begin
          cv:=get_intconst;
          case actype of
            aitconst_8bit:
              def:=s8inttype;
            aitconst_16bit:
              def:=s16inttype;
            else
              def:=sizesinttype;
          end;
          if cv.uvalue>get_max_value(def).uvalue then
            def:=get_unsigned_inttype(def);
          adaptrange(def,cv,rc_implicit);
          result:=cv.svalue;
        end;

      var
        cur_line : longint;
        w : asizeint;
        hl : TAsmList;
        asmstat : tasmnode;
        sym : tsym;
        symtable : TSymtable;
        s : tsymstr;
        ac : tai_const;
        nesting : integer;
        tokenbuf : tdynamicarray;
      begin
        consume(_INLINE);
        consume(_LKLAMMER);
        hl:=TAsmList.create;
        asmstat:=casmnode.create(hl);
        asmstat.fileinfo:=current_filepos;
        tokenbuf:=tdynamicarray.Create(16);
        cur_line:=0;
        { Parse data blocks }
        repeat
          { Record one data block for further replaying.
            This is needed  since / is used as a data block delimiter and cause troubles
            with constant evaluation which is allowed inside a data block. }
          tokenbuf.reset;
          current_scanner.startrecordtokens(tokenbuf);
          nesting:=0;
          while current_scanner.token<>_SLASH do
            begin
              case current_scanner.token of
                _LKLAMMER:
                  inc(nesting);
                _RKLAMMER:
                  begin
                    dec(nesting);
                    if nesting<0 then
                      break;
                  end;
                _SEMICOLON:
                  consume(_RKLAMMER); { error }
                else
                  ; {no action}
              end;
              consume(current_scanner.token);
            end;
          current_scanner.stoprecordtokens;
          { Set the current token to ; to make the constant evaluator happy }
          current_scanner.token:=_SEMICOLON;
          { Parse recorded tokens }
          current_scanner.startreplaytokens(tokenbuf,false);

          if cur_line<>current_filepos.line then
            begin
              hl.concat(tai_force_line.Create);
              cur_line:=current_filepos.line;
            end;

          { Data size override }
          if try_to_consume(_GT) then
            actype:=aitconst_16bit
          else
            if try_to_consume(_LT) then
              actype:=aitconst_8bit
            else
              actype:=aitconst_128bit; { default size }
          sym:=nil;
          if current_scanner.token=_ID then
            begin
              if searchsym(current_scanner.pattern,sym,symtable) then
                begin
                  if sym.typ in [staticvarsym,localvarsym,paravarsym] then
                    begin
                      { Address of the static symbol or base offset for local symbols }
                      consume(_ID);
                      if (sym.typ=staticvarsym) and not (actype in [aitconst_128bit,aitconst_ptr]) then
                        Message1(type_e_integer_expr_expected,sym.name);
                      { Additional offset }
                      if current_scanner.token in [_PLUS,_MINUS] then
                        w:=eval_intconst
                      else
                        w:=0;
                      if sym.typ=staticvarsym then
                        s:=sym.mangledname
                      else
                        s:=sym.name;
                      ac:=tai_const.Createname(s,w);
                      if actype=aitconst_128bit then
                        ac.consttype:=aitconst_ptr
                      else
                        ac.consttype:=actype;
                      { For a local symbol it is needed to generate a constant with the symbols's stack offset.
                        The stack offset is unavailable rigth now and will be resolved later in tcgasmnode.pass_generate_code.
                        Set sym.bind:=AB_NONE to indicate that this is a local symbol. }
                      if sym.typ<>staticvarsym then
                        ac.sym.bind:=AB_NONE;
                      hl.concat(ac);
                    end
                  else
                    if sym.typ=constsym then
                      sym:=nil
                    else
                      begin
                        consume(_ID);
                        Message(asmr_e_wrong_sym_type);
                      end;
                end;
            end;

          if sym=nil then
            begin
              { Integer constant expression }
              w:=eval_intconst;
              case actype of
                aitconst_8bit:
                  hl.concat(tai_const.Create_8bit(w));
                aitconst_16bit:
                  hl.concat(tai_const.Create_16bit(w));
                else
                  if w<$100 then
                    hl.concat(tai_const.Create_8bit(w))
                  else
                    hl.concat(tai_const.Create_sizeint(w));
              end;
            end;

          if not try_to_consume(_SEMICOLON) then
            consume(_RKLAMMER); {error}
        until nesting<0;
        tokenbuf.free;
        tokenbuf := nil;
        { mark boundaries of assembler block, this is necessary for optimizer }
        hl.insert(tai_marker.create(mark_asmblockstart));
        hl.concat(tai_marker.create(mark_asmblockend));
        { Mark procedure that it has assembler blocks }
        include(current_procinfo.flags,pi_has_assembler_block);
        { Assume the function result is always used }
        if assigned(current_procinfo.procdef.funcretsym) then
          current_procinfo.procdef.funcretsym.IncRefCount;
        result:=asmstat;
      end;


    function statement(listscope:pinlinescope=nil) : tnode;
      var
         p,
         astatement,
         code       : tnode;
         filepos    : tfileposinfo;
         srsym      : tsym;
         srsymtable : TSymtable;
         s          : TIDString;
         ownscope   : tinlinescope;
      begin
         filepos:=current_tokenpos;
         code:=nil;
         if (current_scanner.token in [_VAR,_CONST]) and
            (m_inline_vars in current_settings.modeswitches) then
           begin
             if assigned(listscope) then
               code:=inline_declaration(listscope,true)
             else
               begin
                 { a declaration that is a statement on its own: its scope ends with it.
                   Only Delphi allows this }
                 if not (m_delphi in current_settings.modeswitches) then
                   Message(parser_e_inline_decl_needs_block);
                 init_inline_scope(ownscope);
                 code:=inline_declaration(@ownscope,false);
               end;
             { before the scope ends: an anonymous function in the initial value captures the
               variable while it is typechecked }
             typecheckpass(code);
             if not assigned(listscope) then
               close_inline_scope(ownscope,nil);
             code.fileinfo:=filepos;
             result:=code;
             exit;
           end;
         case current_scanner.token of
           _GOTO :
             begin
                if not(cs_support_goto in current_settings.moduleswitches) then
                  Message(sym_e_goto_and_label_not_supported);
                consume(_GOTO);
                if (current_scanner.token<>_INTCONST) and (current_scanner.token<>_ID) then
                  begin
                    Message(sym_e_label_not_found);
                    code:=cerrornode.create;
                  end
                else
                  begin
                     if current_scanner.token=_ID then
                       begin
                         srsym:=nil;
                         srsymtable:=nil;
                         consume_sym(srsym,srsymtable);
                       end
                     else
                      begin
                        if current_scanner.token<>_INTCONST then
                          internalerror(201008021);

                        { strip leading 0's in iso mode }
                        if (([m_iso,m_extpas]*current_settings.modeswitches)<>[]) then
                          while (length(current_scanner.pattern)>1) and (current_scanner.pattern[1]='0') do
                            delete(current_scanner.pattern,1,1);

                        searchsym(current_scanner.pattern,srsym,srsymtable);
                        if srsym=nil then
                          begin
                            identifier_not_found(current_scanner.pattern);
                            srsym:=generrorsym;
                            srsymtable:=nil;
                          end;
                        consume(current_scanner.token);
                      end;

                     if srsym.typ<>labelsym then
                       begin
                          Message(sym_e_id_is_no_label_id);
                          code:=cerrornode.create;
                       end
                     else
                       begin
                         { goto outside the current scope? }
                         if srsym.owner<>current_procinfo.procdef.localst then
                           begin
                             { allowed? }
                             if not(m_non_local_goto in current_settings.modeswitches) then
                               Message(parser_e_goto_outside_proc);
                             include(current_procinfo.flags,pi_has_global_goto);
                             if is_nested_pd(current_procinfo.procdef) then
                               current_procinfo.set_needs_parentfp(srsym.owner.symtablelevel);
                           end;
                         code:=cgotonode.create(tlabelsym(srsym));
                         tgotonode(code).labelsym:=tlabelsym(srsym);
                         { set flag that this label is used }
                         tlabelsym(srsym).used:=true;
                       end;
                  end;
             end;
           _BEGIN :
             begin
               code:=statement_block(_BEGIN);
               Include(TBlockNode(code).blocknodeflags, bnf_strippable);
             end;
           _IF :
             code:=if_statement;
           _CASE :
             code:=case_statement;
           _REPEAT :
             code:=repeat_statement;
           _WHILE :
             code:=while_statement;
           _FOR :
             code:=for_statement;
           _WITH :
             code:=with_statement;
           _TRY :
             code:=try_statement;
           _RAISE :
             code:=raise_statement;
           { semicolons,else until and end are ignored }
           _SEMICOLON,
           _ELSE,
           _UNTIL,
           _END:
             code:=cnothingnode.create;
           _FAIL :
             begin
                if (current_procinfo.procdef.proctypeoption<>potype_constructor) then
                  Message(parser_e_fail_only_in_constructor);
                consume(_FAIL);
                code:=cnodeutils.call_fail_node;
             end;
           _ASM :
             begin
               if parse_generic then
                 Message(parser_e_no_assembler_in_generic);
               code:=_asm_statement;
             end;
           _PLUS:
             begin
               Message(parser_e_syntax_error);
               consume(_PLUS);
             end;
           _INLINE:
             begin
               code:=tp_inline_statement;
             end;
           _EOF :
             if current_scanner.had_multiline_string then
               Message2(scan_f_unterminated_multiline_string,
                        tostr(current_scanner.multiline_start_line),
                        tostr(current_scanner.multiline_start_column))
             else
               Message(scan_f_end_of_file);
         else
           begin
             { don't typecheck yet, because that will also simplify, which may
               result in not detecting certain kinds of syntax errors --
               see mantis #15594 }
             p:=expr(false);
             { save the current_scanner.pattern here for latter usage, the label could be "000",
               even if we read an expression, the current_scanner.pattern is still valid if it's really
               a label (FK)
               if you want to mess here, take care of
               tests/webtbs/tw3546.pp
             }
             s:=current_scanner.pattern;

             { When a colon follows a intconst then transform it into a label }
             if (p.nodetype=ordconstn) and
                try_to_consume(_COLON) then
              begin
                { in iso mode, 0003: is equal to 3: }
                if (([m_iso,m_extpas]*current_settings.modeswitches)<>[]) then
                  searchsym(tostr(tordconstnode(p).value),srsym,srsymtable)
                else
                  searchsym(s,srsym,srsymtable);
                p.free;
                p := nil;

                if assigned(srsym) and
                   (srsym.typ=labelsym) then
                 begin
                   if tlabelsym(srsym).defined then
                     Message(sym_e_label_already_defined);
                   if symtablestack.top.symtablelevel<>srsymtable.symtablelevel then
                     begin
                       include(current_procinfo.flags,pi_has_interproclabel);
                       if (current_procinfo.procdef.proctypeoption in [potype_unitinit,potype_unitfinalize]) then
                         Message(sym_e_interprocgoto_into_init_final_code_not_allowed);
                     end;

                   tlabelsym(srsym).defined:=true;
                   p:=clabelnode.create(nil,tlabelsym(srsym));
                   tlabelsym(srsym).code:=p;
                 end
                else
                 begin
                   Message1(sym_e_label_used_and_not_defined,s);
                   p:=cnothingnode.create;
                 end;
              end;

             if p.nodetype=labeln then
               begin
                 if not(current_scanner.token in endtokens) then
                   begin
                     { a labelled declaration belongs to the statement list too }
                     astatement:=statement(listscope);
                     typecheckpass(astatement);
                     p:=cblocknode.create(cstatementnode.create(p,cstatementnode.create(astatement,nil)));
                     Include(TBlockNode(p).blocknodeflags, bnf_strippable);
                   end;
               end
             else
               { change a load of a procvar to a call. this is also
                 supported in fpc mode }
               if p.nodetype in [vecn,derefn,typeconvn,subscriptn,loadn] then
                 maybe_call_procvar(p,false);

             { blockn support because a read/write is changed into a blocknode
               with a separate statement for each read/write operation (JM)
               the same is true for val() if the third parameter is not 32 bit

               goto nodes are created by the compiler for non local exit statements, so
               include them as well
             }
             if not(p.nodetype in [nothingn,errorn,calln,ifn,assignn,breakn,inlinen,
                                   continuen,labeln,blockn,exitn,goton]) or
                ((p.nodetype=inlinen) and
                 not tinlinenode(p).may_ignore_result) or
                ((p.nodetype=calln) and
                 (assigned(tcallnode(p).procdefinition)) and
                 (tcallnode(p).procdefinition.proctypeoption=potype_operator)) then
               Message(parser_e_illegal_expression);

             if not assigned(p.resultdef) then
               do_typecheckpass(p);

             { Specify that we don't use the value returned by the call.
               This is used for :
                - dispose of temp stack space
                - dispose on FPU stack
                - extended syntax checking }
             if (p.nodetype=calln) then
               begin
                 exclude(tcallnode(p).callnodeflags,cnf_return_value_used);

                 { in $x- state, the function result must not be ignored }
                 if not(cs_extsyntax in current_settings.moduleswitches) and
                    not(is_void(p.resultdef)) and
                    { can be nil in case there was an error in the expression }
                    assigned(tcallnode(p).procdefinition) and
                    { allow constructor calls to drop the result if they are
                      called as instance methods instead of class methods }
                    not(
                      (tcallnode(p).procdefinition.proctypeoption=potype_constructor) and
                      is_class_or_object(tprocdef(tcallnode(p).procdefinition).struct) and
                      assigned(tcallnode(p).methodpointer) and
                      (tnode(tcallnode(p).methodpointer).resultdef.typ=objectdef)
                    ) then
                   Message(parser_e_illegal_expression);
               end;

             code:=p;
           end;
         end;
         if assigned(code) then
           begin
             typecheckpass(code);
             code.fileinfo:=filepos;
           end;
         statement:=code;
      end;


    function statement_block(starttoken : ttoken) : tnode;

      var
         first,last : tnode;
         filepos : tfileposinfo;
         scope : tinlinescope;

      begin
         first:=nil;
         last:=nil;
         filepos:=current_tokenpos;
         consume(starttoken);
         init_inline_scope(scope);

         while not((current_scanner.token=_END) or (current_scanner.token=_FINALIZATION)) do
           begin
              if first=nil then
                begin
                   last:=cstatementnode.create(statement(@scope),nil);
                   first:=last;
                end
              else
                begin
                   tstatementnode(last).right:=cstatementnode.create(statement(@scope),nil);
                   last:=tstatementnode(last).right;
                end;
              inc(scope.count);
              if ((current_scanner.token=_END) or (current_scanner.token=_FINALIZATION)) then
                break
              else
                begin
                   { if no semicolon, then error and go on }
                   if current_scanner.token<>_SEMICOLON then
                     begin
                        consume(_SEMICOLON);
                        consume_all_until(_SEMICOLON);
                     end;
                   consume(_SEMICOLON);
                end;
              consume_emptystats;
           end;

         close_inline_scope(scope,first);

         { don't consume the finalization token, it is consumed when
           reading the finalization block, but allow it only after
           an initialization ! }
         if (starttoken<>_INITIALIZATION) or (current_scanner.token<>_FINALIZATION) then
           consume(_END);

         last:=cblocknode.create(first);
         last.fileinfo:=filepos;
         statement_block:=last;
      end;


    function assembler_block : tnode;
      var
        p : tnode;
        {$if not(defined(sparcgen)) and not(defined(arm)) and not(defined(avr)) and not(defined(mips))}
        locals : longint;
        {$endif not(defined(sparcgen)) and not(defined(arm)) and not(defined(avr)) and not(defined(mips))}
        srsym : tsym;
      begin
         if parse_generic then
           message(parser_e_no_assembler_in_generic);

         { Rename the funcret so that recursive calls are possible }
         if not is_void(current_procinfo.procdef.returndef) then
           begin
             srsym:=TSym(current_procinfo.procdef.localst.Find(current_procinfo.procdef.procsym.name));
             if assigned(srsym) then
               srsym.realname:='$hiddenresult';
           end;

         { delphi uses register calling for assembler methods }
         if (m_delphi in current_settings.modeswitches) and
            (po_assembler in current_procinfo.procdef.procoptions) and
            not(po_hascallingconvention in current_procinfo.procdef.procoptions) then
           current_procinfo.procdef.proccalloption:=pocall_register;

         { force the asm statement }
         if current_scanner.token<>_ASM then
           consume(_ASM);
         include(current_procinfo.flags,pi_is_assembler);
         p:=_asm_statement;

{$if not(defined(sparcgen)) and not(defined(arm)) and not(defined(avr)) and not(defined(mips))}
         if (po_assembler in current_procinfo.procdef.procoptions) then
           begin
             { set the framepointer to esp for assembler functions when the
               following conditions are met:
               - if the are no local variables and parameters (except the allocated result)
               - no reference to the result variable (refcount<=1)
               - result is not stored as parameter
               - target processor has optional frame pointer save
                 (vm, i386, vm only currently)
             }
             locals:=tabstractlocalsymtable(current_procinfo.procdef.parast).count_locals;
             if (current_procinfo.procdef.localst.symtabletype=localsymtable) then
               inc(locals,tabstractlocalsymtable(current_procinfo.procdef.localst).count_locals);
             if (locals=0) and
                not (current_procinfo.procdef.owner.symtabletype in [ObjectSymtable,recordsymtable]) and
                (not assigned(current_procinfo.procdef.funcretsym) or
                 (tabstractvarsym(current_procinfo.procdef.funcretsym).refs<=1)) and
                not (df_generic in current_procinfo.procdef.defoptions) and
                not(paramanager.ret_in_param(current_procinfo.procdef.returndef,current_procinfo.procdef)) then
               begin
                 { Only need to set the framepointer, the locals will
                   be inserted with the correct reference in tcgasmnode.pass_generate_code }
                 current_procinfo.framepointer:=NR_STACK_POINTER_REG;
               end;
           end;
{$endif not(defined(sparcgen)) and not(defined(arm)) and not(defined(avr)) not(defined(mipsel))}

        { Flag the result as assigned when it is returned in a
          register.
        }
        if assigned(current_procinfo.procdef.funcretsym) and
            not (df_generic in current_procinfo.procdef.defoptions) and
           (not paramanager.ret_in_param(current_procinfo.procdef.returndef,current_procinfo.procdef)) then
          tabstractvarsym(current_procinfo.procdef.funcretsym).varstate:=vs_initialised;

        { because the END is already read we need to get the
          last_endtoken_filepos here (PFV) }
        last_endtoken_filepos:=current_tokenpos;

        assembler_block:=p;
      end;

end.
