{
    General tree transformations

    Copyright (c) 2013 by Florian Klaempfl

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

{ $define DEBUG_NORMALIZE}

{ this unit implements routines to perform all-purpose tree transformations }
unit opttree;

{$i fpcdefs.inc}

  interface

    uses
      node;

    { tries to bring the tree in a normalized form:
       - expressions are free of control statements
       - callinitblock/callcleanupblocks are converted into statements

      rationale is that this simplifies data flow analysis

      returns true, if this was successful; if not, the tree might be
      normalized partially, but it is still valid

      changed is set to true if the node tree has been changed, else it is left unchanged,
      so the same variable can be passed to several optimizations
    }
    function normalize(var n : tnode;var changed : boolean) : Boolean;

  implementation
    uses
      verbose,
      globtype,
      cgbase,
      defutil,
      nbas,ncal,nflw,nset,
      nutils,
      pass_1;

    type
      { information about the statement being normalized }
      pnormalizeinfo = ^tnormalizeinfo;
      tnormalizeinfo = record
        { the slot in front of the statement: code moved out of the statement
          is inserted here, the slot is advanced after each insertion so the
          moved code keeps its order }
        insertslot : pnode;
        { the statement itself, code to be executed after it is inserted
          directly behind it }
        stmt : tstatementnode;
        { the block whose result is extracted }
        valueblock : tnode;
        success : boolean;
      end;

    var
      { set to true if normalize changed the node tree }
      normalize_changed : boolean;


    function normalize_list(var list : tnode) : boolean;forward;
    function normalize_expr(var n : tnode;info : pnormalizeinfo) : boolean;forward;


    function hasblock(var n : tnode;arg : pointer) : foreachnoderesult;
      begin
        result:=fen_false;
        if n.nodetype=blockn then
          result:=fen_norecurse_true;
      end;


    { scan the block's top-level statements for a tempdeletenode referring to
      the given tempinfo, unlink it (replace its statement slot with a
      nothingnode) and return it; nil if not found. Matches the flat
      tempcreate/.../tempdelete pattern emitted around internalstatements
      blocks (nested deletes not expected) }
    function block_extract_tempdelete(block : tblocknode; ti : ptempinfo) : ttempdeletenode;
      var
        s : tstatementnode;
      begin
        result:=nil;
        s:=tstatementnode(block.left);
        while assigned(s) do
          begin
            if assigned(s.left) and
               (s.left.nodetype=tempdeleten) and
               (ttempdeletenode(s.left).tempinfo=ti) then
              begin
                result:=ttempdeletenode(s.left);
                s.left:=cnothingnode.create;
                exit;
              end;
            s:=tstatementnode(s.right);
          end;
      end;


    { normalizes a block in statement position or a statement which is
      executed conditionally or repeatedly (a branch of an if or case, a loop
      body, a try or except block): code moved out of it must not leave it,
      so a statement which is not a block is put into a new block }
    function normalize_branch(var n : tnode) : boolean;
      begin
        result:=true;
        if not assigned(n) then
          exit;
        if n.nodetype<>blockn then
          begin
            if not(foreachnodestatic(n,@hasblock,nil)) then
              exit;
            n:=cblocknode.create(cstatementnode.create(n,nil));
            do_firstpass(n);
            normalize_changed:=true;
          end;
        if assigned(tblocknode(n).left) and (tblocknode(n).left.nodetype<>statementn) then
          internalerror(2013120502);
        result:=normalize_list(tblocknode(n).left);
      end;


    procedure insert_before(info : pnormalizeinfo;n : tnode);
      var
        hp : tstatementnode;
      begin
        hp:=cstatementnode.create(n,info^.insertslot^);
        info^.insertslot^:=hp;
        info^.insertslot:=@hp.right;
        normalize_changed:=true;
      end;


    procedure insert_after(info : pnormalizeinfo;n : tnode);
      begin
        info^.stmt.right:=cstatementnode.create(n,info^.stmt.right);
        normalize_changed:=true;
      end;


    { moves the tempdelete of a temp used by the result of a block behind the
      statement }
    function lift_tempdelete(var n : tnode;arg : pointer) : foreachnoderesult;
      var
        tempdelnode : ttempdeletenode;
      begin
        result:=fen_false;
        if n.nodetype=temprefn then
          begin
            tempdelnode:=block_extract_tempdelete(tblocknode(pnormalizeinfo(arg)^.valueblock),ttemprefnode(n).tempinfo);
            if assigned(tempdelnode) then
              insert_after(pnormalizeinfo(arg),tempdelnode);
          end;
      end;


    { moves the statements of a block used as a value in front of the statement
      and replaces the block by its result; the result is not copied as the block
      might be used as a reference, e.g. a range checked array access on the left
      side of an assignment }
    function extract_valueblock(var n : tnode;info : pnormalizeinfo) : boolean;
      var
        hp : tstatementnode;
        res : pnode;
        movedblock : tnode;
      begin
        { search for the result of the block node }
        res:=nil;
        hp:=tstatementnode(tblocknode(n).left);
        while assigned(hp) do
          begin
            if assigned(hp.left) then
              res:=@hp.left;
            hp:=tstatementnode(hp.right);
          end;
        if not(assigned(res)) or
          not(assigned(tblocknode(n).resultdef)) or
          is_void(tblocknode(n).resultdef) or
          not(assigned(res^.resultdef)) or
          is_void(res^.resultdef) then
          begin
            { no value, so the block cannot be extracted, normalize its
              statements in place }
            result:=normalize_branch(n);
            exit;
          end;
        { the temps used by the result must live till the end of the statement
          (otherwise IE 200108231) }
        info^.valueblock:=n;
        foreachnodestatic(res^,@lift_tempdelete,info);
        movedblock:=n;
        n:=res^;
        res^:=cnothingnode.create;
        insert_before(info,movedblock);
        { the moved block and the result might contain blocks themselves }
        result:=normalize_list(tblocknode(movedblock).left) and
          normalize_expr(n,info);
      end;


    { normalizes an expression of the statement described by arg: blocks and
      call init/cleanup code are moved in front of or behind the statement }
    function searchexpr(var n : tnode;arg : pointer) : foreachnoderesult;
      var
        info : pnormalizeinfo;
        initblock : tnode;
      begin
        info:=pnormalizeinfo(arg);
        result:=fen_false;
        if not(info^.success) then
          begin
            result:=fen_norecurse_false;
            exit;
          end;
        case n.nodetype of
          andn,orn:
            { the right operand of a short-circuit boolean expression is
              evaluated conditionally, so nothing can be moved out of it }
            if doshortbooleval(n) and foreachnodestatic(tbinarynode(n).right,@hasblock,nil) then
              info^.success:=false;
          calln:
            begin
              if assigned(tcallnode(n).callinitblock) then
                begin
                  initblock:=tcallnode(n).callinitblock;
                  tcallnode(n).callinitblock:=nil;
                  insert_before(info,initblock);
                  if not(normalize_list(tblocknode(initblock).left)) then
                    info^.success:=false;
                end;
              if assigned(tcallnode(n).callcleanupblock) then
                begin
                  { the code behind the statement is normalized as part of
                    the statement list }
                  insert_after(info,tcallnode(n).callcleanupblock);
                  tcallnode(n).callcleanupblock:=nil;
                end;
            end;
          tempcreaten:
            begin
              { the init code is executed by the tempcreate and might use the
                temp itself (e.g. as function result), so nothing can be moved
                out of it }
              if assigned(ttempcreatenode(n).tempinfo^.tempinitcode) and
                 foreachnodestatic(ttempcreatenode(n).tempinfo^.tempinitcode,@hasblock,nil) then
                info^.success:=false;
              result:=fen_norecurse_false;
            end;
          callparan:
            { code executed after the call }
            if assigned(tcallparanode(n).fparacopyback) and
               foreachnodestatic(tcallparanode(n).fparacopyback,@hasblock,nil) then
              info^.success:=false;
          blockn:
            begin
              if not(extract_valueblock(n,info)) then
                info^.success:=false;
              result:=fen_norecurse_false;
            end;
          { control flow nodes are expected only in blocks }
          ifn,whilerepeatn,forn,casen,tryexceptn,tryfinallyn,onn,labeln,goton,
          breakn,continuen:
            info^.success:=false;
          else
            ;
        end;
        if not(info^.success) then
          result:=fen_norecurse_false;
      end;


    { normalizes the expression n of the statement described by info }
    function normalize_expr(var n : tnode;info : pnormalizeinfo) : boolean;
      begin
        if assigned(n) then
          foreachnodestatic(n,@searchexpr,info);
        result:=info^.success;
      end;


    function normalize_statement(info : pnormalizeinfo) : boolean;
      var
        n : tnode;
        i : longint;
      begin
        n:=info^.stmt.left;
        result:=true;
        if not assigned(n) then
          exit;
        case n.nodetype of
          blockn:
            result:=normalize_branch(info^.stmt.left);
          ifn:
            result:=normalize_expr(tifnode(n).left,info) and
              normalize_branch(tifnode(n).right) and
              normalize_branch(tifnode(n).t1);
          whilerepeatn:
            { the condition is evaluated in every iteration }
            result:=not(foreachnodestatic(twhilerepeatnode(n).left,@hasblock,nil)) and
              normalize_branch(twhilerepeatnode(n).right);
          forn:
            { the bounds are evaluated once before the loop }
            result:=normalize_expr(tfornode(n).left,info) and
              normalize_expr(tfornode(n).right,info) and
              normalize_expr(tfornode(n).t1,info) and
              normalize_branch(tfornode(n).t2);
          casen:
            begin
              result:=normalize_expr(tcasenode(n).left,info);
              for i:=0 to tcasenode(n).blocks.count-1 do
                if result and assigned(tcasenode(n).blocks[i]) then
                  result:=normalize_branch(pcaseblock(tcasenode(n).blocks[i])^.statement);
              result:=result and normalize_branch(tcasenode(n).elseblock);
            end;
          tryexceptn:
            begin
              result:=normalize_branch(ttryexceptnode(n).left) and
                normalize_branch(ttryexceptnode(n).t1);
              n:=ttryexceptnode(n).right;
              while result and assigned(n) do
                begin
                  if n.nodetype<>onn then
                    begin
                      result:=not(foreachnodestatic(n,@hasblock,nil));
                      break;
                    end;
                  result:=normalize_branch(tonnode(n).right);
                  n:=tonnode(n).left;
                end;
            end;
          tryfinallyn:
            result:=normalize_branch(ttryfinallynode(n).left) and
              normalize_branch(ttryfinallynode(n).right) and
              normalize_branch(ttryfinallynode(n).third);
          { no code can be inserted behind a raise statement }
          raisen,labeln,goton,breakn,continuen,exitn,onn:
            result:=not(foreachnodestatic(info^.stmt.left,@hasblock,nil));
          else
            result:=normalize_expr(info^.stmt.left,info);
        end;
      end;


    { normalizes a list of statements, code moved out of a statement is
      inserted into the list }
    function normalize_list(var list : tnode) : boolean;
      var
        slot : pnode;
        info : tnormalizeinfo;
      begin
        result:=true;
        slot:=@list;
        while assigned(slot^) do
          begin
            if slot^.nodetype<>statementn then
              internalerror(2026121001);
            info.insertslot:=slot;
            info.stmt:=tstatementnode(slot^);
            info.success:=true;
            if not(normalize_statement(@info)) then
              begin
                result:=false;
                exit;
              end;
            { continue behind the statement, code inserted behind it is
              normalized as part of the list }
            slot:=@info.stmt.right;
          end;
      end;


    function normalize(var n: tnode;var changed : boolean) : Boolean;
      begin
{$ifdef DEBUG_NORMALIZE}
        writeln('******************************************** Before ********************************************');
        printnode(output,n);
{$endif DEBUG_NORMALIZE}
        normalize_changed:=false;
        Result:=normalize_branch(n);
        { a partial normalization changes the tree as well }
        if normalize_changed then
          changed:=true;
{$ifdef DEBUG_NORMALIZE}
        if Result then
          begin
            writeln('******************************************** After ********************************************');
            printnode(output,n);
          end
        else
          writeln('************************* Normalization not possible ********************************');
{$endif DEBUG_NORMALIZE}
      end;


end.
