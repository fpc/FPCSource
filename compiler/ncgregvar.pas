{
    Copyright (c) 1998-2002 by Florian Klaempfl

    Helper routines to determine and synchronize the register variables
    used by a node tree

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
unit ncgregvar;

{$i fpcdefs.inc}

interface

    uses
      node,
      cgbase,cgutils,
      aasmdata;

    type
      pusedregvars = ^tusedregvars;
      tusedregvars = record
        intregvars, addrregvars, fpuregvars, mmregvars: Tsuperregisterworklist;
      end;

    procedure get_used_regvars(n: tnode; var rv: tusedregvars);
    { same as get_used_regvars for the loop node n with the body body, but omits
      register variables which are, according to the dfa, live neither at the start
      of the loop nor at the start of its body: they are completely written in each
      iteration before they are read, so their registers need not be kept alive
      during the whole loop }
    procedure get_used_regvars_loop(n,body: tnode; var rv: tusedregvars);
    procedure gen_sync_regvars(list:TAsmList; var rv: tusedregvars);

implementation

  uses
    cclasses,cdynset,
    globtype,globals,
    defutil,
    symconst,symdef,symsym,
    procinfo,paramgr,
    nbas,nld,nmem,nutils,
    optbase,
    cpubase,cgobj;


    procedure add_regvars(var rv: tusedregvars; const location: tlocation);
      begin
        case location.loc of
          LOC_CREGISTER:
{$if defined(cpu64bitalu)}
            if location.size in [OS_128,OS_S128] then
              begin
                rv.intregvars.addnodup(getsupreg(location.register128.reglo));
                rv.intregvars.addnodup(getsupreg(location.register128.reghi));
              end
            else
{$elseif defined(cpu32bitalu)}
            if location.size in [OS_64,OS_S64] then
              begin
                rv.intregvars.addnodup(getsupreg(location.register64.reglo));
                rv.intregvars.addnodup(getsupreg(location.register64.reghi));
              end
            else
{$elseif defined(cpu16bitalu)}
            if location.size in [OS_64,OS_S64] then
              begin
                rv.intregvars.addnodup(getsupreg(location.register64.reglo));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(location.register64.reglo)));
                rv.intregvars.addnodup(getsupreg(location.register64.reghi));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(location.register64.reghi)));
              end
            else
            if location.size in [OS_32,OS_S32] then
              begin
                rv.intregvars.addnodup(getsupreg(location.register));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(location.register)));
              end
            else
{$elseif defined(cpu8bitalu)}
            if location.size in [OS_64,OS_S64] then
              begin
                rv.intregvars.addnodup(getsupreg(location.register64.reglo));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(location.register64.reglo)));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(cg.GetNextReg(location.register64.reglo))));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(cg.GetNextReg(cg.GetNextReg(location.register64.reglo)))));
                rv.intregvars.addnodup(getsupreg(location.register64.reghi));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(location.register64.reghi)));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(cg.GetNextReg(location.register64.reghi))));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(cg.GetNextReg(cg.GetNextReg(location.register64.reghi)))));
              end
            else
            if location.size in [OS_32,OS_S32] then
              begin
                rv.intregvars.addnodup(getsupreg(location.register));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(location.register)));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(cg.GetNextReg(location.register))));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(cg.GetNextReg(cg.GetNextReg(location.register)))));
              end
            else
            if location.size in [OS_16,OS_S16] then
              begin
                rv.intregvars.addnodup(getsupreg(location.register));
                rv.intregvars.addnodup(getsupreg(cg.GetNextReg(location.register)));
              end
            else
{$endif}
              if getregtype(location.register)=R_INTREGISTER then
                rv.intregvars.addnodup(getsupreg(location.register))
              else
                rv.addrregvars.addnodup(getsupreg(location.register));
          LOC_CFPUREGISTER:
            rv.fpuregvars.addnodup(getsupreg(location.register));
          LOC_CMMREGISTER:
            rv.mmregvars.addnodup(getsupreg(location.register));
          else
            ;
        end;
      end;


    function do_get_used_regvars(var n: tnode; arg: pointer): foreachnoderesult;
      var
        rv: pusedregvars absolute arg;
      begin
        case (n.nodetype) of
          temprefn:
            { We only have to synchronise a tempnode before a loop if it is }
            { not created inside the loop, and only synchronise after the   }
            { loop if it's not destroyed inside the loop. If it's created   }
            { before the loop and not yet destroyed, then before the loop   }
            { is secondpassed tempinfo^.valid will be true, and we get the  }
            { correct registers. If it's not destroyed inside the loop,     }
            { then after the loop has been secondpassed tempinfo^.valid     }
            { be true and we also get the right registers. In other cases,  }
            { tempinfo^.valid will be false and so we do not add            }
            { unnecessary registers. This way, we don't have to look at     }
            { tempcreate and tempdestroy nodes to get this info (JM)        }
            if (ti_valid in ttemprefnode(n).tempflags) then
              add_regvars(rv^,ttemprefnode(n).tempinfo^.location);
          loadn:
            if (tloadnode(n).symtableentry.typ in [staticvarsym,localvarsym,paravarsym]) then
              add_regvars(rv^,tabstractnormalvarsym(tloadnode(n).symtableentry).localloc);
          loadparentfpn:
            if current_procinfo.procdef.parast.symtablelevel>tloadparentfpnode(n).parentpd.parast.symtablelevel then
              add_regvars(rv^,tparavarsym(current_procinfo.procdef.parentfpsym).localloc);
          vecn:
            begin
              { range checks sometimes need the high parameter }
              if (cs_check_range in current_settings.localswitches) and
                 (is_open_array(tvecnode(n).left.resultdef) or
                  is_array_of_const(tvecnode(n).left.resultdef)) and
                 not(current_procinfo.procdef.proccalloption in cdecl_pocalls) then
                add_regvars(rv^,tabstractnormalvarsym(get_high_value_sym(tparavarsym(tloadnode(tvecnode(n).left).symtableentry))).localloc)
            end;
          else
            ;
        end;
        result := fen_true;
      end;


    procedure get_used_regvars(n: tnode; var rv: tusedregvars);
      begin
        foreachnodestatic(n,@do_get_used_regvars,@rv);
      end;


    type
      tusedregvarsloopinfo = record
        rv : pusedregvars;
        nodemap : TFPList;
        looplife,
        bodylife : tdfaset;
      end;
      pusedregvarsloopinfo = ^tusedregvarsloopinfo;


    function do_get_used_regvars_loop(var n: tnode; arg: pointer): foreachnoderesult;
      var
        info: pusedregvarsloopinfo absolute arg;
        sym: tabstractnormalvarsym;
      begin
        if (n.nodetype=loadn) and
           (tloadnode(n).symtableentry.typ in [staticvarsym,localvarsym,paravarsym]) then
          begin
            sym:=tabstractnormalvarsym(tloadnode(n).symtableentry);
            { the register variable can be omitted if
               - its register contains its value and not its address
                 (the dfa tracks the value)
               - the node has been handled by the dfa, nodes created after the dfa
                 have no valid index
               - it is live neither at the start of the loop nor at the start of the body
                 (an assignment to a part of a variable, e.g. a record field, is also
                 a use of the variable for the dfa, see AddDefUse in optdfa) }
            if not((sym.typ=paravarsym) and
                   paramanager.push_addr_param(sym.varspez,sym.vardef,current_procinfo.procdef.proccalloption)) and
               assigned(n.optinfo) and
               (n.optinfo^.index<aword(info^.nodemap.count)) and
               tnode(info^.nodemap[n.optinfo^.index]).isequal(n) and
               not(n.optinfo^.index in info^.looplife) and
               not(n.optinfo^.index in info^.bodylife) then
              begin
                result:=fen_true;
                exit;
              end;
          end;
        result:=do_get_used_regvars(n,info^.rv);
      end;


    procedure get_used_regvars_loop(n,body: tnode; var rv: tusedregvars);
      var
        info: tusedregvarsloopinfo;
      begin
        info.nodemap:=current_procinfo.get_dfa_nodemap;
        { if exceptions are used, there are no register variables, so the dfa
          information is not needed; further, the nodemap might contain already freed
          nodes: on SEH targets, the code of a finally block is freed as soon as it has
          been generated, see tcgprocinfo.generate_exceptfilter }
        if (pi_uses_exceptions in current_procinfo.flags) or
           not(assigned(info.nodemap)) or
           not(assigned(n.optinfo)) or
           not(assigned(body)) or
           not(assigned(body.optinfo)) then
          begin
            get_used_regvars(n,rv);
            exit;
          end;
        info.rv:=@rv;
        info.looplife:=n.optinfo^.life;
        info.bodylife:=body.optinfo^.life;
        foreachnodestatic(n,@do_get_used_regvars_loop,@info);
      end;


    procedure gen_sync_regvars(list:TAsmList; var rv: tusedregvars);
      var
        count: longint;
      begin
        for count := 1 to rv.intregvars.length do
          cg.a_reg_sync(list,newreg(R_INTREGISTER,rv.intregvars.readidx(count-1),R_SUBWHOLE));
        for count := 1 to rv.addrregvars.length do
          cg.a_reg_sync(list,newreg(R_ADDRESSREGISTER,rv.addrregvars.readidx(count-1),R_SUBWHOLE));
        for count := 1 to rv.fpuregvars.length do
          cg.a_reg_sync(list,newreg(R_FPUREGISTER,rv.fpuregvars.readidx(count-1),R_SUBWHOLE));
        for count := 1 to rv.mmregvars.length do
          cg.a_reg_sync(list,newreg(R_MMREGISTER,rv.mmregvars.readidx(count-1),R_SUBWHOLE));
      end;

end.
