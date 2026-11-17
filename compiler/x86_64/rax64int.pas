{
    Copyright (c) 1998-2006 by Carl Eric Codere and Peter Vreman

    Does the parsing for the x86-64 intel styled inline assembler.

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
Unit rax64int;

{$i fpcdefs.inc}

  interface

    uses
      aasmtai,
      rax86int;

    type
      { Delphi's pseudo-ops for the prologue of a Win64 assembler routine }
      tframepseudoop=(fpo_none,fpo_pushnv,fpo_savenv,fpo_params,fpo_noframe);

      tx8664intreader = class(tx86intreader)
        actsehdirective: TAsmSehDirective;
        actframeop: tframepseudoop;
        function is_targetdirective(const s:string):boolean;override;
        procedure HandleTargetDirective;override;
      private
        procedure HandleFramePseudoOp;
      end;


  implementation

    uses
      globtype,
      cutils,
      systems,
      verbose,
      cgbase,
      symconst,
      procinfo,cpupi,
      cpubase,
      rabase;

    const
      { x86_64 subset of SEH directives. .seh_proc and .seh_endproc excluded
        because they are generated automatically when needed. }
      recognized_directives: set of TAsmSehDirective=[
        ash_endprologue,ash_handler,ash_handlerdata,
        ash_setframe,ash_stackalloc,ash_pushreg,
        ash_savereg,ash_savexmm,ash_pushframe{,
        ash_pushnv,ash_savenv }
      ];

      { max offset and bitmask for .seh_savereg and .seh_setframe }
      maxoffset: array[boolean] of aint=(high(dword), 240);
      modulo: array[boolean] of integer=(7, 15);

      framepseudoopstr: array[tframepseudoop] of string[8]=(
        '','.pushnv','.savenv','.params','.noframe');

    function tx8664intreader.is_targetdirective(const s:string):boolean;
      var
        i: TAsmSehDirective;
        lop: tframepseudoop;
      begin
        result:=false;
        if not (target_info.system in systems_x86_64_seh) then exit;

        actframeop:=fpo_none;
        for lop:=succ(fpo_none) to high(tframepseudoop) do
          if lower(s)=framepseudoopstr[lop] then
            begin
              actframeop:=lop;
              result:=true;
              exit;
            end;

        for i:=low(TAsmSehDirective) to high(TAsmSehDirective) do
          begin
            if not (i in recognized_directives) then
              continue;
            if s=sehdirectivestr[i] then
              begin
                actsehdirective:=i;
                result:=true;
                break;
              end;
          end;
        { allow SEH directives only in pure assember routines }
        if result and not (po_assembler in current_procinfo.procdef.procoptions) then
          begin
            Message(asmr_e_seh_in_pure_asm_only);
            result:=false;
          end;
      end;


    procedure tx8664intreader.HandleTargetDirective;
      var
        hreg: TRegister;
        hnum: aint;
        flags: integer;
        ai: tai_seh_directive;
        hs: string;
        err: boolean;
      begin
        if actasmtoken<>AS_TARGET_DIRECTIVE then
          InternalError(2011100203);
        if actframeop<>fpo_none then
          begin
            HandleFramePseudoOp;
            exit;
          end;
        Consume(AS_TARGET_DIRECTIVE);
        if pi_saves_asm_regs in current_procinfo.flags then
          Message(asmr_e_frame_pseudo_op_with_seh);
        Include(current_procinfo.flags,pi_has_unwind_info);
        case actsehdirective of
          { TODO: .seh_pushframe is supposed to have a boolean parameter,
                  but GAS 2.21 does not support it. }
          ash_endprologue,
          ash_pushframe,
          ash_handlerdata:
            curlist.concat(cai_seh_directive.create(actsehdirective));
          ash_handler:
            begin
              hs:=actasmpattern;
              Consume(AS_ID);
              flags:=0;
              err:=false;
              while actasmtoken=AS_COMMA do
                begin
                  Consume(AS_COMMA);
                  if actasmtoken=AS_ID then
                    begin
                      uppervar(actasmpattern);
                      if actasmpattern='@EXCEPT' then
                        flags:=flags or 1
                      else if actasmpattern='@UNWIND' then
                        flags:=flags or 2
                      else
                        err:=true;
                      Consume(AS_ID);
                    end
                  else
                    err:=true;
                  if err then
                    begin
                      Message(asmr_e_syntax_error);
                      RecoverConsume(false);
                      exit;
                    end;
                end;

              ai:=cai_seh_directive.create_name(ash_handler,hs);
              ai.data.flags:=flags;
              curlist.concat(ai);
            end;
          ash_stackalloc:
            begin
              hnum:=BuildConstExpression;//(false,false);
              if (hnum<0) or (hnum>high(dword)) or ((hnum and 7)<>0) then
                Message1(asmr_e_bad_seh_directive_offset,sehdirectivestr[ash_stackalloc])
              else
                curlist.concat(cai_seh_directive.create_offset(ash_stackalloc,hnum));
            end;
          //ash_pushnv,
          ash_pushreg:
            begin
              hreg:=actasmregister;
              Consume(AS_REGISTER);
              if (getregtype(hreg)<>R_INTREGISTER) or (getsubreg(hreg)<>R_SUBQ) then
                Message1(asmr_e_bad_seh_directive_register,sehdirectivestr[ash_pushreg])
              else
                curlist.concat(cai_seh_directive.create_reg(ash_pushreg,hreg));
            end;
          ash_setframe,
          ash_savereg:
            begin
              hreg:=actasmregister;
              Consume(AS_REGISTER);
              if (getregtype(hreg)<>R_INTREGISTER) or (getsubreg(hreg)<>R_SUBQ) then
                Message1(asmr_e_bad_seh_directive_register,sehdirectivestr[actsehdirective]);
              Consume(AS_COMMA);
              hnum:=BuildConstExpression;//(false,false);
              if (hnum<0) or (hnum>maxoffset[actsehdirective=ash_setframe]) or
                ((hnum mod modulo[actsehdirective=ash_setframe])<>0) then
                Message1(asmr_e_bad_seh_directive_offset,sehdirectivestr[actsehdirective])
              else
                curlist.concat(cai_seh_directive.create_reg_offset(actsehdirective,hreg,hnum));
            end;
          //ash_savenv,
          ash_savexmm:
            begin
              hreg:=actasmregister;
              Consume(AS_REGISTER);
              if (getregtype(hreg)<>R_MMREGISTER) then
                Message1(asmr_e_bad_seh_directive_register,sehdirectivestr[ash_savexmm]);
              Consume(AS_COMMA);
              hnum:=BuildConstExpression;//(false,false);
              if (hnum<0) or (hnum>high(dword)) or ((hnum and 15)<>0) then
                Message1(asmr_e_bad_seh_directive_offset,sehdirectivestr[ash_savexmm])
              else
                curlist.concat(cai_seh_directive.create_reg_offset(actsehdirective,hreg,hnum));
            end;
          else
            InternalError(2018022401);
        end;
        if actasmtoken<>AS_SEPARATOR then
          Consume(AS_SEPARATOR);
      end;


    { .PUSHNV <register>, .SAVENV <xmm register>, .PARAMS <count>, .NOFRAME: settings for the prologue the compiler generates }
    procedure tx8664intreader.HandleFramePseudoOp;
      var
        lreg: TRegister;
        lnum: aint;
        lop: tframepseudoop;
      begin
        lop:=actframeop;
        actframeop:=fpo_none;
        Consume(AS_TARGET_DIRECTIVE);
        if not (po_assembler in current_procinfo.procdef.procoptions) then
          begin
            Message1(asmr_e_frame_pseudo_op_pure_asm_only,upper(framepseudoopstr[lop]));
            RecoverConsume(false);
            exit;
          end;
        if po_nostackframe in current_procinfo.procdef.procoptions then
          begin
            if lop<>fpo_noframe then
              Message1(asmr_e_frame_pseudo_op_nostackframe,upper(framepseudoopstr[lop]));
            RecoverConsume(false);
            exit;
          end;
        if pi_has_unwind_info in current_procinfo.flags then
          Message(asmr_e_frame_pseudo_op_with_seh);
        include(current_procinfo.flags,pi_saves_asm_regs);
        with tcpuprocinfo(current_procinfo) do
          begin
            case lop of
              fpo_pushnv:
                begin
                  lreg:=actasmregister;
                  Consume(AS_REGISTER);
                  if (getregtype(lreg)<>R_INTREGISTER) or (getsubreg(lreg)<>R_SUBQ) or
                     (getsupreg(lreg)=RS_RSP) then
                    Message1(asmr_e_bad_seh_directive_register,upper(framepseudoopstr[lop]))
                  else if getsupreg(lreg) in [RS_RBX,RS_RBP,RS_RSI,RS_RDI,RS_R12,RS_R13,RS_R14,RS_R15] then
                    curlist.concat(tai_regalloc.markused(lreg));
                end;
              fpo_savenv:
                begin
                  lreg:=actasmregister;
                  Consume(AS_REGISTER);
                  if (getregtype(lreg)<>R_MMREGISTER) or (getsubreg(lreg)<>R_SUBMMX) then
                    Message1(asmr_e_bad_seh_directive_register,upper(framepseudoopstr[lop]))
                  else if getsupreg(lreg) in [RS_XMM6..RS_XMM15] then
                    curlist.concat(tai_regalloc.markused(lreg));
                end;
              fpo_params:
                begin
                  if actasmtoken in [AS_SEPARATOR,AS_END] then
                    begin
                      Message(asmr_e_invalid_constant_expression);
                      exit;
                    end;
                  lnum:=BuildConstExpression;
                  if lnum>high(longint) div 64 then
                    Message1(asmr_e_bad_seh_directive_offset,upper(framepseudoopstr[lop]))
                  else
                    begin
                      asmparams:=true;
                      allocate_push_parasize(8*max(lnum,4));
                    end;
                end;
              fpo_noframe:
                asmnoframe:=true;
              else
                internalerror(2026121001);
            end;
          end;
        if actasmtoken<>AS_SEPARATOR then
          Consume(AS_SEPARATOR);
      end;


    const
      asmmode_x86_64_intel_info : tasmmodeinfo =
              (
                id    : asmmode_x86_64_intel;
                idtxt : 'INTEL';
                casmreader : tx8664intreader;
              );

initialization
  RegisterAsmMode(asmmode_x86_64_intel_info);
end.
