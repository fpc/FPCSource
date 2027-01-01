{
    Copyright (c) 1998-2002 by Florian Klaempfl

    Generate x86-64 assembler for type converting nodes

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
unit nx64cnv;

{$i fpcdefs.inc}

interface

    uses
      node,defutil,pass_1,
      nx86cnv;

    type
       tx8664typeconvnode = class(tx86typeconvnode)
         protected
         function first_nothing : tnode;override;
         { procedure second_int_to_int;override; }
         { procedure second_string_to_string;override; }
         { procedure second_cstring_to_pchar;override; }
         { procedure second_string_to_chararray;override; }
         { procedure second_array_to_pointer;override; }
         { procedure second_pointer_to_array;override; }
         { procedure second_chararray_to_string;override; }
         { procedure second_char_to_string;override; }
         { function first_int_to_real: tnode; override; }
         function first_int_to_real : tnode;override;
         procedure second_int_to_real;override;
         { procedure second_real_to_real;override; }
         { procedure second_cord_to_pointer;override; }
         { procedure second_proc_to_procvar;override; }
         { procedure second_bool_to_int;override; }
         { procedure second_int_to_bool;override; }
         { procedure second_load_smallset;override;  }
         { procedure second_ansistring_to_pchar;override; }
         { procedure second_pchar_to_string;override; }
         { procedure second_class_to_intf;override;  }
         { procedure second_char_to_char;override; }
       end;


implementation

    uses
      verbose,globals,globtype,
      aasmbase,aasmtai,aasmdata,aasmcpu,
      symconst,symdef,
      cgbase,cga,
      ncnv,
      cpubase,cpuinfo,
      cgutils,cgobj,hlcgobj,cgx86;


    function tx8664typeconvnode.first_nothing : tnode;
      begin
        result:=nil;
        { If typecasting between a Single or Double and a record of equal size,
          we can use MOVD and MOVQ }
        if (resultdef.typ in [recorddef,orddef]) and
          use_vectorfpu(left.resultdef) and
          (resultdef.size=left.resultdef.size) then
          expectloc:=LOC_MMREGISTER
        else if (left.resultdef.typ in [recorddef,orddef]) and
          use_vectorfpu(resultdef) and
          (resultdef.size=left.resultdef.size) then
          expectloc:=LOC_REGISTER
        else
          result:=inherited first_nothing;
      end;


    function tx8664typeconvnode.first_int_to_real : tnode;
      begin
        result:=nil;
        if use_vectorfpu(resultdef) and
           (torddef(left.resultdef).ordtype=u32bit) and
           not(FPUX86_HAS_AVX512F in fpu_capabilities[current_settings.fputype]) then
          begin
            inserttypeconv(left,s64inttype);
            firstpass(left);
          end
        else
          result:=inherited first_int_to_real;
       if use_vectorfpu(resultdef) then
         expectloc:=LOC_MMREGISTER;
      end;


    procedure tx8664typeconvnode.second_int_to_real;
      var
         lsmall,ldone : tasmlabel;
         op,addop : tasmop;
         halfreg,bit0reg : tregister;
      begin
        if use_vectorfpu(resultdef) and not(FPUX86_HAS_AVX512F in fpu_capabilities[current_settings.fputype]) then
          begin
            if is_double(resultdef) then
              begin
                op:=A_CVTSI2SD;
                addop:=A_ADDSD;
              end
            else if is_single(resultdef) then
              begin
                op:=A_CVTSI2SS;
                addop:=A_ADDSS;
              end
            else
              internalerror(200506061);

            location_reset(location,LOC_MMREGISTER,def_cgsize(resultdef));
            location.register:=cg.getmmregister(current_asmdata.CurrAsmList,location.size);

            case torddef(left.resultdef).ordtype of
              u64bit:
                begin
                  if not(left.location.loc in [LOC_REGISTER,LOC_CREGISTER]) then
                    hlcg.location_force_reg(current_asmdata.CurrAsmList,left.location,left.resultdef,left.resultdef,true);
                  current_asmdata.getjumplabel(lsmall);
                  current_asmdata.getjumplabel(ldone);
                  cg.a_cmp_const_reg_label(current_asmdata.CurrAsmList,OS_S64,OC_GTE,0,left.location.register,lsmall);
                  { the instruction converts a signed value, so convert half of the
                    value and double the result. Bit 0 is kept in the half, so that
                    the conversion rounds like one of the whole value }
                  halfreg:=cg.getintregister(current_asmdata.CurrAsmList,OS_64);
                  bit0reg:=cg.getintregister(current_asmdata.CurrAsmList,OS_64);
                  cg.a_op_const_reg_reg(current_asmdata.CurrAsmList,OP_SHR,OS_64,1,left.location.register,halfreg);
                  cg.a_op_const_reg_reg(current_asmdata.CurrAsmList,OP_AND,OS_64,1,left.location.register,bit0reg);
                  cg.a_op_reg_reg(current_asmdata.CurrAsmList,OP_OR,OS_64,bit0reg,halfreg);
                  current_asmdata.CurrAsmList.concat(taicpu.op_reg_reg(op,S_Q,halfreg,location.register));
                  current_asmdata.CurrAsmList.concat(taicpu.op_reg_reg(addop,S_NO,location.register,location.register));
                  cg.a_jmp_always(current_asmdata.CurrAsmList,ldone);
                  cg.a_label(current_asmdata.CurrAsmList,lsmall);
                  current_asmdata.CurrAsmList.concat(taicpu.op_reg_reg(op,S_Q,left.location.register,location.register));
                  cg.a_label(current_asmdata.CurrAsmList,ldone);
                end
              else
                inherited second_int_to_real;
            end;
          end
        else
          inherited second_int_to_real;
      end;


begin
   ctypeconvnode:=tx8664typeconvnode;
end.
