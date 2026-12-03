{
    Copyright (c) 1998-2012 by Florian Klaempfl and others

    Generate i386 assembler for constants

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
unit nx86con;

{$i fpcdefs.inc}

interface

    uses
       node,ncon,ncgcon,symdef;

    type
       tx86realconstnode = class(tcgrealconstnode)
          function pass_1 : tnode;override;
          procedure pass_generate_code;override;
       end;

    { If n is an 80 bit x87 constant which can be stored as single or double
      without loss and which isn't loaded by an instruction like fld1, the
      smallest such type is returned, else nil. fld m80 is microcoded on
      current CPUs and needs a 10 byte constant, fld m32/m64 are not }
    function x87_narrowed_realconst_def(n: trealconstnode): tfloatdef;

implementation

    uses
      systems,globals,globtype,constexp,cpuinfo,
      symconst,
      defutil,
      cpubase,
      aasmdata,
      cga,cgx86,cgobj,cgbase,cgutils;

{*****************************************************************************
                           TX86REALCONSTNODE
*****************************************************************************}

    function x87_narrowed_realconst_def(n: trealconstnode): tfloatdef;
      var
        v, absv: bestreal;
      begin
        result:=nil;
        if (n.resultdef.typ<>floatdef) or
           not(tfloatdef(n.resultdef).floattype in [s80real,sc80real]) or
           use_vectorfpu(n.resultdef) then
          exit;
        v:=n.value_real;
        if not is_number_float(v) or
           { loaded by fld1/fldz }
           (v=1.0) or (v=-1.0) or (v=0.0) or
           ((v=2.0) and (cs_create_pic in current_settings.moduleswitches)) then
          exit;
        absv:=abs(v);
        { check the range first, so that the conversions can't overflow or
          underflow; denormals are not needed }
        if (absv>=1.1754943508222875e-38) and (absv<=3.4028234663852886e38) and
           (ts32real(v)=v) then
          result:=tfloatdef(s32floattype)
        else if (absv>=2.2250738585072014e-308) and (absv<=1.7976931348623157e308) and
           (ts64real(v)=v) then
          result:=tfloatdef(s64floattype);
      end;


    function tx86realconstnode.pass_1 : tnode;
      begin
         result:=nil;
         if is_number_float(value_real) and not(use_vectorfpu(resultdef)) and ((value_real=1.0) or (value_real=-1.0) or ((value_real=0.0) and (get_real_sign(value_real)=1)) or
           ((value_real=2.0) and (cs_create_pic in current_settings.moduleswitches))) then
           expectloc:=LOC_FPUREGISTER
         else if assigned(x87_narrowed_realconst_def(self)) then
           expectloc:=LOC_FPUREGISTER
         else if (value_real=0.0) and (get_real_sign(value_real)=1) and use_vectorfpu(resultdef) then
           expectloc:=LOC_MMREGISTER
         else
           expectloc:=LOC_CREFERENCE;
      end;


    procedure tx86realconstnode.pass_generate_code;
      var
         narrowdef : tfloatdef;
         href : treference;
      begin
         narrowdef:=x87_narrowed_realconst_def(self);
         if assigned(narrowdef) then
           begin
             { load the constant from a single/double value }
             reference_reset_symbol(href,getrealconstlabel(narrowdef),0,const_align(narrowdef.alignment),[]);
             location_reset(location,LOC_FPUREGISTER,def_cgsize(resultdef));
             location.register:=NR_ST;
             cg.a_loadfpu_ref_reg(current_asmdata.CurrAsmList,def_cgsize(narrowdef),location.size,href,location.register);
           end
         else if is_number_float(value_real) then
           begin
             if (value_real=1.0) and not(use_vectorfpu(resultdef)) then
               begin
                  emit_none(A_FLD1,S_NO);
                  location_reset(location,LOC_FPUREGISTER,def_cgsize(resultdef));
                  location.register:=NR_ST;
                  tcgx86(cg).inc_fpu_stack;
               end
             else if (value_real=2.0) and (cs_create_pic in current_settings.moduleswitches) and not(use_vectorfpu(resultdef)) then
               begin
                  emit_none(A_FLD1,S_NO);
                  emit_reg_reg(A_FADD,S_NO,NR_ST,NR_ST);
                  location_reset(location,LOC_FPUREGISTER,def_cgsize(resultdef));
                  location.register:=NR_ST;
                  tcgx86(cg).inc_fpu_stack;
               end
             else if (value_real=-1.0) and not(use_vectorfpu(resultdef)) then
               begin
                  emit_none(A_FLD1,S_NO);
                  emit_none(A_FCHS,S_NO);
                  location_reset(location,LOC_FPUREGISTER,def_cgsize(resultdef));
                  location.register:=NR_ST;
                  tcgx86(cg).inc_fpu_stack;
               end
             else if (value_real=0.0) and (get_real_sign(value_real)=1) then
               begin
                 if use_vectorfpu(resultdef) then
                   begin
                     location_reset(location,LOC_MMREGISTER,def_cgsize(resultdef));
                     location.register:=cg.getmmregister(current_asmdata.CurrAsmList,def_cgsize(resultdef));
                     if UseAVX then
                       begin
                         if is_single(resultdef) then
                           emit_reg_reg_reg(A_VXORPS,S_NO,location.register,location.register,location.register)
                         else
                           emit_reg_reg_reg(A_VXORPD,S_NO,location.register,location.register,location.register);
                       end
                     else
                       begin
                         if is_single(resultdef) then
                           emit_reg_reg(A_XORPS,S_NO,location.register,location.register)
                         else
                           emit_reg_reg(A_XORPD,S_NO,location.register,location.register);
                       end
                   end
                 else
                   begin
                      emit_none(A_FLDZ,S_NO);
                      if (get_real_sign(value_real) < 0) then
                        emit_none(A_FCHS,S_NO);
                      location_reset(location,LOC_FPUREGISTER,def_cgsize(resultdef));
                      location.register:=NR_ST;
                      tcgx86(cg).inc_fpu_stack;
                   end;
               end
            else
              inherited pass_generate_code;
           end
         else
           inherited pass_generate_code;
      end;


begin
   crealconstnode:=tx86realconstnode;
end.
