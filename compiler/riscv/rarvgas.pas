{
    Copyright (c) 2019 by Jeppe Johansen

    Does the parsing for the RISC-V GNU AS styled inline assembler.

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
unit rarvgas;

{$I fpcdefs.inc}

  interface

    uses
      raatt,rarv,
      cpubase;

    type
      trvgasreader = class(tattreader)
        actmemoryordering: TMemoryOrdering;
        function is_register(const s: string): boolean; override;
        function is_asmopcode(const s: string):boolean;override;
        procedure handleopcode;override;
        procedure MaybeAddConstant(oper : trvoperand; betweenbracket : boolean);
        procedure BuildReference(oper : trvoperand);
        procedure BuildOperand(oper : trvoperand);
        procedure BuildVType(oper : trvoperand);
        procedure BuildReal(oper : trvoperand);
        function BuildNamedOperand(oper : trvoperand; nr : longint) : boolean;
        procedure BuildOpCode(instr : trvinstruction);
        procedure ReadAt(oper : trvoperand);
        procedure ReadSym(oper : trvoperand);
        function is_targetdirective(const s: string): boolean; override;
        procedure HandleTargetDirective; override;
      end;

  implementation

    uses
      { helpers }
      cutils,
      { global }
      globtype,globals,verbose,
      systems,
      { aasm }
      aasmbase,aasmtai,aasmdata,aasmcpu,
      { symtable }
      symconst,symbase,symtype,symsym,symdef,
      { parser }
      procinfo,
      rabase,rautils,
      cgbase,cgobj,cgrv
      ;

    function trvgasreader.is_targetdirective(const s: string): boolean;
      begin
        case s of
          '.option':
            result:=true
          else
            Result:=inherited is_targetdirective(s);
        end;
      end;


    procedure trvgasreader.HandleTargetDirective;
      var
        id: string;
      begin
        case actasmpattern of
          '.option':
            begin
              consume(AS_TARGET_DIRECTIVE);
              id:=actasmpattern;
              Consume(AS_ID);
              curList.concat(tai_directive.create(asd_option, lower(id)));
            end
          else
            inherited HandleTargetDirective;
        end;
      end;


    procedure trvgasreader.ReadSym(oper : trvoperand);
      var
         tempstr, mangledname : string;
         typesize,l,k : TCGInt;
      begin
        tempstr:=actasmpattern;
        Consume(AS_ID);
        { typecasting? }
        if (actasmtoken=AS_LPAREN) and
           SearchType(tempstr,typesize) then
         begin
           oper.hastype:=true;
           Consume(AS_LPAREN);
           BuildOperand(oper);
           Consume(AS_RPAREN);
           if oper.opr.typ in [OPR_REFERENCE,OPR_LOCAL] then
             oper.SetSize(typesize,true);
         end
        else
         if not oper.SetupVar(tempstr,false) then
          Message1(sym_e_unknown_id,tempstr);
        { record.field ? }
        if actasmtoken=AS_DOT then
         begin
           BuildRecordOffsetSize(tempstr,l,k,mangledname,false);
           if (mangledname<>'') then
             Message(asmr_e_invalid_reference_syntax);
           inc(oper.opr.ref.offset,l);
         end;
      end;


    procedure trvgasreader.ReadAt(oper : trvoperand);
      begin
        { check for ...@ }
        if actasmtoken=AS_AT then
          begin
            if (oper.opr.ref.symbol=nil) and
               (oper.opr.ref.offset = 0) then
              Message(asmr_e_invalid_reference_syntax);
            Consume(AS_AT);
            if actasmtoken=AS_ID then
              begin
                {if upper(actasmpattern)='L' then
                  oper.opr.ref.refaddr:=addr_low
                else if upper(actasmpattern)='HI' then
                  oper.opr.ref.refaddr:=addr_high
                else if upper(actasmpattern)='HA' then
                  oper.opr.ref.refaddr:=addr_higha
                else}
                  Message(asmr_e_invalid_reference_syntax);
                Consume(AS_ID);
              end
            else
              Message(asmr_e_invalid_reference_syntax);
          end;
      end;


    { adds e.g. the +4 of Symbol+4 to an operand }
    procedure trvgasreader.MaybeAddConstant(oper : trvoperand; betweenbracket : boolean);
      var
        l : TCGInt;
      begin
        if not(actasmtoken in [AS_PLUS,AS_MINUS]) then
          exit;
        l:=BuildConstExpression(true,betweenbracket);
        case oper.opr.typ of
          OPR_CONSTANT :
            inc(oper.opr.val,l);
          OPR_LOCAL :
            inc(oper.opr.localsymofs,l);
          OPR_REFERENCE :
            inc(oper.opr.ref.offset,l);
          OPR_SYMBOL :
            inc(oper.opr.symofs,l);
          OPR_NONE :
            { an unknown identifier }
            ;
          else
            internalerror(2003092016);
        end;
      end;


    procedure trvgasreader.BuildReference(oper: trvoperand);

      procedure Consume_RParen;
        begin
          if actasmtoken <> AS_RPAREN then
           Begin
             Message(asmr_e_invalid_reference_syntax);
             RecoverConsume(true);
           end
          else
           begin
             Consume(AS_RPAREN);
             if not (actasmtoken in [AS_COMMA,AS_SEPARATOR,AS_END]) then
              Begin
                Message(asmr_e_invalid_reference_syntax);
                RecoverConsume(true);
              end;
           end;
        end;

      begin
        Consume(AS_LPAREN);
        Case actasmtoken of
          AS_INTNUM,
          AS_MINUS,
          AS_PLUS:
            Begin
              { offset(offset) is invalid }
              If oper.opr.Ref.Offset <> 0 Then
               Begin
                 Message(asmr_e_invalid_reference_syntax);
                 RecoverConsume(true);
               End
              Else
               Begin
                 oper.opr.Ref.Offset:=BuildConstExpression(false,true);
                 Consume(AS_RPAREN);
                 if actasmtoken=AS_AT then
                   ReadAt(oper);
               end;
              exit;
            End;
          AS_REGISTER: { (reg ...  }
            Begin
              if ((oper.opr.typ=OPR_REFERENCE) and (oper.opr.ref.base<>NR_NO)) or
                 ((oper.opr.typ=OPR_LOCAL) and (oper.opr.localsym.localloc.loc<>LOC_REGISTER)) then
                message(asmr_e_cannot_index_relative_var);
              oper.opr.ref.base:=actasmregister;
              Consume(AS_REGISTER);
              Consume_RParen;
            end; {end case }
          AS_ID:
            Begin
              ReadSym(oper);
              MaybeAddConstant(oper,true);
              Consume(AS_RPAREN);
              if actasmtoken=AS_AT then
                ReadAt(oper);
            End;
        else
          Begin
            Message(asmr_e_invalid_reference_syntax);
            RecoverConsume(false);
          end;
        end;
      end;


    procedure trvgasreader.BuildOperand(oper: trvoperand);
      var
        expr : string;
        typesize,l : TCGInt;
        entered_paren: Boolean;


        procedure AddLabelOperand(hl:tasmlabel);
          begin
            if not(actasmtoken in [AS_PLUS,AS_MINUS,AS_LPAREN]) and
               is_calljmp(actopcode) then
             begin
               oper.opr.typ:=OPR_SYMBOL;
               oper.opr.symbol:=hl;
             end
            else
             begin
               oper.InitRef;
               oper.opr.ref.symbol:=hl;
               if actasmtoken in [AS_PLUS,AS_MINUS] then
                 oper.opr.ref.offset:=BuildConstExpression(true,entered_paren);
             end;
          end;


        { reads the base register of e.g. 4(a0) or %lo(symbol)(a0), which ends the operand }
        procedure BuildBase;
          begin
            oper.InitRef;
            Consume(AS_LPAREN);
            if actasmtoken=AS_REGISTER then
              begin
                oper.opr.ref.base:=actasmregister;
                Consume(AS_REGISTER);
                if actasmtoken=AS_RPAREN then
                  begin
                    Consume(AS_RPAREN);
                    if actasmtoken in [AS_COMMA,AS_SEPARATOR,AS_END] then
                      exit;
                  end;
              end;
            Message(asmr_e_invalid_reference_syntax);
            RecoverConsume(false);
          end;


        { reads a constant, or a memory reference that begins with its offset }
        procedure BuildNumber;
          var
            value: tcgint;
            hs: string;
            hssymtyp: TAsmSymType;
          begin
            BuildConstSymbolExpression(true,entered_paren,true,value,hs,hssymtyp);
            if hs<>'' then
              begin
                oper.opr.typ:=OPR_SYMBOL;
                oper.opr.symofs:=value;
                oper.opr.symbol:=current_asmdata.RefAsmSymbol(hs,hssymtyp);
              end
            else
              begin
                oper.opr.typ:=OPR_CONSTANT;
                oper.opr.val:=aint(value);
                if actasmtoken=AS_LPAREN then
                  BuildBase;
              end;
          end;


        procedure MaybeRecordOffset;
          var
            mangledname: string;
            hasdot  : boolean;
            l,
            toffset,
            tsize   : TCGInt;
          begin
            if not(actasmtoken in [AS_DOT,AS_PLUS,AS_MINUS]) then
             exit;
            l:=0;
            hasdot:=(actasmtoken=AS_DOT);
            if hasdot then
              begin
                if expr<>'' then
                  begin
                    BuildRecordOffsetSize(expr,toffset,tsize,mangledname,false);
                    if (oper.opr.typ<>OPR_CONSTANT) and
                       (mangledname<>'') then
                      Message(asmr_e_wrong_sym_type);
                    inc(l,toffset);
                    oper.SetSize(tsize,true);
                  end;
              end;
            if actasmtoken in [AS_PLUS,AS_MINUS] then
              inc(l,BuildConstExpression(true,entered_paren));
            case oper.opr.typ of
              OPR_LOCAL :
                begin
                  { don't allow direct access to fields of parameters, because that
                    will generate buggy code. Allow it only for explicit typecasting }
                  if hasdot and
                     (not oper.hastype) and
                     (tabstractvarsym(oper.opr.localsym).owner.symtabletype=parasymtable) and
                     (current_procinfo.procdef.proccalloption<>pocall_register) then
                    Message(asmr_e_cannot_access_field_directly_for_parameters);
                  inc(oper.opr.localsymofs,l)
                end;
              OPR_CONSTANT :
                if (mangledname<>'') then
                  begin
                    if (oper.opr.val<>0) then
                      Message(asmr_e_wrong_sym_type);
                    oper.opr.typ:=OPR_SYMBOL;
                    oper.opr.symbol:=current_asmdata.DefineAsmSymbol(mangledname,AB_EXTERNAL,AT_FUNCTION,voidcodepointertype);
                  end
                else
                  inc(oper.opr.val,l);
              OPR_REFERENCE :
                inc(oper.opr.ref.offset,l);
              OPR_SYMBOL:
                Message(asmr_e_invalid_symbol_ref);
              OPR_NONE:
                { an unknown identifier }
                ;
              else
                internalerror(200309221);
            end;
          end;


        function MaybeBuildReference:boolean;
          { Try to create a reference, if not a reference is found then false
            is returned }
          begin
            MaybeBuildReference:=true;
            case actasmtoken of
              AS_INTNUM,
              AS_MINUS,
              AS_PLUS:
                Begin
                  oper.opr.ref.offset:=BuildConstExpression(True,False);
                  if actasmtoken<>AS_LPAREN then
                    Message(asmr_e_invalid_reference_syntax)
                  else
                    BuildReference(oper);
                end;
              AS_LPAREN:
                BuildReference(oper);
              AS_ID: { only a variable is allowed ... }
                Begin
                  ReadSym(oper);
                  case actasmtoken of
                    AS_END,
                    AS_SEPARATOR,
                    AS_COMMA: ;
                    AS_LPAREN:
                      BuildReference(oper);
                  else
                    Begin
                      Message(asmr_e_invalid_reference_syntax);
                      Consume(actasmtoken);
                    end;
                  end; {end case }
                end;
              else
               MaybeBuildReference:=false;
            end; { end case }
          end;


        function is_fenceflag(hs : string): boolean;
          var
            i: longint;
            flags: TFenceFlags;
          begin
            is_fenceflag := false;

            flags:=[];
            hs:=lower(hs);

            if (actopcode in [A_FENCE]) and (length(hs) >= 1) then
              begin
                for i:=1 to length(hs) do
                  begin
                    case hs[i] of
                      'i':
                        Include(flags,ffi);
                      'o':
                        Include(flags,ffo);
                      'r':
                        Include(flags,ffr);
                      'w':
                        Include(flags,ffw);
                    else
                      exit;
                    end;
                  end;
                oper.opr.typ := OPR_FENCEFLAGS;
                oper.opr.fenceflags := flags;
                exit(true);
              end;
          end;


      var
        tempreg : tregister;
        hl : tasmlabel;
        refaddr: trefaddr;
      Begin
        expr:='';
        entered_paren:=false;

        refaddr:=addr_full;
        if actasmtoken=AS_MOD then
          begin
            consume(AS_MOD);

            if actasmtoken<>AS_ID then
              begin
                Message(asmr_e_invalid_reference_syntax);
                RecoverConsume(false);
                exit;
              end
            else
              begin
                if lower(actasmpattern)='pcrel_hi' then
                  refaddr:=addr_pcrel_hi20
                else if lower(actasmpattern)='pcrel_lo' then
                  refaddr:=addr_pcrel_lo12
                else if lower(actasmpattern)='hi' then
                  refaddr:=addr_hi20
                else if lower(actasmpattern)='lo' then
                  refaddr:=addr_lo12
                else if lower(actasmpattern)='got_pcrel_hi' then
                  refaddr:=addr_got_pcrel_hi
                else
                  begin
                    Message(asmr_e_invalid_reference_syntax);
                    RecoverConsume(false);
                    exit;
                  end;

                consume(AS_ID);
                consume(AS_LPAREN);
                entered_paren:=true;
              end;
          end;

        case actasmtoken of
          AS_LPAREN: { Memory reference or constant expression }
            Begin
              oper.InitRef;
              BuildReference(oper);
              { an offset or a constant can stand in parentheses }
              if actasmtoken=AS_LPAREN then
                BuildBase
              else if (oper.opr.typ=OPR_REFERENCE) and
                 (oper.opr.ref.refaddr=addr_no) and
                 (oper.opr.ref.base=NR_NO) and
                 not assigned(oper.opr.ref.symbol) then
                begin
                  l:=oper.opr.ref.offset;
                  oper.opr.typ:=OPR_CONSTANT;
                  oper.opr.val:=l;
                end;
            end;

          AS_INTNUM,
          AS_MINUS,
          AS_PLUS,
          AS_STRING,
          AS_TYPE,
          AS_SIZEOF,
          AS_VMTOFFSET:
            BuildNumber;

          AS_DOT,
          AS_ID: { A constant expression, or a Variable ref.  }
            Begin
              if is_fenceflag(actasmpattern) then
                begin
                  consume(AS_ID);
                end
              else
              { Local Label ? }
              if is_locallabel(actasmpattern) then
               begin
                 CreateLocalLabel(actasmpattern,hl,false);
                 Consume(AS_ID);
                 AddLabelOperand(hl);
               end
              else
               { Check for label }
               if SearchLabel(actasmpattern,hl,false) then
                begin
                  Consume(AS_ID);
                  AddLabelOperand(hl);
                end
              else
               { probably a variable or normal expression }
               { or a procedure (such as in CALL ID)      }
               Begin
                 { is it a constant ? }
                 if SearchIConstant(actasmpattern,l) then
                  Begin
                    if not (oper.opr.typ in [OPR_NONE,OPR_CONSTANT]) then
                     Message(asmr_e_invalid_operand_type);
                    BuildNumber;
                  end
                 else
                  begin
                    expr:=actasmpattern;
                    Consume(AS_ID);
                    { typecasting? }
                    if (actasmtoken=AS_LPAREN) and
                       SearchType(expr,typesize) then
                     begin
                       oper.hastype:=true;
                       Consume(AS_LPAREN);
                       BuildOperand(oper);
                       Consume(AS_RPAREN);
                       if oper.opr.typ in [OPR_REFERENCE,OPR_LOCAL] then
                         oper.SetSize(typesize,true);
                     end
                    else
                     begin
                       if oper.SetupVar(expr,false) then
                         ReadAt(oper)
                       else
                        Begin
                          { look for special symbols ... }
                          if expr= '__HIGH' then
                            begin
                              consume(AS_LPAREN);
                              if not oper.setupvar('high'+actasmpattern,false) then
                                Message1(sym_e_unknown_id,'high'+actasmpattern);
                              consume(AS_ID);
                              consume(AS_RPAREN);
                            end
                          else
                           if expr = '__RESULT' then
                            oper.SetUpResult
                          else
                           if expr = '__SELF' then
                            oper.SetupSelf
                          else
                           if expr = '__OLDEBP' then
                            oper.SetupOldEBP
                          else
                            Message1(sym_e_unknown_id,expr);
                        end;
                     end;
                  end;
                  if actasmtoken=AS_DOT then
                    MaybeRecordOffset;
                  MaybeAddConstant(oper,entered_paren);
               end;
              { Do we have a indexing reference, then parse it also }
              if actasmtoken=AS_LPAREN then
                BuildBase;
            end;
          AS_REGISTER: { Register, a variable reference or a constant reference  }
            Begin
              { save the type of register used. }
              tempreg:=actasmregister;
              Consume(AS_REGISTER);
              { the mask of a vector instruction }
              if (tempreg=NR_V0) and (actasmtoken=AS_ID) and (lower(actasmpattern)='.t') then
                begin
                  tempreg:=NR_V0T;
                  Consume(AS_ID);
                end;
              if (actasmtoken in [AS_END,AS_SEPARATOR,AS_COMMA]) then
                  begin
                    if not (oper.opr.typ in [OPR_NONE,OPR_REGISTER]) then
                      Message(asmr_e_invalid_operand_type);
                    oper.opr.typ:=OPR_REGISTER;
                    oper.opr.reg:=tempreg;
                  end
              else
                Message(asmr_e_syn_operand);
            end;
          AS_END,
          AS_SEPARATOR,
          AS_COMMA: ;
        else
          Begin
            Message(asmr_e_syn_operand);
            Consume(actasmtoken);
          end;
        end; { end case }

        if refaddr<>addr_full then
          begin
            if oper.opr.typ<>OPR_REFERENCE then
              oper.InitRef;

            oper.opr.ref.refaddr:=refaddr;
            Consume(AS_RPAREN);
            if actasmtoken=AS_LPAREN then
              BuildBase;
          end
        else if (oper.opr.typ=OPR_REFERENCE) and
           (oper.opr.ref.refaddr in [addr_no,addr_full]) and
           assigned(oper.opr.ref.symbol) then
          begin
            { no instruction adds a register to an address of its own }
            if oper.opr.ref.base<>NR_NO then
              Message(asmr_e_invalid_reference_syntax);
            oper.opr.ref.refaddr:=addr_full;
          end;
      end;


{*****************************************************************************
                                trvgasreader
*****************************************************************************}

    { Which part of a vtype s names, and its bits there: 0 the element width,
      1 the register group size, 2 the tail policy, 3 the mask policy; -1 if
      it names none. }
    function vtype_field(const s: string; out bits: longint): longint;
      const
        names: array[0..14] of string[3] = ('E8','E16','E32','E64',
          'M1','M2','M4','M8','MF8','MF4','MF2','TU','TA','MU','MA');
        fields: array[0..14] of shortint = (0,0,0,0,1,1,1,1,1,1,1,2,2,3,3);
        values: array[0..14] of byte = ($00,$08,$10,$18,0,1,2,3,5,6,7,0,$40,0,$80);
      var
        i: longint;
      begin
        result:=-1;
        bits:=0;
        for i:=low(names) to high(names) do
          if s=names[i] then
            begin
              bits:=values[i];
              exit(fields[i]);
            end;
      end;


    { reads the vtype of vsetvli and vsetivli, e.g. e32,m1,ta,ma, as one constant;
      as in GNU as the parts after the element width can be left out }
    procedure trvgasreader.BuildVType(oper: trvoperand);
      var
        last, field, bits: longint;
      begin
        oper.opr.typ:=OPR_CONSTANT;
        oper.opr.val:=0;
        last:=-1;
        repeat
          field:=-1;
          bits:=0;
          if actasmtoken=AS_ID then
            field:=vtype_field(actasmpattern,bits);
          if field<=last then
            begin
              Message(asmr_e_syn_operand);
              RecoverConsume(true);
              exit;
            end;
          oper.opr.val:=oper.opr.val or bits;
          last:=field;
          Consume(AS_ID);
          if actasmtoken in [AS_SEPARATOR,AS_END] then
            exit;
          Consume(AS_COMMA);
        until false;
      end;


    { reads the value of fli if it is a number; an expression cannot hold a real one }
    procedure trvgasreader.BuildReal(oper : trvoperand);
      var
        negative: boolean;
        code: integer;
      begin
        negative:=actasmtoken=AS_MINUS;
        if negative then
          Consume(AS_MINUS);
        if not(actasmtoken in [AS_REALNUM,AS_INTNUM]) then
          begin
            Message(asmr_e_syn_operand);
            RecoverConsume(true);
            exit;
          end;
        oper.opr.typ:=OPR_FLOATCONSTANT;
        oper.opr.special_value:=ARSV_None;
        val(actasmpattern,oper.opr.floatval,code);
        if code<>0 then
          Message1(asmr_e_invalid_float_const,actasmpattern);
        if negative then
          oper.opr.floatval:=-oper.opr.floatval;
        Consume(actasmtoken);
      end;


    { Reads operand nr if it is a name that only this operand of the instruction
      can be: a control and status register, a rounding mode or a value of fli.
      Returns false if it is none. }
    function trvgasreader.BuildNamedOperand(oper : trvoperand; nr : longint) : boolean;
      var
        name : string;

        { Which names there are is known to the assembler. A constant of the
          program, or the offset of a field, is the number of the register;
          other symbols, such as SysUtils.Time, cannot be meant. }
        procedure BuildCSR;
          var
            srsym : tsym;
            srsymtable : TSymtable;
          begin
            asmsearchsym(actasmpattern,srsym,srsymtable);
            result:=(length(name)<=high(TCSRName)) and
              not(assigned(srsym) and
                  (srsym.typ in [constsym,enumsym,typesym]));
            if result then
              begin
                oper.opr.typ:=OPR_CSR;
                oper.opr.csr:=name;
              end;
          end;

        procedure BuildRoundingMode;
          var
            rm : TRoundingMode;
          begin
            for rm:=RM_RNE to high(TRoundingMode) do
              if name=roundingmode2str[rm] then
                begin
                  oper.opr.typ:=OPR_ROUNDINGMODE;
                  oper.opr.roundingmode:=rm;
                  result:=true;
                end;
          end;

        procedure BuildSpecialValue(const s : string; value : TAsmRealSpecialValue);
          var
            l : tcgint;
          begin
            if (name=s) and
               not SearchIConstant(actasmpattern,l) then
              begin
                oper.opr.typ:=OPR_FLOATCONSTANT;
                oper.opr.special_value:=value;
                result:=true;
              end;
          end;

      begin
        result:=false;
        if actasmtoken<>AS_ID then
          exit;
        name:=lower(actasmpattern);
        case actopcode of
          A_CSRW,A_CSRS,A_CSRC,A_CSRWI,A_CSRSI,A_CSRCI:
            if nr=1 then
              BuildCSR;
          A_CSRRW,A_CSRRS,A_CSRRC,A_CSRRWI,A_CSRRSI,A_CSRRCI,A_CSRR:
            if nr=2 then
              BuildCSR;
          A_FLI_S,A_FLI_D,A_FLI_Q,A_FLI_H:
            if nr=2 then
              begin
                BuildSpecialValue('min',ARSV_Min);
                BuildSpecialValue('inf',ARSV_Inf);
                BuildSpecialValue('nan',ARSV_Nan);
              end;
          A_FSQRT_S,A_FCVT_W_S,A_FCVT_WU_S,A_FCVT_S_W,A_FCVT_S_WU,
          A_FSQRT_D,A_FCVT_D_S,A_FCVT_S_D,
          A_FCVT_W_D,A_FCVT_WU_D,A_FCVT_D_W,A_FCVT_D_WU,
{$ifdef RISCV64}
          A_FCVT_L_S,A_FCVT_LU_S,A_FCVT_S_L,A_FCVT_S_LU,
          A_FCVT_L_D,A_FCVT_LU_D,A_FCVT_D_L,A_FCVT_D_LU,
          A_FCVT_L_H,A_FCVT_LU_H,A_FCVT_H_L,A_FCVT_H_LU,A_FCVT_L_Q,A_FCVT_LU_Q,A_FCVT_Q_L,
          A_FCVT_Q_LU,
{$endif RISCV64}
          A_FROUND_S,A_FROUNDNX_S,A_FROUND_D,A_FROUNDNX_D,
          A_FROUND_H,A_FROUNDNX_H,A_FROUND_Q,A_FROUNDNX_Q,
          A_FCVTMOD_W_D,
          A_FSQRT_H,A_FCVT_W_H,A_FCVT_WU_H,A_FCVT_H_W,A_FCVT_H_WU,A_FCVT_S_H,A_FCVT_H_S,A_FCVT_D_H,
          A_FCVT_H_D,A_FCVT_BF16_S,A_FSQRT_Q,A_FCVT_S_Q,A_FCVT_Q_S,A_FCVT_D_Q,A_FCVT_Q_D,A_FCVT_W_Q,
          A_FCVT_WU_Q,A_FCVT_Q_W,A_FCVT_Q_WU,A_FCVT_Q_H,A_FCVT_H_Q:
            if nr=3 then
              BuildRoundingMode;
          A_FADD_S,A_FSUB_S,A_FMUL_S,A_FDIV_S,
          A_FADD_D,A_FSUB_D,A_FMUL_D,A_FDIV_D,
          A_FADD_H,A_FSUB_H,A_FMUL_H,A_FDIV_H,A_FADD_Q,A_FSUB_Q,A_FMUL_Q,A_FDIV_Q:
            if nr=4 then
              BuildRoundingMode;
          A_FMADD_S,A_FMSUB_S,A_FNMSUB_S,A_FNMADD_S,
          A_FMADD_D,A_FMSUB_D,A_FNMSUB_D,A_FNMADD_D,
          A_FMADD_H,A_FMSUB_H,A_FNMSUB_H,A_FNMADD_H,A_FMADD_Q,A_FMSUB_Q,A_FNMSUB_Q,A_FNMADD_Q:
            if nr=5 then
              BuildRoundingMode;
          else
            ;
        end;
        if result then
          Consume(AS_ID);
      end;


    procedure trvgasreader.BuildOpCode(instr : trvinstruction);
      var
        operandnum, l : longint;
        operand_expected : boolean;
      Begin
        { opcode }
        if (actasmtoken<>AS_OPCODE) then
         Begin
           Message(asmr_e_invalid_or_missing_opcode);
           RecoverConsume(true);
           exit;
         end;
        { Fill the instr object with the current state }
        with instr do
          begin
            Opcode:=ActOpcode;
            condition:=ActCondition;
            ordering:=actmemoryordering;
          end;

        { We are reading operands, so opcode will be an AS_ID }
        operandnum:=1;
        Consume(AS_OPCODE);
        { Zero operand opcode ?  }
        if actasmtoken in [AS_SEPARATOR,AS_END] then
         begin
           operandnum:=0;
           exit;
         end;
        { Read the operands }
        operand_expected:=true;
        repeat
          { a comma stands between two operands and nowhere else }
          if (actasmtoken in [AS_COMMA,AS_SEPARATOR,AS_END])=operand_expected then
            begin
              Message(asmr_e_syn_operand);
              RecoverConsume(false);
              break;
            end;
          operand_expected:=actasmtoken=AS_COMMA;
          if (operandnum<=max_operands) and
             BuildNamedOperand(instr.Operands[operandnum] as trvoperand,operandnum) then
            continue;
          case actasmtoken of
            AS_COMMA: { Operand delimiter }
              Begin
                if operandnum>Max_Operands then
                  Message(asmr_e_too_many_operands)
                else
                  begin
                    { condition operands doesn't set the operand but write to the
                      condition field of the instruction
                    }
                    if instr.Operands[operandnum].opr.typ<>OPR_NONE then
                      Inc(operandnum);
                  end;
                Consume(AS_COMMA);
              end;
            AS_SEPARATOR,
            AS_END : { End of asm operands for this opcode  }
              begin
                break;
              end;
          else
            if ((instr.opcode=A_VSETVLI) or (instr.opcode=A_VSETIVLI)) and
               (operandnum=3) and (actasmtoken=AS_ID) and
               (vtype_field(actasmpattern,l)=0) then
              BuildVType(instr.Operands[operandnum] as trvoperand)
            else if ((instr.opcode=A_FLI_S) or (instr.opcode=A_FLI_D) or
                 (instr.opcode=A_FLI_H) or (instr.opcode=A_FLI_Q)) and
               (operandnum=2) and (actasmtoken in [AS_REALNUM,AS_MINUS]) then
              BuildReal(instr.Operands[operandnum] as trvoperand)
            else
              BuildOperand(instr.Operands[operandnum] as trvoperand);
          end; { end case }
        until false;
        if (operandnum=1) and (instr.Operands[operandnum].opr.typ=OPR_NONE) then
          dec(operandnum);
        instr.Ops:=operandnum;
      end;


    function trvgasreader.is_register(const s: string): boolean;
      var
        reg: TRegister;
        srsym: tsym;
        srsymtable: TSymtable;
      begin
        result:=inherited is_register(s);
        { reg found?
          possible aliases are always 2 to 4 chars
        }
        if not(result) then
          begin
            reg:=is_extra_reg(s);
            { a floating point register's name can be a name of the program, too }
            if (reg<>NR_NO) and
               (getregtype(reg)=R_FPUREGISTER) then
              begin
                asmsearchsym(s,srsym,srsymtable);
                if assigned(srsym) or
                   (prevasmtoken=AS_DOT) then
                  reg:=NR_NO;
              end;
            if reg<>NR_NO then
              begin
                actasmregister:=reg;
                result:=true;
                actasmtoken:=AS_REGISTER;
              end;
          end;
      end;


    function trvgasreader.is_asmopcode(const s: string):boolean;
      var
        cond  : tasmcond;
        hs, postfix : string;
        l: longint;
      Begin
        { making s a value parameter would break other assembler readers }
        hs:=s;
        is_asmopcode:=false;

        { clear op code }
        actopcode:=A_None;
        { clear condition }
        fillchar(actcondition,sizeof(actcondition),0);

        { check for direction hint }
        actopcode := tasmop(ptruint(iasmops.find(hs)));
        if actopcode <> A_NONE then
          begin
            actasmtoken:=AS_OPCODE;
            is_asmopcode:=true;
            exit;
          end;
        { not found, check branch instructions }
        if hs[1]='B' then
          begin
            { we can search here without an extra table which is sorted by string length
              because we take the whole remaining string without the leading B }
            actopcode := A_Bxx;
            for cond:=low(TAsmCond) to high(TAsmCond) do
              if copy(hs,2,length(s)-1)=uppercond2str[cond] then
                begin
                  actcondition:=cond;
                  actasmtoken:=AS_OPCODE;
                  is_asmopcode:=true;
                  exit;
                end;
          end;

        { check atomic instructions }
        if (pos('AMO',hs)=1) or
           (pos('SSAMO',hs)=1) or
           (pos('LR', hs)=1) or
           (pos('SC.', hs)=1) then
          begin
            l := length(hs)-1;
            while l>1 do
              begin
                actopcode := tasmop(ptruint(iasmops.find(copy(hs,1,l))));
                if actopcode <> A_None then
                  begin
                    postfix := copy(hs,l+1,length(hs)-l);

                    if postfix='.AQRL' then actmemoryordering:=[moAq,moRl]
                    else if postfix='.RL' then actmemoryordering:=[moRl]
                    else if postfix='.AQ' then actmemoryordering:=[moAq]
                    else
                      exit;

                    actasmtoken:=AS_OPCODE;
                    is_asmopcode:=true;
                    exit;
                  end;
                dec(l);
              end;
          end;
      end;


    procedure trvgasreader.handleopcode;
      var
        instr : trvinstruction;
      begin
        instr:=trvinstruction.Create(trvoperand);
        BuildOpcode(instr);
        instr.condition := actcondition;
        {
        instr.AddReferenceSizes;
        instr.SetInstructionOpsize;
        instr.CheckOperandSizes;
        }
        instr.ConcatInstruction(curlist);
        instr.Free;
        actmemoryordering:=[];
      end;


{*****************************************************************************
                                     Initialize
*****************************************************************************}

    const
      asmmode_rv64_standard_info : tasmmodeinfo =
              (
                id    : asmmode_standard;
                idtxt : 'STANDARD';
                casmreader : trvgasreader;
              );

      asmmode_rv32_standard_info : tasmmodeinfo =
              (
                id    : asmmode_standard;
                idtxt : 'STANDARD';
                casmreader : trvgasreader;
              );

initialization
{$ifdef RISCV32}
  RegisterAsmMode(asmmode_rv32_standard_info);
{$endif RISCV32}
{$ifdef RISCV64}
  RegisterAsmMode(asmmode_rv64_standard_info);
{$endif RISCV32}
end.

