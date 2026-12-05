
{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2000 by the Free Pascal development team

    This file contains some helper routines for int128 and uint128

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$Q- no overflow checking }
{$R- no range checking }

    type
{$ifdef ENDIAN_LITTLE}
       tuint128rec = packed record
         low : qword;
         high : qword;
       end;
{$endif ENDIAN_LITTLE}
{$ifdef ENDIAN_BIG}
       tuint128rec = packed record
         high : qword;
         low : qword;
       end;
{$endif ENDIAN_BIG}


{$ifdef  FPC_INCLUDE_SOFTWARE_SHIFT_INT128}

{$ifndef FPC_SYSTEM_HAS_SHL_UINT128}
    function fpc_shl_uint128(value : uint128;shift : ALUUInt) : uint128; [public,alias: 'FPC_SHL_UINT128']; compilerproc;
      begin
        shift:=shift and 127;
        if shift=0 then
          result:=value
        else if shift>63 then
          begin
            tuint128rec(result).low:=0;
            tuint128rec(result).high:=tuint128rec(value).low shl (shift-64);
          end
        else
          begin
            tuint128rec(result).low:=tuint128rec(value).low shl shift;
            tuint128rec(result).high:=(tuint128rec(value).high shl shift) or (tuint128rec(value).low shr (64-shift));
          end;
      end;
{$endif FPC_SYSTEM_HAS_SHL_UINT128}


{$ifndef FPC_SYSTEM_HAS_SHL_ASSIGN_UINT128}
    procedure fpc_shl_assign_uint128(var value : uint128;shift : ALUUInt); [public,alias: 'FPC_SHL_ASSIGN_UINT128']; compilerproc;
      begin
        shift:=shift and 127;
        if shift<>0 then
          begin
            if shift>63 then
              begin
                tuint128rec(value).high:=tuint128rec(value).low shl (shift-64);
                tuint128rec(value).low:=0;
              end
            else
              begin
                tuint128rec(value).high:=(tuint128rec(value).high shl shift) or (tuint128rec(value).low shr (64-shift));
                tuint128rec(value).low:=tuint128rec(value).low shl shift;
              end;
          end;
      end;
{$endif FPC_SYSTEM_HAS_SHL_ASSIGN_UINT128}


{$ifndef FPC_SYSTEM_HAS_SHR_UINT128}
   function fpc_shr_uint128(value : uint128;shift : ALUUInt) : uint128; [public,alias: 'FPC_SHR_UINT128']; compilerproc;
      begin
        shift:=shift and 127;
        if shift=0 then
          result:=value
        else if shift>63 then
          begin
            tuint128rec(result).high:=0;
            tuint128rec(result).low:=tuint128rec(value).high shr (shift-64);
          end
        else
          begin
            tuint128rec(result).high:=tuint128rec(value).high shr shift;
            tuint128rec(result).low:=(tuint128rec(value).low shr shift) or (tuint128rec(value).high shl (64-shift));
          end;
      end;
{$endif FPC_SYSTEM_HAS_SHR_UINT128}


{$ifndef FPC_SYSTEM_HAS_SHR_ASSIGN_UINT128}
   procedure fpc_shr_assign_uint128(var value : uint128;shift : ALUUInt); [public,alias: 'FPC_SHR_ASSIGN_UINT128']; compilerproc;
      begin
        shift:=shift and 127;
        if shift<>0 then
          begin
            if shift>63 then
              begin
                tuint128rec(value).low:=tuint128rec(value).high shr (shift-64);
                tuint128rec(value).high:=0;
              end
            else
              begin
                tuint128rec(value).low:=(tuint128rec(value).low shr shift) or (tuint128rec(value).high shl (64-shift));
                tuint128rec(value).high:=tuint128rec(value).high shr shift;
              end;
          end;
      end;
{$endif FPC_SYSTEM_HAS_SHR_ASSIGN_UINT128}


{$ifndef FPC_SYSTEM_HAS_SHL_INT128}
    function fpc_shl_int128(value : int128;shift : ALUUInt) : int128; [public,alias: 'FPC_SHL_INT128']; compilerproc;
      begin
        shift:=shift and 127;
        if shift=0 then
          result:=value
        else if shift>63 then
          begin
            tuint128rec(result).low:=0;
            tuint128rec(result).high:=tuint128rec(value).low shl (shift-64);
          end
        else
          begin
            tuint128rec(result).low:=tuint128rec(value).low shl shift;
            tuint128rec(result).high:=(tuint128rec(value).high shl shift) or (tuint128rec(value).low shr (64-shift));
          end;
      end;
{$endif FPC_SYSTEM_HAS_SHL_INT128}


{$ifndef FPC_SYSTEM_HAS_SHL_ASSIGN_INT128}
    procedure fpc_shl_assign_int128(var value : int128;shift : ALUUInt); [public,alias: 'FPC_SHL_ASSIGN_INT128']; compilerproc;
      begin
        shift:=shift and 127;
        if shift<>0 then
          begin
            if shift>63 then
              begin
                tuint128rec(value).high:=tuint128rec(value).low shl (shift-64);
                tuint128rec(value).low:=0;
              end
            else
              begin
                tuint128rec(value).high:=(tuint128rec(value).high shl shift) or (tuint128rec(value).low shr (64-shift));
                tuint128rec(value).low:=tuint128rec(value).low shl shift;
              end;
          end;
      end;
{$endif FPC_SYSTEM_HAS_SHL_ASSIGN_INT128}


{$ifndef FPC_SYSTEM_HAS_SHR_INT128}
    function fpc_shr_int128(value : int128;shift : ALUUInt) : int128; [public,alias: 'FPC_SHR_INT64']; compilerproc;
      begin
        shift:=shift and 127;
        if shift=0 then
          result:=value
        else if shift>63 then
          begin
            tuint128rec(result).high:=0;
            tuint128rec(result).low:=tuint128rec(value).high shr (shift-64);
          end
        else
          begin
            tuint128rec(result).high:=tuint128rec(value).high shr shift;
            tuint128rec(result).low:=(tuint128rec(value).low shr shift) or (tuint128rec(value).high shl (64-shift));
          end;
      end;
{$endif FPC_SYSTEM_HAS_SHR_INT128}


{$ifndef FPC_SYSTEM_HAS_SHR_ASSIGN_INT128}
    procedure fpc_shr_assign_int128(var value : int128;shift : ALUUInt); [public,alias: 'FPC_SHR_ASSIGN_INT128']; compilerproc;
      begin
        shift:=shift and 127;
        if shift<>0 then
          begin
            if shift>63 then
              begin
                tuint128rec(value).low:=tuint128rec(value).high shr (shift-64);
                tuint128rec(value).high:=0;
              end
            else
              begin
                tuint128rec(value).low:=(tuint128rec(value).low shr shift) or (tuint128rec(value).high shl (64-shift));
                tuint128rec(value).high:=tuint128rec(value).high shr shift;
              end;
          end;
      end;
{$endif FPC_SYSTEM_HAS_SHR_ASSIGN_INT128}


{$endif FPC_INCLUDE_SOFTWARE_SHIFT_INT128}


{$ifndef FPC_SYSTEM_HAS_DIV_UINT128}
    function fpc_div_uint128(n,z : uint128) : uint128;[public,alias: 'FPC_DIV_UINT128']; compilerproc;

      var
         shift,lzz,lzn : longint;

      begin
         { Use the usually faster 64-bit division if possible }
         if (hi(z) = 0) and (hi(n) = 0) then
           begin
             fpc_div_uint128 := Qword(z) div Qword(n);
             exit;
           end;
         fpc_div_uint128:=0;
         if n=0 then
           HandleErrorAddrFrameInd(200,get_pc_addr,get_frame);
         if z=0 then
           exit;
         lzz:=BsrUInt128(z);
         lzn:=BsrUInt128(n);
         { if the denominator contains less zeros }
         { than the numerator                     }
         { then d is greater than the n           }
         if lzn>lzz then
           exit;

         shift:=lzz-lzn;
         n:=n shl shift;
         for shift:=shift downto 0 do
           begin
             if z>=n then
               begin
                  z:=z-n;
                  fpc_div_uint128:=fpc_div_uint128+(uint128(1) shl shift);
               end;
             n:=n shr 1;
           end;
      end;
{$endif FPC_SYSTEM_HAS_DIV_UINT128}


{$ifndef FPC_SYSTEM_HAS_MOD_UINT128}
    function fpc_mod_uint128(n,z : uint128) : uint128;[public,alias: 'FPC_MOD_UINT128']; compilerproc;

      var
         shift,lzz,lzn : longint;

      begin
         { Use the usually faster 64-bit mod if possible }
         if (hi(z) = 0) and (hi(n) = 0) then
           begin
             fpc_mod_uint128 := Qword(z) mod Qword(n);
             exit;
           end;
         fpc_mod_uint128:=0;
         if n=0 then
           HandleErrorAddrFrameInd(200,get_pc_addr,get_frame);
         if z=0 then
           exit;
         lzz:=BsrUInt128(z);
         lzn:=BsrUInt128(n);
         { if the denominator contains less zeros }
         { then the numerator                     }
         { the d is greater than the n            }
         if lzn>lzz then
           begin
              fpc_mod_uint128:=z;
              exit;
           end;
         shift:=lzz-lzn;
         n:=n shl shift;
         for shift:=shift downto 0 do
           begin
             if z>=n then
               z:=z-n;
             n:=n shr 1;
           end;
         fpc_mod_uint128:=z;
      end;
{$endif FPC_SYSTEM_HAS_MOD_UINT128}


{$ifndef FPC_SYSTEM_HAS_DIV_INT128}
    function fpc_div_int128(n,z : int128) : int128;[public,alias: 'FPC_DIV_INT128']; compilerproc;

      var
         sign : boolean;
         q1,q2 : uint128;

      begin
         if n=0 then
           HandleErrorAddrFrameInd(200,get_pc_addr,get_frame);
         { can the fpu do the work? }
           begin
              sign:=false;
              if z<0 then
                begin
                   sign:=not(sign);
                   q1:=uint128(-z);
                end
              else
                q1:=z;
              if n<0 then
                begin
                   sign:=not(sign);
                   q2:=uint128(-n);
                end
              else
                q2:=n;

              { the div is coded by the compiler as call to divqword }
              if sign then
                fpc_div_int128:=-(q1 div q2)
              else
                fpc_div_int128:=q1 div q2;
           end;
      end;
{$endif FPC_SYSTEM_HAS_DIV_INT128}


{$ifndef FPC_SYSTEM_HAS_MOD_INT128}
    function fpc_mod_int128(n,z : int128) : int128;[public,alias: 'FPC_MOD_INT128']; compilerproc;

      var
         signed : boolean;
         r,nq,zq : uint128;

      begin
         if n=0 then
           HandleErrorAddrFrameInd(200,get_pc_addr,get_frame);
         if n<0 then
           nq:=-n
         else
           nq:=n;
         if z<0 then
           begin
             signed:=true;
             zq:=uint128(-z)
           end
         else
           begin
             signed:=false;
             zq:=z;
           end;
         r:=zq mod nq;
         if signed then
           fpc_mod_int128:=-int128(r)
         else
           fpc_mod_int128:=r;
      end;
{$endif FPC_SYSTEM_HAS_MOD_INT128}


{$ifndef FPC_SYSTEM_HAS_MUL_UINT128}
    function fpc_mul_uint128(f1,f2 : uint128) : uint128;[public,alias: 'FPC_MUL_UINT128']; compilerproc;
      var
        b : byte;
      begin
        result:=0;

        for b:=0 to 127 do
          begin
            if odd(f2) then
              result:=result+f1;
            f1:=f1 shl 1;
            f2:=f2 shr 1;
          end;
      end;


    function fpc_mul_uint128_checkoverflow(f1,f2 : uint128) : uint128;[public,alias: 'FPC_MUL_UINT128_CHECKOVERFLOW']; compilerproc;
      var
         _f1,bitpos : uint128;
         b : byte;
         f1overflowed : boolean;
      begin
        result:=0;
        bitpos:=1;
        f1overflowed:=false;

        for b:=0 to 127 do
          begin
            if (f2 and bitpos)<>0 then
              begin
                _f1:=result;
                result:=result+f1;

                { if one of the operands is greater than the result an
                  overflow occurs                                      }
                if (f1overflowed or ((_f1<>0) and (f1<>0) and
                  ((_f1>result) or (f1>result)))) then
                  HandleErrorAddrFrameInd(215,get_pc_addr,get_frame);
              end;
            { when bootstrapping, we forget about overflow checking for uint128 :) }
            f1overflowed:=f1overflowed or ((f1 and (uint128(1) shl 127))<>0);
            f1:=f1 shl 1;
            bitpos:=bitpos shl 1;
          end;
      end;
{$endif FPC_SYSTEM_HAS_MUL_UINT128}

{$ifndef FPC_SYSTEM_HAS_MUL_QWORD_TO_UINT128}
    function fpc_mul_uint128_compilerproc(f1,f2 : qword) : qword; external name 'FPC_MUL_UINT128';

    function fpc_mul_qword_to_uint128(f1,f2 : qword) : uint128;[public,alias: 'FPC_MUL_QWORD_TO_UINT128']; compilerproc;
      begin
        fpc_mul_qword_to_uint128:=fpc_mul_uint128_compilerproc(f1,f2);
      end;
{$endif FPC_SYSTEM_HAS_MUL_QWORD_TO_UINT128}


{$ifndef FPC_SYSTEM_HAS_MUL_INT128}
    function fpc_mul_int128(f1,f2 : int128) : int128;[public,alias: 'FPC_MUL_INT128']; compilerproc;
      begin
        { there's no difference between signed and unsigned multiplication,
          when the destination size is equal to the source size and overflow
          checking is off }
        { uint128(f1)*uint128(f2) is coded as a call to muluint128 }
        result:=int128(uint128(f1)*uint128(f2));
      end;


    function fpc_mul_int128_checkoverflow(f1,f2 : int128) : int128;[public,alias: 'FPC_MUL_INT128_CHECKOVERFLOW']; compilerproc;
{$ifdef EXCLUDE_COMPLEX_PROCS}
      begin
        runerror(217);
      end;
{$else EXCLUDE_COMPLEX_PROCS}
      var
         sign : boolean;
         q1,q2,q3 : uint128;
      begin
        if f1<0 then
          begin
            q1:=uint128(-f1);
            sign:=true;
          end
        else
          begin
            q1:=f1;
            sign:=false;
          end;
        if f2<0 then
          begin
            sign:=not(sign);
            q2:=uint128(-f2);
          end
        else
          q2:=f2;
        { the q1*q2 is coded as call to mulqword }
        q3:=q1*q2;

        if (q1 <> 0) and (q2 <>0) and
          ((q1>q3) or (q2>q3) or
            { the bit 127 can be only set if we have $80000000 00000000 00000000 00000000 }
            { and sign is true                                                            }
            (q3 shr 127<>0) and
             ((q3<>uint128(uint128(1) shl 127)) or not(sign))
            ) then
          HandleErrorAddrFrameInd(215,get_pc_addr,get_frame);

        if sign then
          result:=-q3
        else
          result:=q3;
      end;
{$endif EXCLUDE_COMPLEX_PROCS}
{$endif FPC_SYSTEM_HAS_MUL_INT128}

{$ifndef FPC_SYSTEM_HAS_MUL_INT64_TO_INT128}
    function fpc_mul_int128_compilerproc(f1,f2 : int128) : int128; external name 'FPC_MUL_INT128';

    function fpc_mul_int64_to_int128(f1,f2 : int64) : int128;[public,alias: 'FPC_MUL_INT64_TO_INT128']; compilerproc;
{$ifdef EXCLUDE_COMPLEX_PROCS}
      begin
        runerror(217);
      end;
{$else EXCLUDE_COMPLEX_PROCS}
      begin
        fpc_mul_int64_to_int128:=fpc_mul_int128_compilerproc(f1,f2);
      end;
{$endif EXCLUDE_COMPLEX_PROCS}

{$endif FPC_SYSTEM_HAS_MUL_INT64_TO_INT128}

{$ifdef FPC_INCLUDE_SOFTWARE_INT128_HELPERS}

{$if not defined(FPC_SYSTEM_HAS_INT128_ADD) or not defined(FPC_SYSTEM_HAS_UINT128_ADD)}
{$push} {$q-,r-}
    procedure qword_add(const i1, i2: QWord; carry_in: Boolean; out o: QWord; out carry_out: Boolean);
      begin
        o := i1 + i2;
        carry_out := o < i1;
        if carry_in then
          begin
            if o = High(QWord) then
              carry_out := true;
            Inc(o);
          end;
      end;
{$pop}
{$endif ndef FPC_SYSTEM_HAS_INT128_ADD or ndef FPC_SYSTEM_HAS_UINT128_ADD}

{$ifndef FPC_SYSTEM_HAS_INT128_ADD}
    function fpc_int128_add(const a,b: int128): int128;[public,alias: 'FPC_INT128_ADD']; compilerproc;
      var
        c: Boolean;
      begin
        qword_add(tuint128rec(a).low,tuint128rec(b).low,false,tuint128rec(result).low,c);
        qword_add(tuint128rec(a).high,tuint128rec(b).high,c,tuint128rec(result).high,c);
      end;
{$endif FPC_SYSTEM_HAS_INT128_ADD}

{$ifndef FPC_SYSTEM_HAS_UINT128_ADD}
    function fpc_uint128_add(const a,b: uint128): uint128;[public,alias: 'FPC_UINT128_ADD']; compilerproc;
      var
        c: Boolean;
      begin
        qword_add(tuint128rec(a).low,tuint128rec(b).low,false,tuint128rec(result).low,c);
        qword_add(tuint128rec(a).high,tuint128rec(b).high,c,tuint128rec(result).high,c);
      end;
{$endif FPC_SYSTEM_HAS_UINT128_ADD}

{$ifndef FPC_SYSTEM_HAS_INT128_SUB}
    function fpc_int128_sub(const a,b: int128): int128;[public,alias: 'FPC_INT128_SUB']; compilerproc;
      var
        notb: Int128;
      begin
        tuint128rec(notb).low:=not tuint128rec(b).low;
        tuint128rec(notb).high:=not tuint128rec(b).high;
        result:=a+notb+1;
      end;
{$endif FPC_SYSTEM_HAS_INT128_SUB}

{$ifndef FPC_SYSTEM_HAS_UINT128_SUB}
    function fpc_uint128_sub(const a,b: uint128): int128;[public,alias: 'FPC_UINT128_SUB']; compilerproc;
      var
        notb: UInt128;
      begin
        tuint128rec(notb).low:=not tuint128rec(b).low;
        tuint128rec(notb).high:=not tuint128rec(b).high;
        result:=Int128(a+notb+1);
      end;
{$endif FPC_SYSTEM_HAS_UINT128_SUB}

{$ifndef FPC_SYSTEM_HAS_INT128_AND}
    function fpc_int128_and(const a,b: int128): int128;[public,alias: 'FPC_INT128_AND']; compilerproc;
      begin
        tuint128rec(result).low:=tuint128rec(a).low and tuint128rec(b).low;
        tuint128rec(result).high:=tuint128rec(a).high and tuint128rec(b).high;
      end;
{$endif FPC_SYSTEM_HAS_INT128_AND}

{$ifndef FPC_SYSTEM_HAS_UINT128_AND}
    function fpc_uint128_and(const a,b: uint128): uint128;[public,alias: 'FPC_UINT128_AND']; compilerproc;
      begin
        tuint128rec(result).low:=tuint128rec(a).low and tuint128rec(b).low;
        tuint128rec(result).high:=tuint128rec(a).high and tuint128rec(b).high;
      end;
{$endif FPC_SYSTEM_HAS_UINT128_AND}

{$ifndef FPC_SYSTEM_HAS_INT128_OR}
    function fpc_int128_or(const a,b: int128): int128;[public,alias: 'FPC_INT128_OR']; compilerproc;
      begin
        tuint128rec(result).low:=tuint128rec(a).low or tuint128rec(b).low;
        tuint128rec(result).high:=tuint128rec(a).high or tuint128rec(b).high;
      end;
{$endif FPC_SYSTEM_HAS_INT128_OR}

{$ifndef FPC_SYSTEM_HAS_UINT128_OR}
    function fpc_uint128_or(const a,b: uint128): uint128;[public,alias: 'FPC_UINT128_OR']; compilerproc;
      begin
        tuint128rec(result).low:=tuint128rec(a).low or tuint128rec(b).low;
        tuint128rec(result).high:=tuint128rec(a).high or tuint128rec(b).high;
      end;
{$endif FPC_SYSTEM_HAS_UINT128_OR}

{$ifndef FPC_SYSTEM_HAS_INT128_XOR}
    function fpc_int128_xor(const a,b: int128): int128;[public,alias: 'FPC_INT128_XOR']; compilerproc;
      begin
        tuint128rec(result).low:=tuint128rec(a).low xor tuint128rec(b).low;
        tuint128rec(result).high:=tuint128rec(a).high xor tuint128rec(b).high;
      end;
{$endif FPC_SYSTEM_HAS_INT128_XOR}

{$ifndef FPC_SYSTEM_HAS_UINT128_XOR}
    function fpc_uint128_xor(const a,b: uint128): uint128;[public,alias: 'FPC_UINT128_XOR']; compilerproc;
      begin
        tuint128rec(result).low:=tuint128rec(a).low xor tuint128rec(b).low;
        tuint128rec(result).high:=tuint128rec(a).high xor tuint128rec(b).high;
      end;
{$endif FPC_SYSTEM_HAS_UINT128_XOR}

{$ifndef FPC_SYSTEM_HAS_INT128_EQ}
    function fpc_int128_eq(const a,b: int128): boolean;[public,alias: 'FPC_INT128_EQ'];  compilerproc;
      begin
        fpc_int128_eq:=(tuint128rec(a).high=tuint128rec(b).high) and
                       (tuint128rec(a).low=tuint128rec(b).low);
      end;
{$endif FPC_SYSTEM_HAS_INT128_EQ}

{$ifndef FPC_SYSTEM_HAS_UINT128_EQ}
    function fpc_uint128_eq(const a,b: uint128): boolean;[public,alias: 'FPC_UINT128_EQ']; compilerproc;
      begin
        fpc_uint128_eq:=(tuint128rec(a).high=tuint128rec(b).high) and
                        (tuint128rec(a).low=tuint128rec(b).low);
      end;
{$endif FPC_SYSTEM_HAS_UINT128_EQ}

{$ifndef FPC_SYSTEM_HAS_INT128_LT}
    function fpc_int128_lt(const a,b: int128): boolean;[public,alias: 'FPC_INT128_LT']; compilerproc; compilerproc;
      begin
        if Int64(tuint128rec(a).high)<Int64(tuint128rec(b).high) then
          fpc_int128_lt:=true
        else if Int64(tuint128rec(a).high)>Int64(tuint128rec(b).high) then
          fpc_int128_lt:=false
        else
          fpc_int128_lt:=tuint128rec(a).low<tuint128rec(b).low;
      end;
{$endif FPC_SYSTEM_HAS_INT128_LT}

{$ifndef FPC_SYSTEM_HAS_UINT128_LT}
    function fpc_uint128_lt(const a,b: uint128): boolean;[public,alias: 'FPC_UINT128_LT'];  compilerproc;
      begin
        if tuint128rec(a).high)<tuint128rec(b).high then
          fpc_uint128_lt:=true
        else if tuint128rec(a).high)>tuint128rec(b).high then
          fpc_uint128_lt:=false
        else
          fpc_uint128_lt:=tuint128rec(a).low<tuint128rec(b).low;
      end;
{$endif FPC_SYSTEM_HAS_UINT128_LT}

{$ifndef FPC_SYSTEM_HAS_INT128_LE}
    function fpc_int128_le(const a,b: int128): boolean;[public,alias: 'FPC_INT128_LT'];  compilerproc;
      begin
        if Int64(tuint128rec(a).high)<Int64(tuint128rec(b).high) then
          fpc_int128_le:=true
        else if Int64(tuint128rec(a).high)>Int64(tuint128rec(b).high) then
          fpc_int128_le:=false
        else
          fpc_int128_le:=tuint128rec(a).low<=tuint128rec(b).low;
      end;
{$endif FPC_SYSTEM_HAS_INT128_LE}

{$ifndef FPC_SYSTEM_HAS_UINT128_LE}
    function fpc_uint128_le(const a,b: uint128): boolean;[public,alias: 'FPC_INT128_LT'];   compilerproc;
      begin
        if tuint128rec(a).high<tuint128rec(b).high then
          fpc_uint128_le:=true
        else if tuint128rec(a).high>tuint128rec(b).high then
          fpc_uint128_le:=false
        else
          fpc_uint128_le:=tuint128rec(a).low<=tuint128rec(b).low;
      end;
{$endif FPC_SYSTEM_HAS_UINT128_LE}

{$ifndef FPC_SYSTEM_HAS_INT128_NEG}
    function fpc_int128_neg(const a: int128): int128;[public,alias: 'FPC_INT128_NEG'];  compilerproc;
      begin
        tuint128rec(result).high:=not tuint128rec(a.high);
        tuint128rec(result).low:=not tuint128rec(a.low);
        inc(tuint128rec(result).low);
        if tuint128rec(result).low=0 then
          inc(tuint128rec(result).high));
      end;
{$endif FPC_SYSTEM_HAS_INT128_NEG}

{$ifndef FPC_SYSTEM_HAS_BYTE_TO_UINT128}
    function fpc_byte_to_uint128(const a: byte): uint128;[public,alias: 'FPC_BYTE_TO_UINT128']; compilerproc;
      begin
        tuint128rec(result).low:=a;
        tuint128rec(result).high:=0;
      end;
{$endif FPC_SYSTEM_HAS_BYTE_TO_UINT128}

{$ifndef FPC_SYSTEM_HAS_WORD_TO_UINT128}
    function fpc_word_to_uint128(const a: word): uint128;[public,alias: 'FPC_WORD_TO_UINT128']; compilerproc;
      begin
        tuint128rec(result).low:=a;
        tuint128rec(result).high:=0;
      end;
{$endif FPC_SYSTEM_HAS_WORD_TO_UINT128}

{$ifndef FPC_SYSTEM_HAS_DWORD_TO_UINT128}
    function fpc_dword_to_uint128(const a: dword): uint128;[public,alias: 'FPC_DWORD_TO_UINT128']; compilerproc;
      begin
        tuint128rec(result).low:=a;
        tuint128rec(result).high:=0;
      end;
{$endif FPC_SYSTEM_HAS_DWORD_TO_UINT128}

{$ifndef FPC_SYSTEM_HAS_QWORD_TO_UINT128}
    function fpc_qword_to_uint128(const a: qword): uint128;[public,alias: 'FPC_QWORD_TO_UINT128']; compilerproc;
      begin
        tuint128rec(result).low:=a;
        tuint128rec(result).high:=0;
      end;
{$endif FPC_SYSTEM_HAS_QWORD_TO_UINT128}

{$ifndef FPC_SYSTEM_HAS_SHORTINT_TO_INT128}
    function fpc_shortint_to_int128(const a: shortint): int128;[public,alias: 'FPC_SHORTINT_TO_INT128'];  compilerproc;
      begin
        tuint128rec(result).low:=qword(int64(a));
        if a>=0 then
          tuint128rec(result).high:=0
        else
          tuint128rec(result).high:=High(QWord);
      end;
{$endif FPC_SYSTEM_HAS_SHORTINT_TO_INT128}

{$ifndef FPC_SYSTEM_HAS_SMALLINT_TO_INT128}
    function fpc_smallint_to_int128(const a: smallint): int128;[public,alias: 'FPC_SMALLINT_TO_INT128'];  compilerproc;
      begin
        tuint128rec(result).low:=qword(int64(a));
        if a>=0 then
          tuint128rec(result).high:=0
        else
          tuint128rec(result).high:=High(QWord);
      end;
{$endif FPC_SYSTEM_HAS_SMALLINT_TO_INT128}

{$ifndef FPC_SYSTEM_HAS_LONGINT_TO_INT128}
    function fpc_longint_to_int128(const a: longint): int128;[public,alias: 'FPC_LONGINT_TO_INT128'];  compilerproc;
      begin
        tuint128rec(result).low:=qword(int64(a));
        if a>=0 then
          tuint128rec(result).high:=0
        else
          tuint128rec(result).high:=High(QWord);
      end;
{$endif FPC_SYSTEM_HAS_LONGINT_TO_INT128}

{$ifndef FPC_SYSTEM_HAS_INT64_TO_INT128}
    function fpc_int64_to_int128(const a: int64): int128;[public,alias: 'FPC_INT64_TO_INT128'];  compilerproc;
      begin
        tuint128rec(result).low:=qword(a);
        tuint128rec(result).high:=SarInt64(a,63);
      end;
{$endif FPC_SYSTEM_HAS_INT64_TO_INT128}

{$endif FPC_INCLUDE_SOFTWARE_INT128_HELPERS}
