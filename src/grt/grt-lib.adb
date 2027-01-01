--  GHDL Run Time (GRT) -  misc subprograms.
--  Copyright (C) 2002 - 2014 Tristan Gingold
--
--  This program is free software: you can redistribute it and/or modify
--  it under the terms of the GNU General Public License as published by
--  the Free Software Foundation, either version 2 of the License, or
--  (at your option) any later version.
--
--  This program is distributed in the hope that it will be useful,
--  but WITHOUT ANY WARRANTY; without even the implied warranty of
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
--  GNU General Public License for more details.
--
--  You should have received a copy of the GNU General Public License
--  along with this program.  If not, see <gnu.org/licenses>.
--
--  As a special exception, if other files instantiate generics from this
--  unit, or you link this unit with other files to produce an executable,
--  this unit does not by itself cause the resulting executable to be
--  covered by the GNU General Public License. This exception does not
--  however invalidate any other reasons why the executable file might be
--  covered by the GNU Public License.

with System;
with Grt.Errors; use Grt.Errors;
with Grt.Errors_Exec; use Grt.Errors_Exec;
with Grt.Options; use Grt.Options;
with Grt.Fcvt;
with Grt.Backtraces;
with Grt.Arith;
with Grt.Severity; use Grt.Severity;
with Grt.Asserts; use Grt.Asserts;
with Grt.Vhdl_Types_Utils; use Grt.Vhdl_Types_Utils;

package body Grt.Lib is
   --procedure Memcpy (Dst : Address; Src : Address; Size : Size_T);
   --pragma Import (C, Memcpy);

   procedure Ghdl_Memcpy
     (Dest : Ghdl_Ptr; Src : Ghdl_Ptr; Size : Ghdl_Index_Type)
   is
      procedure Memmove
        (Dest : Ghdl_Ptr; Src : Ghdl_Ptr; Size : Ghdl_Index_Type);
      pragma Import (C, Memmove);
   begin
      Memmove (Dest, Src, Size);
   end Ghdl_Memcpy;

   procedure Do_Report (Msg : String;
                        Base : Std_String_Basep;
                        Len : Ghdl_Index_Type;
                        Default_Str : String;
                        Severity : Severity_Level;
                        Loc : Ghdl_Location_Ptr)
   is
      Bt : Backtrace_Addrs;
   begin
      Report_S;
      Diag_C (Loc.Filename);
      Diag_C (':');
      Diag_C (Loc.Line);
      Diag_C (':');
      Diag_C (Loc.Col);
      Diag_C (":@");
      Diag_C_Now;
      Diag_C (":(");
      Diag_C (Msg);
      Diag_C (" ");
      case Severity is
         when Note_Severity =>
            Diag_C ("note");
         when Warning_Severity =>
            Diag_C ("warning");
         when Error_Severity =>
            Diag_C ("error");
         when Failure_Severity =>
            Diag_C ("failure");
      end case;
      Diag_C ("): ");
      if Base /= null then
         Diag_C (Base, Len);
      else
         Diag_C (Default_Str);
      end if;
      Report_E;
      if Severity >= Grt.Options.Severity_Stop_Level then
         Save_Backtrace (Bt, 2);
         Error_S (Msg);
         Diag_C (" failed");
         Error_E_Call_Stack (Bt);
      elsif Severity >= Grt.Options.Backtrace_Severity then
         Save_Backtrace (Bt, 2);
         Grt.Backtraces.Put_Err_Backtrace (Bt);
      end if;
   end Do_Report;

   function Is_Assert_Disabled (Policy : Assert_Handling) return Boolean is
   begin
      return Policy = Disable_Asserts
        or else (Policy = Disable_Asserts_At_Time_0 and Current_Time = 0);
   end Is_Assert_Disabled;

   procedure Ghdl_Assert_Failed (Base : Std_String_Basep;
                                 Len : Ghdl_Index_Type;
                                 Severity : Ghdl_E8;
                                 Loc : Ghdl_Location_Ptr) is
   begin
      if Is_Assert_Disabled (Asserts_Policy) then
         return;
      end if;
      Inc_Assert_Count (Severity);
      Do_Report ("assertion", Base, Len, "Assertion violation", Severity, Loc);
   end Ghdl_Assert_Failed;

   procedure Ghdl_Ieee_Assert_Failed (Base : Std_String_Basep;
                                      Len : Ghdl_Index_Type;
                                      Severity : Ghdl_E8;
                                      Loc : Ghdl_Location_Ptr) is
   begin
      if Is_Assert_Disabled (Ieee_Asserts) then
         return;
      end if;
      Inc_Assert_Count (Severity);
      Do_Report ("assertion", Base, Len, "Assertion violation", Severity, Loc);
   end Ghdl_Ieee_Assert_Failed;

   procedure Ghdl_Psl_Assert_Failed (Base : Std_String_Basep;
                                     Len : Ghdl_Index_Type;
                                     Severity : Ghdl_E8;
                                     Loc : Ghdl_Location_Ptr) is
   begin
      Do_Report
        ("psl assertion", Base, Len, "Assertion violation", Severity, Loc);
   end Ghdl_Psl_Assert_Failed;

   procedure Ghdl_Psl_Assume_Failed (Loc : Ghdl_Location_Ptr) is
   begin
      Do_Report ("psl assumption", null, 0, "Assumption violation",
                 Grt.Severity.Error_Severity, Loc);
   end Ghdl_Psl_Assume_Failed;

   procedure Ghdl_Psl_Cover (Base : Std_String_Basep;
                             Len : Ghdl_Index_Type;
                             Severity : Ghdl_E8;
                             Loc : Ghdl_Location_Ptr) is
   begin
      Do_Report ("psl cover", Base, Len, "sequence covered", Severity, Loc);
   end Ghdl_Psl_Cover;

   procedure Ghdl_Psl_Cover_Failed (Base : Std_String_Basep;
                                    Len : Ghdl_Index_Type;
                                    Severity : Ghdl_E8;
                                    Loc : Ghdl_Location_Ptr) is
   begin
      if Flag_Psl_Report_Uncovered then
         Do_Report ("psl cover failure",
                    Base, Len, "sequence not covered", Severity, Loc);
      end if;
   end Ghdl_Psl_Cover_Failed;

   procedure Ghdl_Report (Base : Std_String_Basep;
                          Len : Ghdl_Index_Type;
                          Severity : Ghdl_E8;
                          Loc : Ghdl_Location_Ptr) is
   begin
      Inc_Assert_Count (Severity);
      Do_Report ("report", Base, Len, "Assertion violation", Severity, Loc);
   end Ghdl_Report;

   procedure Ghdl_Program_Error (Filename : Ghdl_C_String;
                                 Line : Ghdl_I32;
                                 Code : Ghdl_Index_Type) is
   begin
      Error_S;
      case Code is
         when 1 =>
            Diag_C ("missing return in function");
         when 2 =>
            Diag_C ("block already configured");
         when 3 =>
            Diag_C ("bad configuration");
         when 7 =>
            Diag_C ("unsupported construct");
         when others =>
            Diag_C ("unknown error code ");
            Diag_C (Integer (Code));
      end case;
      Diag_C (" at ");
      if Filename = null then
         Diag_C ("*unknown*");
      else
         Diag_C (Filename);
      end if;
      Diag_C (":");
      Diag_C (Line);
      Error_E;
   end Ghdl_Program_Error;

   --  Report an error in a function called by the user code.
   procedure Error_Backtrace (Msg : String)
   is
      Bt : Backtrace_Addrs;
   begin
      Save_Backtrace (Bt, 2);
      Error_S (Msg);
      Error_E_Call_Stack (Bt);
   end Error_Backtrace;

   procedure Ghdl_Bound_Check_Failed (Filename : Ghdl_C_String;
                                      Line: Ghdl_I32)
   is
      Bt : Backtrace_Addrs;
   begin
      Save_Backtrace (Bt, 1);
      Error_S ("bound check failure at ");
      Diag_C (Filename);
      Diag_C (":");
      Diag_C (Line);
      Error_E_Call_Stack (Bt);
   end Ghdl_Bound_Check_Failed;

   procedure Ghdl_Length_Check_Failed (Filename : Ghdl_C_String;
                                       Line : Ghdl_I32;
                                       Target_Len : Ghdl_Index_Type;
                                       Value_Len : Ghdl_Index_Type)
   is
      Bt : Backtrace_Addrs;
   begin
      Save_Backtrace (Bt, 1);
      Error_S ("bound check failure (length is ");
      Diag_C (Ghdl_I64 (Value_Len));
      Diag_C (" instead of ");
      Diag_C (Ghdl_I64 (Target_Len));
      Diag_C (") at ");
      Diag_C (Filename);
      Diag_C (":");
      Diag_C (Line);
      Error_E_Call_Stack (Bt);
   end Ghdl_Length_Check_Failed;

   procedure Ghdl_Integer_32_Value_Check_Failed
     (Filename : Ghdl_C_String; Line : Ghdl_I32; Val : Std_Integer_32)
   is
      Bt : Backtrace_Addrs;
   begin
      Save_Backtrace (Bt, 1);
      Error_S ("bound check failure (value is ");
      Diag_C (Val);
      Diag_C (") at ");
      Diag_C (Filename);
      Diag_C (":");
      Diag_C (Line);
      Error_E_Call_Stack (Bt);
   end Ghdl_Integer_32_Value_Check_Failed;

   procedure Ghdl_Integer_64_Value_Check_Failed
     (Filename : Ghdl_C_String; Line : Ghdl_I32; Val : Std_Integer_64)
   is
      Bt : Backtrace_Addrs;
   begin
      Save_Backtrace (Bt, 1);
      Error_S ("bound check failure (value is ");
      Diag_C (Val);
      Diag_C (") at ");
      Diag_C (Filename);
      Diag_C (":");
      Diag_C (Line);
      Error_E_Call_Stack (Bt);
   end Ghdl_Integer_64_Value_Check_Failed;

   procedure Ghdl_Direction_Check_Failed (Filename : Ghdl_C_String;
                                          Line: Ghdl_I32)
   is
      Bt : Backtrace_Addrs;
   begin
      Save_Backtrace (Bt, 1);
      Error_S ("slice direction doesn't match index direction at ");
      Diag_C (Filename);
      Diag_C (":");
      Diag_C (Line);
      Error_E_Call_Stack (Bt);
   end Ghdl_Direction_Check_Failed;

   procedure Ghdl_Access_Check_Failed
   is
      Bt : Backtrace_Addrs;
   begin
      Save_Backtrace (Bt, 1);
      Error_S ("NULL access dereferenced");
      Error_E_Call_Stack (Bt);
   end Ghdl_Access_Check_Failed;

   procedure Diag_C_Dir (Dir : Ghdl_Dir_Type) is
   begin
      case Dir is
         when Dir_Downto =>
            Diag_C (" downto ");
         when Dir_To =>
            Diag_C (" to ");
      end case;
   end Diag_C_Dir;

   procedure Diag_C_Range_32 (Rng : Std_Integer_32_Range_Ptr) is
   begin
      Diag_C (Rng.Left);
      Diag_C_Dir (Rng.Dir);
      Diag_C (Rng.Right);
   end Diag_C_Range_32;

   procedure Ghdl_Integer_32_Index_Check_Failed
     (Filename : Ghdl_C_String;
      Line     : Ghdl_I32;
      Val      : Std_Integer_32;
      Rng      : Std_Integer_32_Range_Ptr)
   is
      Bt : Backtrace_Addrs;
   begin
      Save_Backtrace (Bt, 1);
      Error_S ("index (");
      Diag_C (Val);
      Diag_C (") out of bounds (");
      Diag_C_Range_32 (Rng);
      Diag_C (") at ");
      Diag_C (Filename);
      Diag_C (":");
      Diag_C (Line);
      Error_E_Call_Stack (Bt);
   end Ghdl_Integer_32_Index_Check_Failed;

   procedure Diag_C_Range_64 (Rng : Std_Integer_64_Range_Ptr) is
   begin
      Diag_C (Rng.Left);
      Diag_C_Dir (Rng.Dir);
      Diag_C (Rng.Right);
   end Diag_C_Range_64;

   procedure Ghdl_Integer_64_Index_Check_Failed
     (Filename : Ghdl_C_String;
      Line     : Ghdl_I32;
      Val      : Std_Integer_64;
      Rng      : Std_Integer_64_Range_Ptr)
   is
      Bt : Backtrace_Addrs;
   begin
      Save_Backtrace (Bt, 1);
      Error_S ("index (");
      Diag_C (Val);
      Diag_C (") out of bounds (");
      Diag_C_Range_64 (Rng);
      Diag_C (") at ");
      Diag_C (Filename);
      Diag_C (":");
      Diag_C (Line);
      Error_E_Call_Stack (Bt);
   end Ghdl_Integer_64_Index_Check_Failed;

   function Ghdl_I32_Exp_32 (V : Ghdl_I32; E : Std_Integer_32) return Ghdl_I32
   is
      Res : Ghdl_I32;
      Ovf : Boolean;
   begin
      Grt.Arith.Exp_I32 (V, Ghdl_I64 (E), Res, Ovf);
      if Ovf then
         Error_Backtrace ("overflow in exponentiation");
      end if;
      return Res;
   end Ghdl_I32_Exp_32;

   function Ghdl_I32_Exp_64 (V : Ghdl_I32; E : Std_Integer_64) return Ghdl_I32
   is
      Res : Ghdl_I32;
      Ovf : Boolean;
   begin
      Grt.Arith.Exp_I32 (V, Ghdl_I64 (E), Res, Ovf);
      if Ovf then
         Error_Backtrace ("overflow in exponentiation");
      end if;
      return Res;
   end Ghdl_I32_Exp_64;

   function Ghdl_I64_Exp_32 (V : Ghdl_I64; E : Std_Integer_32) return Ghdl_I64
   is
      Res : Ghdl_I64;
      Ovf : Boolean;
   begin
      Grt.Arith.Exp_I64 (V, Ghdl_I64 (E), Res, Ovf);
      if Ovf then
         Error_Backtrace ("overflow in exponentiation");
      end if;
      return Res;
   end Ghdl_I64_Exp_32;

   function Ghdl_I64_Exp_64 (V : Ghdl_I64; E : Std_Integer_64) return Ghdl_I64
   is
      Res : Ghdl_I64;
      Ovf : Boolean;
   begin
      Grt.Arith.Exp_I64 (V, Ghdl_I64 (E), Res, Ovf);
      if Ovf then
         Error_Backtrace ("overflow in exponentiation");
      end if;
      return Res;
   end Ghdl_I64_Exp_64;

   function Ghdl_I32_Div (L, R : Ghdl_I32) return Ghdl_I32
   is
      pragma Suppress (Overflow_Check);
   begin
      if R = 0 then
         Error_Backtrace ("division by 0");
      elsif R = -1 and L = Ghdl_I32'First then
         Error_Backtrace ("overflow in division");
      end if;
      return L / R;
   end Ghdl_I32_Div;

   function Ghdl_I64_Div (L, R : Ghdl_I64) return Ghdl_I64
   is
      pragma Suppress (Overflow_Check);
   begin
      if R = 0 then
         Error_Backtrace ("division by 0");
      elsif R = -1 and L = Ghdl_I64'First then
         Error_Backtrace ("overflow in division");
      end if;
      return L / R;
   end Ghdl_I64_Div;

   function Ghdl_I32_Mod (L, R : Ghdl_I32) return Ghdl_I32
   is
      pragma Suppress (Overflow_Check);
   begin
      if R = 0 then
         Error_Backtrace ("division by 0");
      end if;
      return L mod R;
   end Ghdl_I32_Mod;

   function Ghdl_I64_Mod (L, R : Ghdl_I64) return Ghdl_I64
   is
      pragma Suppress (Overflow_Check);
   begin
      if R = 0 then
         Error_Backtrace ("division by 0");
      end if;
      return L mod R;
   end Ghdl_I64_Mod;

   procedure Ghdl_Check_Stack_Allocation (Size : Ghdl_Index_Type)
   is
      Bt : Backtrace_Addrs;
   begin
      if Max_Stack_Allocation = 0 then
         return;
      end if;
      if Size > Max_Stack_Allocation then
         Save_Backtrace (Bt, 1);
         Error_S ("declaration of a too large object (");
         Diag_C (Natural (Size / 1024));
         Diag_C (" kB > --max-stack-alloc=");
         Diag_C (Natural (Max_Stack_Allocation / 1024));
         Diag_C (" kB)");
         Error_E_Call_Stack (Bt);
      end if;
   end Ghdl_Check_Stack_Allocation;

   function C_Malloc (Size : Ghdl_Index_Type) return Ghdl_Ptr;
   pragma Import (C, C_Malloc, "malloc");

   --  Report a failed allocation as an ordinary error. Without this the
   --  null pointer is handed back to the generated code, which dereferences
   --  it: the simulation then dies on SIGSEGV and blames "NULL access
   --  dereferenced", pointing the user at their own design instead of at
   --  the machine running out of memory.  See #812, #1111 and #2052.
   procedure Check_Alloc (Ptr : Ghdl_Ptr; Size : Ghdl_Index_Type) is
   begin
      if Size /= 0 and then Ptr = Ghdl_Ptr (System.Null_Address) then
         Out_Of_Memory;
      end if;
   end Check_Alloc;

   function Ghdl_Malloc (Size : Ghdl_Index_Type) return Ghdl_Ptr
   is
      Res : Ghdl_Ptr;
   begin
      Res := C_Malloc (Size);
      Check_Alloc (Res, Size);
      return Res;
   end Ghdl_Malloc;

   function Ghdl_Malloc0 (Size : Ghdl_Index_Type) return Ghdl_Ptr
   is
      procedure Memset (Ptr : Ghdl_Ptr; C : Integer; Size : Ghdl_Index_Type);
      pragma Import (C, Memset);

      Res : Ghdl_Ptr;
   begin
      Res := C_Malloc (Size);
      Check_Alloc (Res, Size);
      Memset (Res, 0, Size);
      return Res;
   end Ghdl_Malloc0;

   --  A size is held on 32 bits, so an object of 4 GB or more cannot be
   --  described.  The generated code computes sizes with wrapping
   --  arithmetic, and a wrapped size is worse than a large one: elaboration
   --  asks for a block far too small (0 bytes, for a size that is a multiple
   --  of 4 GB), gets it, and then writes past it.  The heap is corrupted
   --  from that point on, and what happens next is up to the C library --
   --  some carry on until an unrelated allocation fails, some abort with
   --  "malloc(): unaligned tcache chunk detected".  Report it instead.
   --  See #2052.
   procedure Size_Overflow;
   pragma No_Return (Size_Overflow);

   procedure Size_Overflow is
   begin
      Error ("design is too large: a size does not fit on 32 bits, "
               & "the largest object GHDL can describe is 4 GB");
   end Size_Overflow;

   function Ghdl_Index_Mul (L : Ghdl_Index_Type; R : Ghdl_Index_Type)
                           return Ghdl_Index_Type
   is
      --  Widen rather than divide: this runs every time an object of an
      --  unbounded type is created, and a 32 bit division is an order of
      --  magnitude dearer than a 64 bit multiplication.
      Res : constant Ghdl_U64 := Ghdl_U64 (L) * Ghdl_U64 (R);
   begin
      if Res > Ghdl_U64 (Ghdl_Index_Type'Last) then
         Size_Overflow;
      end if;
      return Ghdl_Index_Type (Res);
   end Ghdl_Index_Mul;

   function Ghdl_Index_Add (L : Ghdl_Index_Type; R : Ghdl_Index_Type)
                           return Ghdl_Index_Type
   is
      Res : constant Ghdl_Index_Type := L + R;
   begin
      if Res < L then
         Size_Overflow;
      end if;
      return Res;
   end Ghdl_Index_Add;

   procedure Ghdl_Free_Mem (Ptr : Ghdl_Ptr)
   is
      procedure C_Free (Ptr : Ghdl_Ptr);
      pragma Import (C, C_Free, "free");
   begin
      C_Free (Ptr);
   end Ghdl_Free_Mem;

   function Ghdl_Real_Exp_64 (X : Ghdl_Real; Exp : Ghdl_I64)
     return Ghdl_Real
   is
      R : Ghdl_I64;
      Res : Ghdl_Real;
      P : Ghdl_Real;
   begin
      Res := 1.0;
      P := X;
      R := Exp;
      if R >= 0 then
         loop
            if R mod 2 = 1 then
               Res := Res * P;
            end if;
            R := R / 2;
            exit when R = 0;
            P := P * P;
         end loop;
         return Res;
      else
         R := -R;
         loop
            if R mod 2 = 1 then
               Res := Res * P;
            end if;
            R := R / 2;
            exit when R = 0;
            P := P * P;
         end loop;
         if Res = 0.0 then
            Error_Backtrace ("division per 0.0");
            return 0.0;
         end if;
         return 1.0 / Res;
      end if;
   end Ghdl_Real_Exp_64;

   function Ghdl_Real_Exp_32 (X : Ghdl_Real; Exp : Ghdl_I32)
                             return Ghdl_Real is
   begin
      return Ghdl_Real_Exp_64 (X, Ghdl_I64 (Exp));
   end Ghdl_Real_Exp_32;

   function Textio_Read_Real (Str : Std_String_Any_Ptr) return Ghdl_F64
   is
      Base : constant Std_String_Basep := Get_Std_String_Base (Str);
      Len : constant Natural := Natural (Get_Std_String_Len (Str));
      Valid : Boolean;
      Res : Ghdl_F64;
   begin
      Grt.Fcvt.From_String (To_Ghdl_C_String (To_Address (Base)), Len,
                            Res, Valid);
      pragma Assert (Valid);
      return Res;
   end Textio_Read_Real;

   procedure Textio_Write_Real (Str : Std_String_Any_Ptr;
                                Len : Ghdl_I32_Acc;
                                V : Ghdl_F64;
                                Ndigits : Ghdl_I32)
   is
      Str_Len : constant Ghdl_Index_Type := Get_Std_String_Len (Str);
      Str_Base : constant Std_String_Basep := Get_Std_String_Base (Str);
      --  FIXME: avoid that copy.
      S : String (1 .. Natural (Str_Len));
      Last : Natural;
   begin
      Grt.Fcvt.Format_Digits (S, Last, V, Natural (Ndigits));
      for I in 1 .. Last loop
         Str_Base (Ghdl_Index_Type (I - 1)) := S (I);
      end loop;
      Len.all := Ghdl_I32 (Last);
   end Textio_Write_Real;

   function Ghdl_Get_Resolution_Limit return Std_Time is
   begin
      return 1;
   end Ghdl_Get_Resolution_Limit;

   procedure Ghdl_Control_Simulation
     (Stop : Ghdl_B1; Has_Status : Ghdl_B1; Status : Ghdl_I32) is
   begin
      Report_S;
      --  Report_C (Grt.Options.Progname);
      Diag_C ("simulation ");
      if Stop then
         Diag_C ("stopped");
      else
         Diag_C ("finished");
      end if;
      Diag_C (" @");
      Diag_C_Now;
      if Has_Status then
         Diag_C (" with status ");
         Diag_C (Status);
      end if;
      Report_E;
      if Has_Status then
         Exit_Status := Integer (Status);
      end if;
      Exit_Simulation;
   end Ghdl_Control_Simulation;
end Grt.Lib;
