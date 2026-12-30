--  GHDL Run Time (GRT) - ieee.numeric_std subprograms.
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

with Grt.Types; use Grt.Types;

package Grt.Numeric_Std is
   --  "+" and "-" of two unsigned or two signed vectors, computed as by the
   --  bodies of ieee.numeric_std.  L and R point to std_ulogic elements, the
   --  leftmost first.  The result has the length of the longest operand (0 if
   --  one operand is null) and is allocated on the secondary stack.
   procedure Ghdl_Numeric_Std_Add_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);
   procedure Ghdl_Numeric_Std_Add_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);
   procedure Ghdl_Numeric_Std_Sub_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);
   procedure Ghdl_Numeric_Std_Sub_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);

   --  "*" of two unsigned or two signed vectors.  The result has the sum of
   --  the lengths of the operands (0 if one operand is null).
   procedure Ghdl_Numeric_Std_Mul_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);
   procedure Ghdl_Numeric_Std_Mul_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);

   --  "/", "rem" and "mod" of two unsigned or two signed vectors ("mod" of
   --  unsigned is "rem").  The result has the length of L for "/" and of R
   --  for the others (0 if one operand is null).  On a division by zero,
   --  RES.STR is null: the body of ieee.numeric_std has to be called.
   procedure Ghdl_Numeric_Std_Div_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);
   procedure Ghdl_Numeric_Std_Div_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);
   procedure Ghdl_Numeric_Std_Rem_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);
   procedure Ghdl_Numeric_Std_Rem_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);
   procedure Ghdl_Numeric_Std_Mod_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type);
   --  Comparisons of numeric_std between two vectors, or a vector and an
   --  integer.  OP / 2 is 0: "=", 1: "/=", 2: "<", 3: "<=", 4: ">", 5: ">=";
   --  OP is odd if signed.  Return 1 if true, 0 if false, and 2 if the body
   --  has to be called, for its warning (null array or metavalue).
   function Ghdl_Numeric_Std_Compare_Vec_Vec (L : Ghdl_Ptr;
                                              L_Len : Ghdl_Index_Type;
                                              R : Ghdl_Ptr;
                                              R_Len : Ghdl_Index_Type;
                                              Op : Ghdl_I32) return Ghdl_I32;
   function Ghdl_Numeric_Std_Compare_Vec_Int (L : Ghdl_Ptr;
                                              L_Len : Ghdl_Index_Type;
                                              R : Ghdl_I32;
                                              Op : Ghdl_I32) return Ghdl_I32;
   function Ghdl_Numeric_Std_Compare_Int_Vec (L : Ghdl_I32;
                                              R : Ghdl_Ptr;
                                              R_Len : Ghdl_Index_Type;
                                              Op : Ghdl_I32) return Ghdl_I32;

   --  to_integer of an unsigned (OP = 0) or signed (OP = 1) vector.  Return
   --  Int64'First if the body has to be called: null array, metavalue or
   --  value out of range.
   function Ghdl_Numeric_Std_To_Integer
     (A : Ghdl_Ptr; A_Len : Ghdl_Index_Type; Op : Ghdl_I32) return Ghdl_I64;

   --  resize of an unsigned (OP = 0) or signed (OP = 1) vector.
   procedure Ghdl_Numeric_Std_Resize (Res : Ghdl_Str_Len_Ptr;
                                      A : Ghdl_Ptr;
                                      A_Len : Ghdl_Index_Type;
                                      Size : Ghdl_I32;
                                      Op : Ghdl_I32);

   --  to_unsigned (OP = 0) or to_signed (OP = 1).  RES.STR is null if the
   --  value is truncated: the body has to be called, for its warning.
   procedure Ghdl_Numeric_Std_From_Integer (Res : Ghdl_Str_Len_Ptr;
                                            Val : Ghdl_I32;
                                            Size : Ghdl_I32;
                                            Op : Ghdl_I32);

private
   pragma Export (C, Ghdl_Numeric_Std_Compare_Vec_Vec,
                  "__ghdl_numeric_std_compare_vec_vec");
   pragma Export (C, Ghdl_Numeric_Std_Compare_Vec_Int,
                  "__ghdl_numeric_std_compare_vec_int");
   pragma Export (C, Ghdl_Numeric_Std_Compare_Int_Vec,
                  "__ghdl_numeric_std_compare_int_vec");
   pragma Export (C, Ghdl_Numeric_Std_To_Integer,
                  "__ghdl_numeric_std_to_integer");
   pragma Export (C, Ghdl_Numeric_Std_Resize, "__ghdl_numeric_std_resize");
   pragma Export (C, Ghdl_Numeric_Std_From_Integer,
                  "__ghdl_numeric_std_from_integer");
   pragma Export (C, Ghdl_Numeric_Std_Add_Uns,
                  "__ghdl_numeric_std_add_uns");
   pragma Export (C, Ghdl_Numeric_Std_Add_Sgn,
                  "__ghdl_numeric_std_add_sgn");
   pragma Export (C, Ghdl_Numeric_Std_Sub_Uns,
                  "__ghdl_numeric_std_sub_uns");
   pragma Export (C, Ghdl_Numeric_Std_Sub_Sgn,
                  "__ghdl_numeric_std_sub_sgn");
   pragma Export (C, Ghdl_Numeric_Std_Mul_Uns,
                  "__ghdl_numeric_std_mul_uns");
   pragma Export (C, Ghdl_Numeric_Std_Mul_Sgn,
                  "__ghdl_numeric_std_mul_sgn");
   pragma Export (C, Ghdl_Numeric_Std_Div_Uns,
                  "__ghdl_numeric_std_div_uns");
   pragma Export (C, Ghdl_Numeric_Std_Div_Sgn,
                  "__ghdl_numeric_std_div_sgn");
   pragma Export (C, Ghdl_Numeric_Std_Rem_Uns,
                  "__ghdl_numeric_std_rem_uns");
   pragma Export (C, Ghdl_Numeric_Std_Rem_Sgn,
                  "__ghdl_numeric_std_rem_sgn");
   pragma Export (C, Ghdl_Numeric_Std_Mod_Sgn,
                  "__ghdl_numeric_std_mod_sgn");
end Grt.Numeric_Std;
