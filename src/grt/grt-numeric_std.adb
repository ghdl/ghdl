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

with System;
with Ada.Unchecked_Conversion;
with Interfaces; use Interfaces;
with Grt.Processes; use Grt.Processes;
with Grt.Std_Logic_1164; use Grt.Std_Logic_1164;

package body Grt.Numeric_Std is
   function To_Ghdl_Ptr is new Ada.Unchecked_Conversion
     (System.Address, Ghdl_Ptr);

   --  Value of an element, or Meta if it is a metavalue.
   Meta : constant := 2;
   type Bit_Value is range 0 .. Meta;
   To_Bit : constant array (Std_Ulogic) of Bit_Value :=
     ('0' | 'L' => 0, '1' | 'H' => 1, others => Meta);

   function Element (V : Ghdl_E8_Array_Base_Ptr; I : Ghdl_Index_Type)
                    return Bit_Value is
   begin
      return To_Bit (Std_Ulogic'Val (V (I)));
   end Element;
   --  Used for every element of the operands.
   pragma Inline_Always (Element);

   function Has_Metavalue (V : Ghdl_E8_Array_Base_Ptr; Len : Ghdl_Index_Type)
                          return Boolean is
   begin
      for I in 1 .. Len loop
         if Element (V, I - 1) = Meta then
            return True;
         end if;
      end loop;
      return False;
   end Has_Metavalue;

   --  L + R, or L - R (computed as L + not R + 1) if IS_SUB.  The shorter
   --  operand is extended with its sign if IS_SIGNED, else with '0'.
   procedure Add_Sub (Res : Ghdl_Str_Len_Ptr;
                      L : Ghdl_Ptr;
                      L_Len : Ghdl_Index_Type;
                      R : Ghdl_Ptr;
                      R_Len : Ghdl_Index_Type;
                      Is_Signed : Boolean;
                      Is_Sub : Boolean)
   is
      L_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (L);
      R_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (R);
      Len : Ghdl_Index_Type;
      V : Ghdl_E8_Array_Base_Ptr;
      Ptr : System.Address;
      L_Ext, R_Ext : Bit_Value;
      A, B : Bit_Value;
      Sum : Natural;
   begin
      if L_Len = 0 or R_Len = 0 then
         Len := 0;
      else
         Len := Ghdl_Index_Type'Max (L_Len, R_Len);
      end if;
      Ptr := Ghdl_Stack2_Allocate (Len);
      Res.Len := Len;
      Res.Str := To_Ghdl_C_String (Ptr);
      if Len = 0 then
         return;
      end if;
      V := To_Ghdl_E8_Array_Base_Ptr (To_Ghdl_Ptr (Ptr));

      if Has_Metavalue (L_Arr, L_Len) or else Has_Metavalue (R_Arr, R_Len)
      then
         for I in 1 .. Len loop
            V (I - 1) := Std_Ulogic'Pos ('X');
         end loop;
         return;
      end if;

      L_Ext := 0;
      R_Ext := 0;
      if Is_Signed then
         L_Ext := Element (L_Arr, 0);
         R_Ext := Element (R_Arr, 0);
      end if;

      --  From the rightmost element; I is the distance from the right.  Bit 1
      --  of SUM is the carry.
      Sum := (if Is_Sub then 2 else 0);
      for I in 1 .. Len loop
         A := (if I <= L_Len then Element (L_Arr, L_Len - I) else L_Ext);
         B := (if I <= R_Len then Element (R_Arr, R_Len - I) else R_Ext);
         if Is_Sub then
            B := 1 - B;
         end if;
         Sum := Sum / 2 + Natural (A) + Natural (B);
         V (Len - I) := Std_Ulogic'Pos ('0') + Ghdl_E8 (Sum mod 2);
      end loop;
   end Add_Sub;

   procedure Ghdl_Numeric_Std_Add_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Add_Sub (Res, L, L_Len, R, R_Len,
               Is_Signed => False, Is_Sub => False);
   end Ghdl_Numeric_Std_Add_Uns;

   procedure Ghdl_Numeric_Std_Add_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Add_Sub (Res, L, L_Len, R, R_Len,
               Is_Signed => True, Is_Sub => False);
   end Ghdl_Numeric_Std_Add_Sgn;

   procedure Ghdl_Numeric_Std_Sub_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Add_Sub (Res, L, L_Len, R, R_Len,
               Is_Signed => False, Is_Sub => True);
   end Ghdl_Numeric_Std_Sub_Uns;

   procedure Ghdl_Numeric_Std_Sub_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Add_Sub (Res, L, L_Len, R, R_Len,
               Is_Signed => True, Is_Sub => True);
   end Ghdl_Numeric_Std_Sub_Sgn;

   --  Vectors as arrays of 32 bits words, the least significant one first, for
   --  "*", "/", "rem" and "mod".
   type Word_Array is array (Ghdl_Index_Type) of Ghdl_U32;
   type Word_Array_Acc is access Word_Array;
   function To_Word_Array_Acc is new Ada.Unchecked_Conversion
     (System.Address, Word_Array_Acc);

   function Nbr_Words (Len : Ghdl_Index_Type) return Ghdl_Index_Type is
   begin
      return (Len + 31) / 32;
   end Nbr_Words;

   --  Allocate NBR words set to 0.
   function New_Words (Nbr : Ghdl_Index_Type) return Word_Array_Acc
   is
      Res : constant Word_Array_Acc :=
        To_Word_Array_Acc (Ghdl_Stack2_Allocate (Nbr * 4));
   begin
      for I in 1 .. Nbr loop
         Res (I - 1) := 0;
      end loop;
      return Res;
   end New_Words;

   --  Two's complement of the NBR words of W.
   procedure Negate (W : Word_Array_Acc; Nbr : Ghdl_Index_Type)
   is
      Carry : Ghdl_U32 := 1;
   begin
      for I in 1 .. Nbr loop
         W (I - 1) := (not W (I - 1)) + Carry;
         if W (I - 1) /= 0 then
            Carry := 0;
         end if;
      end loop;
   end Negate;

   --  Value of the LEN elements of V, which have no metavalue.  If IS_SIGNED,
   --  return the absolute value and set NEG if V is negative.
   procedure Load (V : Ghdl_E8_Array_Base_Ptr;
                   Len : Ghdl_Index_Type;
                   Is_Signed : Boolean;
                   W : out Word_Array_Acc;
                   Neg : out Boolean)
   is
      Nbr : constant Ghdl_Index_Type := Nbr_Words (Len);
   begin
      W := New_Words (Nbr);
      --  One word at a time, from its most significant bit.  V (I) is '0',
      --  '1', 'L' or 'H': its value is its lowest bit.
      for J in 1 .. Nbr loop
         declare
            Last : constant Ghdl_Index_Type := Len - (J - 1) * 32;
            Word : Ghdl_U32 := 0;
         begin
            for I in Last - Ghdl_Index_Type'Min (Last, 32) .. Last - 1 loop
               Word := Shift_Left (Word, 1) or Ghdl_U32 (V (I) and 1);
            end loop;
            W (J - 1) := Word;
         end;
      end loop;

      Neg := Is_Signed and then Element (V, 0) = 1;
      if Neg then
         Negate (W, Nbr);
         if Len mod 32 /= 0 then
            W (Nbr - 1) := W (Nbr - 1)
              and (Shift_Left (Ghdl_U32'(1), Natural (Len mod 32)) - 1);
         end if;
      end if;
   end Load;

   --  Set the LEN elements of V from the words of W.
   procedure Store (V : Ghdl_E8_Array_Base_Ptr;
                    Len : Ghdl_Index_Type;
                    W : Word_Array_Acc) is
   begin
      for J in 1 .. Nbr_Words (Len) loop
         declare
            Last : constant Ghdl_Index_Type := Len - (J - 1) * 32;
            Word : Ghdl_U32 := W (J - 1);
         begin
            for I in reverse Last - Ghdl_Index_Type'Min (Last, 32) .. Last - 1
            loop
               V (I) := Std_Ulogic'Pos ('0') + Ghdl_E8 (Word and 1);
               Word := Shift_Right (Word, 1);
            end loop;
         end;
      end loop;
   end Store;

   --  Allocate the result, of length LEN.  V is null if LEN is 0.
   procedure Allocate_Result (Res : Ghdl_Str_Len_Ptr;
                              Len : Ghdl_Index_Type;
                              V : out Ghdl_E8_Array_Base_Ptr)
   is
      Ptr : constant System.Address := Ghdl_Stack2_Allocate (Len);
   begin
      Res.Len := Len;
      Res.Str := To_Ghdl_C_String (Ptr);
      if Len = 0 then
         V := null;
      else
         V := To_Ghdl_E8_Array_Base_Ptr (To_Ghdl_Ptr (Ptr));
      end if;
   end Allocate_Result;

   procedure Set_Unknown (V : Ghdl_E8_Array_Base_Ptr;
                          Len : Ghdl_Index_Type) is
   begin
      for I in 1 .. Len loop
         V (I - 1) := Std_Ulogic'Pos ('X');
      end loop;
   end Set_Unknown;

   procedure Multiply (Res : Ghdl_Str_Len_Ptr;
                       L : Ghdl_Ptr;
                       L_Len : Ghdl_Index_Type;
                       R : Ghdl_Ptr;
                       R_Len : Ghdl_Index_Type;
                       Is_Signed : Boolean)
   is
      L_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (L);
      R_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (R);
      Len, L_Nbr, R_Nbr, Nbr : Ghdl_Index_Type;
      V : Ghdl_E8_Array_Base_Ptr;
      Lw, Rw, Pw : Word_Array_Acc;
      L_Neg, R_Neg : Boolean;
      Acc : Ghdl_U64;
   begin
      if L_Len = 0 or R_Len = 0 then
         Len := 0;
      else
         Len := L_Len + R_Len;
      end if;
      Allocate_Result (Res, Len, V);
      if Len = 0 then
         return;
      end if;

      if Has_Metavalue (L_Arr, L_Len) or else Has_Metavalue (R_Arr, R_Len)
      then
         Set_Unknown (V, Len);
         return;
      end if;

      Load (L_Arr, L_Len, Is_Signed, Lw, L_Neg);
      Load (R_Arr, R_Len, Is_Signed, Rw, R_Neg);
      L_Nbr := Nbr_Words (L_Len);
      R_Nbr := Nbr_Words (R_Len);
      Nbr := L_Nbr + R_Nbr;
      Pw := New_Words (Nbr);
      for I in 1 .. L_Nbr loop
         Acc := 0;
         for J in 1 .. R_Nbr loop
            Acc := Acc + Ghdl_U64 (Lw (I - 1)) * Ghdl_U64 (Rw (J - 1))
              + Ghdl_U64 (Pw (I + J - 2));
            Pw (I + J - 2) := Ghdl_U32 (Acc and 16#ffff_ffff#);
            Acc := Shift_Right (Acc, 32);
         end loop;
         Pw (I + R_Nbr - 1) := Ghdl_U32 (Acc);
      end loop;

      if L_Neg /= R_Neg then
         Negate (Pw, Nbr);
      end if;
      Store (V, Len, Pw);
   end Multiply;

   procedure Ghdl_Numeric_Std_Mul_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Multiply (Res, L, L_Len, R, R_Len, Is_Signed => False);
   end Ghdl_Numeric_Std_Mul_Uns;

   procedure Ghdl_Numeric_Std_Mul_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Multiply (Res, L, L_Len, R, R_Len, Is_Signed => True);
   end Ghdl_Numeric_Std_Mul_Sgn;

   function Is_Zero (W : Word_Array_Acc; Nbr : Ghdl_Index_Type)
                    return Boolean is
   begin
      for I in 1 .. Nbr loop
         if W (I - 1) /= 0 then
            return False;
         end if;
      end loop;
      return True;
   end Is_Zero;

   --  True if the NBR words of L are greater or equal to those of R.
   function Is_Ge (L, R : Word_Array_Acc; Nbr : Ghdl_Index_Type)
                  return Boolean is
   begin
      for I in reverse 1 .. Nbr loop
         if L (I - 1) /= R (I - 1) then
            return L (I - 1) > R (I - 1);
         end if;
      end loop;
      return True;
   end Is_Ge;

   --  RES := L - R, on NBR words.  RES may be L or R.
   procedure Subtract (Res, L, R : Word_Array_Acc; Nbr : Ghdl_Index_Type)
   is
      Acc : Ghdl_U64;
      Borrow : Ghdl_U64 := 0;
   begin
      for I in 1 .. Nbr loop
         Acc := Ghdl_U64 (L (I - 1)) - Ghdl_U64 (R (I - 1)) - Borrow;
         Res (I - 1) := Ghdl_U32 (Acc and 16#ffff_ffff#);
         Borrow := Shift_Right (Acc, 63);
      end loop;
   end Subtract;

   --  Set Q to NUM / DENOM and M to NUM rem DENOM, DENOM not being 0.  NUM
   --  and Q have NUM_LEN bits, DENOM and M have NBR words, and NBR is large
   --  enough for both operands and one more bit.
   procedure Divide_Words (Num : Word_Array_Acc;
                           Num_Len : Ghdl_Index_Type;
                           Denom : Word_Array_Acc;
                           Nbr : Ghdl_Index_Type;
                           Q : Word_Array_Acc;
                           M : Word_Array_Acc) is
   begin
      --  One bit at a time, from the most significant one of NUM.
      for I in reverse 0 .. Integer (Num_Len) - 1 loop
         declare
            Pos : constant Ghdl_Index_Type := Ghdl_Index_Type (I);
            Bit : constant Ghdl_U32 :=
              Shift_Right (Num (Pos / 32), Natural (Pos mod 32)) and 1;
            Carry : Ghdl_U32 := Bit;
            Next : Ghdl_U32;
         begin
            --  M := 2 * M + BIT
            for J in 1 .. Nbr loop
               Next := Shift_Right (M (J - 1), 31);
               M (J - 1) := Shift_Left (M (J - 1), 1) or Carry;
               Carry := Next;
            end loop;

            if Is_Ge (M, Denom, Nbr) then
               Subtract (M, M, Denom, Nbr);
               Q (Pos / 32) := Q (Pos / 32)
                 or Shift_Left (Ghdl_U32'(1), Natural (Pos mod 32));
            end if;
         end;
      end loop;
   end Divide_Words;

   type Division_Kind is (Quotient, Remainder, Modulus);

   procedure Divide (Res : Ghdl_Str_Len_Ptr;
                     L : Ghdl_Ptr;
                     L_Len : Ghdl_Index_Type;
                     R : Ghdl_Ptr;
                     R_Len : Ghdl_Index_Type;
                     Kind : Division_Kind;
                     Is_Signed : Boolean)
   is
      L_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (L);
      R_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (R);
      Len, Nbr : Ghdl_Index_Type;
      V : Ghdl_E8_Array_Base_Ptr;
      Lw, Rw, Lx, Rx, Q, M : Word_Array_Acc;
      L_Neg, R_Neg : Boolean;

      --  Extend the words of W, of a value of LEN bits, to NBR words.
      function Extend (W : Word_Array_Acc; Len : Ghdl_Index_Type)
                      return Word_Array_Acc
      is
         E : constant Word_Array_Acc := New_Words (Nbr);
      begin
         for I in 1 .. Nbr_Words (Len) loop
            E (I - 1) := W (I - 1);
         end loop;
         return E;
      end Extend;
   begin
      if L_Len = 0 or R_Len = 0 then
         Len := 0;
      elsif Kind = Quotient then
         Len := L_Len;
      else
         Len := R_Len;
      end if;
      Allocate_Result (Res, Len, V);
      if Len = 0 then
         return;
      end if;

      if Has_Metavalue (L_Arr, L_Len) or else Has_Metavalue (R_Arr, R_Len)
      then
         Set_Unknown (V, Len);
         return;
      end if;

      Load (L_Arr, L_Len, Is_Signed, Lw, L_Neg);
      Load (R_Arr, R_Len, Is_Signed, Rw, R_Neg);
      if Is_Zero (Rw, Nbr_Words (R_Len)) then
         Res.Str := null;
         return;
      end if;

      --  Divide_Words needs one more bit than the operands.
      if L_Len <= 64 and R_Len <= 64 then
         Nbr := Nbr_Words (Ghdl_Index_Type'Max (L_Len, R_Len));
      else
         Nbr := Nbr_Words (Ghdl_Index_Type'Max (L_Len, R_Len) + 1);
      end if;
      Lx := Extend (Lw, L_Len);
      Rx := Extend (Rw, R_Len);
      Q := New_Words (Nbr);
      M := New_Words (Nbr);
      if Nbr <= 2 then
         --  Operands of at most 64 bits.
         declare
            function Value (W : Word_Array_Acc) return Ghdl_U64 is
            begin
               if Nbr = 1 then
                  return Ghdl_U64 (W (0));
               else
                  return Ghdl_U64 (W (0)) or Shift_Left (Ghdl_U64 (W (1)), 32);
               end if;
            end Value;

            procedure Set (W : Word_Array_Acc; Val : Ghdl_U64) is
            begin
               W (0) := Ghdl_U32 (Val and 16#ffff_ffff#);
               if Nbr = 2 then
                  W (1) := Ghdl_U32 (Shift_Right (Val, 32));
               end if;
            end Set;

            Num : constant Ghdl_U64 := Value (Lx);
            Denom : constant Ghdl_U64 := Value (Rx);
         begin
            Set (Q, Num / Denom);
            Set (M, Num mod Denom);
         end;
      else
         Divide_Words (Lx, L_Len, Rx, Nbr, Q, M);
      end if;

      case Kind is
         when Quotient =>
            if L_Neg /= R_Neg then
               Negate (Q, Nbr);
            end if;
            Store (V, Len, Q);
         when Remainder =>
            if L_Neg then
               Negate (M, Nbr);
            end if;
            Store (V, Len, M);
         when Modulus =>
            --  As in the body, the sign of L is here the one of its leftmost
            --  element only if it is '1' (not 'H').
            L_Neg := Std_Ulogic'Val (L_Arr (0)) = '1';
            if R_Neg and L_Neg then
               Negate (M, Nbr);
            elsif not Is_Zero (M, Nbr) then
               if R_Neg then
                  Subtract (M, M, Rx, Nbr);
               elsif L_Neg then
                  Subtract (M, Rx, M, Nbr);
               end if;
            end if;
            Store (V, Len, M);
      end case;
   end Divide;

   procedure Ghdl_Numeric_Std_Div_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Divide (Res, L, L_Len, R, R_Len, Quotient, Is_Signed => False);
   end Ghdl_Numeric_Std_Div_Uns;

   procedure Ghdl_Numeric_Std_Div_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Divide (Res, L, L_Len, R, R_Len, Quotient, Is_Signed => True);
   end Ghdl_Numeric_Std_Div_Sgn;

   procedure Ghdl_Numeric_Std_Rem_Uns (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Divide (Res, L, L_Len, R, R_Len, Remainder, Is_Signed => False);
   end Ghdl_Numeric_Std_Rem_Uns;

   procedure Ghdl_Numeric_Std_Rem_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Divide (Res, L, L_Len, R, R_Len, Remainder, Is_Signed => True);
   end Ghdl_Numeric_Std_Rem_Sgn;

   procedure Ghdl_Numeric_Std_Mod_Sgn (Res : Ghdl_Str_Len_Ptr;
                                       L : Ghdl_Ptr;
                                       L_Len : Ghdl_Index_Type;
                                       R : Ghdl_Ptr;
                                       R_Len : Ghdl_Index_Type) is
   begin
      Divide (Res, L, L_Len, R, R_Len, Modulus, Is_Signed => True);
   end Ghdl_Numeric_Std_Mod_Sgn;

   function To_Unsigned_64 is new Ada.Unchecked_Conversion
     (Ghdl_I64, Unsigned_64);

   --  An operand of a comparison: a vector, or the integer INT if IS_INT.
   type Operand is record
      Is_Int : Boolean;
      Vec : Ghdl_E8_Array_Base_Ptr;
      Len : Ghdl_Index_Type;
      Int : Ghdl_I32;
   end record;

   function Vector_Operand (V : Ghdl_Ptr; Len : Ghdl_Index_Type)
                           return Operand is
   begin
      return (False, To_Ghdl_E8_Array_Base_Ptr (V), Len, 0);
   end Vector_Operand;

   function Int_Operand (V : Ghdl_I32) return Operand is
   begin
      return (True, null, 32, V);
   end Int_Operand;

   --  The bit of OPD at distance I from the right, extended on the left.
   function Operand_Bit (Opd : Operand; I : Ghdl_Index_Type;
                         Is_Signed : Boolean) return Bit_Value
   is
      J : constant Ghdl_Index_Type := Ghdl_Index_Type'Min (I, Opd.Len - 1);
   begin
      if I >= Opd.Len and not Is_Signed then
         return 0;
      end if;
      if Opd.Is_Int then
         --  Two's complement; J is at most 31.
         return Bit_Value
           (Shift_Right (To_Unsigned_64 (Ghdl_I64 (Opd.Int)), Natural (J))
              and 1);
      else
         return Element (Opd.Vec, Opd.Len - 1 - J);
      end if;
   end Operand_Bit;

   function Compare (L, R : Operand; Op : Ghdl_I32) return Ghdl_I32
   is
      Is_Signed : constant Boolean := Op mod 2 = 1;
      Len : constant Ghdl_Index_Type := Ghdl_Index_Type'Max (L.Len, R.Len);
      A, B : Bit_Value;
      Cmp : Integer;
      Res : Boolean;
   begin
      if L.Len = 0 or R.Len = 0 then
         return 2;
      end if;
      if (not L.Is_Int and then Has_Metavalue (L.Vec, L.Len))
        or else (not R.Is_Int and then Has_Metavalue (R.Vec, R.Len))
      then
         return 2;
      end if;

      Cmp := 0;
      for I in reverse 1 .. Len loop
         A := Operand_Bit (L, I - 1, Is_Signed);
         B := Operand_Bit (R, I - 1, Is_Signed);
         if A /= B then
            Cmp := (if A < B then -1 else 1);
            --  The leftmost bit is the sign.
            if Is_Signed and I = Len then
               Cmp := -Cmp;
            end if;
            exit;
         end if;
      end loop;

      case Op / 2 is
         when 0 =>
            Res := Cmp = 0;
         when 1 =>
            Res := Cmp /= 0;
         when 2 =>
            Res := Cmp < 0;
         when 3 =>
            Res := Cmp <= 0;
         when 4 =>
            Res := Cmp > 0;
         when others =>
            Res := Cmp >= 0;
      end case;
      return Boolean'Pos (Res);
   end Compare;

   function Ghdl_Numeric_Std_Compare_Vec_Vec (L : Ghdl_Ptr;
                                              L_Len : Ghdl_Index_Type;
                                              R : Ghdl_Ptr;
                                              R_Len : Ghdl_Index_Type;
                                              Op : Ghdl_I32) return Ghdl_I32 is
   begin
      return Compare (Vector_Operand (L, L_Len), Vector_Operand (R, R_Len),
                      Op);
   end Ghdl_Numeric_Std_Compare_Vec_Vec;

   function Ghdl_Numeric_Std_Compare_Vec_Int (L : Ghdl_Ptr;
                                              L_Len : Ghdl_Index_Type;
                                              R : Ghdl_I32;
                                              Op : Ghdl_I32) return Ghdl_I32 is
   begin
      return Compare (Vector_Operand (L, L_Len), Int_Operand (R), Op);
   end Ghdl_Numeric_Std_Compare_Vec_Int;

   function Ghdl_Numeric_Std_Compare_Int_Vec (L : Ghdl_I32;
                                              R : Ghdl_Ptr;
                                              R_Len : Ghdl_Index_Type;
                                              Op : Ghdl_I32) return Ghdl_I32 is
   begin
      return Compare (Int_Operand (L), Vector_Operand (R, R_Len), Op);
   end Ghdl_Numeric_Std_Compare_Int_Vec;

   function Ghdl_Numeric_Std_To_Integer
     (A : Ghdl_Ptr; A_Len : Ghdl_Index_Type; Op : Ghdl_I32) return Ghdl_I64
   is
      Arr : constant Ghdl_E8_Array_Base_Ptr := To_Ghdl_E8_Array_Base_Ptr (A);
      Max : constant Ghdl_I64 := Ghdl_I64 (Ghdl_I32'Last);
      Res : Ghdl_I64;
      Sign, B : Bit_Value;
   begin
      if A_Len = 0 or else Has_Metavalue (Arr, A_Len) then
         return Ghdl_I64'First;
      end if;
      Sign := (if Op = 1 then Element (Arr, 0) else 0);
      --  For -1 on one bit the body warns about a truncation.
      if Sign = 1 and A_Len = 1 then
         return Ghdl_I64'First;
      end if;
      --  For a negative value, compute -(A + 1), which is not A.
      Res := 0;
      for I in 1 .. A_Len loop
         B := Element (Arr, I - 1);
         Res := Res * 2 + (if B = Sign then 0 else 1);
         if Res > Max then
            return Ghdl_I64'First;
         end if;
      end loop;
      return (if Sign = 1 then -Res - 1 else Res);
   end Ghdl_Numeric_Std_To_Integer;

   --  Allocate a result of LEN elements.
   function Allocate_Vector (Res : Ghdl_Str_Len_Ptr; Len : Ghdl_Index_Type)
                            return Ghdl_E8_Array_Base_Ptr
   is
      Ptr : constant System.Address := Ghdl_Stack2_Allocate (Len);
   begin
      Res.Len := Len;
      Res.Str := To_Ghdl_C_String (Ptr);
      return To_Ghdl_E8_Array_Base_Ptr (To_Ghdl_Ptr (Ptr));
   end Allocate_Vector;

   procedure Ghdl_Numeric_Std_Resize (Res : Ghdl_Str_Len_Ptr;
                                      A : Ghdl_Ptr;
                                      A_Len : Ghdl_Index_Type;
                                      Size : Ghdl_I32;
                                      Op : Ghdl_I32)
   is
      Arr : constant Ghdl_E8_Array_Base_Ptr := To_Ghdl_E8_Array_Base_Ptr (A);
      Len : constant Ghdl_Index_Type := Ghdl_Index_Type (Size);
      V : constant Ghdl_E8_Array_Base_Ptr := Allocate_Vector (Res, Len);
      Ext : Ghdl_E8;
      --  Number of elements copied from the right of A.
      Nbr : Ghdl_Index_Type;
   begin
      if Len = 0 then
         return;
      end if;
      Ext := Std_Ulogic'Pos ('0');
      Nbr := Ghdl_Index_Type'Min (A_Len, Len);
      if Op = 1 and A_Len > 0 then
         --  The sign is kept, also when truncating.
         Ext := Arr (0);
         Nbr := Nbr - 1;
      end if;
      for I in 1 .. Len - Nbr loop
         V (I - 1) := Ext;
      end loop;
      for I in 1 .. Nbr loop
         V (Len - I) := Arr (A_Len - I);
      end loop;
   end Ghdl_Numeric_Std_Resize;

   procedure Ghdl_Numeric_Std_From_Integer (Res : Ghdl_Str_Len_Ptr;
                                            Val : Ghdl_I32;
                                            Size : Ghdl_I32;
                                            Op : Ghdl_I32)
   is
      Len : constant Ghdl_Index_Type := Ghdl_Index_Type (Size);
      V : Ghdl_E8_Array_Base_Ptr;
      Invert : constant Boolean := Val < 0;
      Rest : Ghdl_I32;
      B : Boolean;
   begin
      --  The bits of a negative value are those of -(VAL + 1), inverted.
      Rest := (if Invert then -(Val + 1) else Val);
      if Len > 0 and Len < 32 then
         --  Signed values need a sign bit.
         if Shift_Right (To_Unsigned_64 (Ghdl_I64 (Rest)),
                         Natural (Len) - Natural (Op)) /= 0
         then
            Res.Str := null;
            return;
         end if;
      end if;
      V := Allocate_Vector (Res, Len);
      for I in 1 .. Len loop
         B := (Rest mod 2 = 1) xor Invert;
         V (Len - I) := Std_Ulogic'Pos ('0') + Boolean'Pos (B);
         Rest := Rest / 2;
      end loop;
   end Ghdl_Numeric_Std_From_Integer;
end Grt.Numeric_Std;
