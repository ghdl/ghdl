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
end Grt.Numeric_Std;
