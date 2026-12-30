--  GHDL Run Time (GRT) std_logic_1664 subprograms.
--  Copyright (C) 2014 Tristan Gingold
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

with Ada.Unchecked_Conversion;
with System;
with Grt.Processes; use Grt.Processes;
with Grt.Vhdl_Types; use Grt.Vhdl_Types;
with Grt.Lib;
with Grt.Errors; use Grt.Errors;
with Grt.Severity; use Grt.Severity;

package body Grt.Std_Logic_1164 is
   Assert_DC_Msg : constant String :=
     "STD_LOGIC_1164: '-' operand for matching ordering operator";

   Filename : constant String := "std_logic_1164.vhdl" & NUL;
   Loc : aliased constant Ghdl_Location :=
     (Filename => To_Ghdl_C_String (Filename'Address),
      Line => 58,
      Col => 3);

   procedure Assert_Not_Match
   is
      use Grt.Lib;
   begin
      Ghdl_Ieee_Assert_Failed
        (To_Std_String_Basep (Assert_DC_Msg'Address),
         Assert_DC_Msg'Length,
         Error_Severity,
         To_Ghdl_Location_Ptr (Loc'Address));
   end Assert_Not_Match;

   function Ghdl_Std_Ulogic_Match_Eq (L, R : Ghdl_E8) return Ghdl_E8
   is
      Left : constant Std_Ulogic := Std_Ulogic'Val (L);
      Right : constant Std_Ulogic := Std_Ulogic'Val (R);
   begin
      return Std_Ulogic'Pos (Match_Eq_Table (Left, Right));
   end Ghdl_Std_Ulogic_Match_Eq;

   function Ghdl_Std_Ulogic_Match_Ne (L, R : Ghdl_E8) return Ghdl_E8
   is
      Left : constant Std_Ulogic := Std_Ulogic'Val (L);
      Right : constant Std_Ulogic := Std_Ulogic'Val (R);
   begin
      return Std_Ulogic'Pos (Not_Table (Match_Eq_Table (Left, Right)));
   end Ghdl_Std_Ulogic_Match_Ne;

   function Ghdl_Std_Ulogic_Match_Lt (L, R : Ghdl_E8) return Ghdl_E8
   is
      Left : constant Std_Ulogic := Std_Ulogic'Val (L);
      Right : constant Std_Ulogic := Std_Ulogic'Val (R);
   begin
      if Left = '-' or Right = '-' then
         Assert_Not_Match;
      end if;
      return Std_Ulogic'Pos (Match_Lt_Table (Left, Right));
   end Ghdl_Std_Ulogic_Match_Lt;

   function Ghdl_Std_Ulogic_Match_Le (L, R : Ghdl_E8) return Ghdl_E8
   is
      Left : constant Std_Ulogic := Std_Ulogic'Val (L);
      Right : constant Std_Ulogic := Std_Ulogic'Val (R);
   begin
      if Left = '-' or Right = '-' then
         Assert_Not_Match;
      end if;
      return Std_Ulogic'Pos (Or_Table (Match_Lt_Table (Left, Right),
                                       Match_Eq_Table (Left, Right)));
   end Ghdl_Std_Ulogic_Match_Le;

   function Ghdl_Std_Ulogic_Match_Ge (L, R : Ghdl_E8) return Ghdl_E8
   is
      Lt : constant Ghdl_E8 := Ghdl_Std_Ulogic_Match_Lt(L, R);
   begin
      return Std_Ulogic'Pos (Not_Table (Std_Ulogic'Val(Lt))) ;
   end Ghdl_Std_Ulogic_Match_Ge;

   function Ghdl_Std_Ulogic_Match_Gt (L, R : Ghdl_E8) return Ghdl_E8
   is
      Le : constant Ghdl_E8 := Ghdl_Std_Ulogic_Match_Le(L, R);
   begin
      return Std_Ulogic'Pos (Not_Table (Std_Ulogic'Val(Le))) ;
   end Ghdl_Std_Ulogic_Match_Gt;

   Assert_Arr_Msg : constant String :=
     "parameters of '?=' array operator are not of the same length";

   function Ghdl_Std_Ulogic_Array_Match_Eq (L : Ghdl_Ptr;
                                            L_Len : Ghdl_Index_Type;
                                            R : Ghdl_Ptr;
                                            R_Len : Ghdl_Index_Type)
                                           return Ghdl_I32
   is
      use Grt.Lib;
      L_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (L);
      R_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (R);
      Res : Std_Ulogic := '1';
   begin
      if L_Len /= R_Len then
         Ghdl_Ieee_Assert_Failed
           (To_Std_String_Basep (Assert_Arr_Msg'Address),
            Assert_Arr_Msg'Length,
            Error_Severity,
            To_Ghdl_Location_Ptr (Loc'Address));
         return Std_Ulogic'Pos ('0');
      end if;

      for I in 1 .. L_Len loop
         declare
            Le : constant Std_Ulogic := Std_Ulogic'Val (L_Arr (I - 1));
            Re : constant Std_Ulogic := Std_Ulogic'Val (R_Arr (I - 1));
         begin
            Res := And_Table (Res, Match_Eq_Table (Le, Re));
         end;
      end loop;
      return Std_Ulogic'Pos (Res);
   end Ghdl_Std_Ulogic_Array_Match_Eq;

   function Ghdl_Std_Ulogic_Array_Match_Ne (L : Ghdl_Ptr;
                                            L_Len : Ghdl_Index_Type;
                                            R : Ghdl_Ptr;
                                            R_Len : Ghdl_Index_Type)
                                           return Ghdl_I32 is
   begin
      return Std_Ulogic'Pos
        (Not_Table (Std_Ulogic'Val
                      (Ghdl_Std_Ulogic_Array_Match_Eq (L, L_Len, R, R_Len))));
   end Ghdl_Std_Ulogic_Array_Match_Ne;

   --  Allocate a result of LEN elements on the secondary stack.
   function Allocate_Result (Res : Ghdl_Str_Len_Ptr; Len : Ghdl_Index_Type)
                            return Ghdl_E8_Array_Base_Ptr
   is
      function To_Ghdl_Ptr is new Ada.Unchecked_Conversion
        (System.Address, Ghdl_Ptr);
      Ptr : constant System.Address := Ghdl_Stack2_Allocate (Len);
   begin
      Res.Len := Len;
      Res.Str := To_Ghdl_C_String (Ptr);
      return To_Ghdl_E8_Array_Base_Ptr (To_Ghdl_Ptr (Ptr));
   end Allocate_Result;

   function Logic (L, R : Std_Ulogic; Op : Ghdl_I32) return Std_Ulogic
   is
      Res : Std_Ulogic;
   begin
      case Op / 2 is
         when 0 =>
            Res := And_Table (L, R);
         when 1 =>
            Res := Or_Table (L, R);
         when others =>
            Res := Xor_Table (L, R);
      end case;
      --  Odd operations are negated.
      if Op mod 2 = 1 then
         Res := Not_Table (Res);
      end if;
      return Res;
   end Logic;

   --  The tables of to_x01, to_x01z and to_ux01.
   X01_Table : constant array (Std_Ulogic) of Std_Ulogic :=
     ('0' | 'L' => '0', '1' | 'H' => '1', others => 'X');
   X01Z_Table : constant array (Std_Ulogic) of Std_Ulogic :=
     ('0' | 'L' => '0', '1' | 'H' => '1', 'Z' => 'Z', others => 'X');
   UX01_Table : constant array (Std_Ulogic) of Std_Ulogic :=
     ('U' => 'U', '0' | 'L' => '0', '1' | 'H' => '1', others => 'X');

   function Map (A : Std_Ulogic; Op : Ghdl_I32) return Std_Ulogic is
   begin
      case Op is
         when 0 =>
            return Not_Table (A);
         when 1 =>
            return X01_Table (A);
         when 2 =>
            return X01Z_Table (A);
         when others =>
            return UX01_Table (A);
      end case;
   end Map;

   procedure Ghdl_Std_Logic_Vector_Logic (Res : Ghdl_Str_Len_Ptr;
                                          L : Ghdl_Ptr;
                                          L_Len : Ghdl_Index_Type;
                                          R : Ghdl_Ptr;
                                          R_Len : Ghdl_Index_Type;
                                          Op : Ghdl_I32)
   is
      L_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (L);
      R_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (R);
      V : Ghdl_E8_Array_Base_Ptr;
   begin
      if L_Len /= R_Len then
         Res.Str := null;
         return;
      end if;
      V := Allocate_Result (Res, L_Len);
      for I in 1 .. L_Len loop
         V (I - 1) := Std_Ulogic'Pos
           (Logic (Std_Ulogic'Val (L_Arr (I - 1)),
                   Std_Ulogic'Val (R_Arr (I - 1)), Op));
      end loop;
   end Ghdl_Std_Logic_Vector_Logic;

   procedure Ghdl_Std_Logic_Vector_Map (Res : Ghdl_Str_Len_Ptr;
                                        A : Ghdl_Ptr;
                                        A_Len : Ghdl_Index_Type;
                                        Op : Ghdl_I32)
   is
      A_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (A);
      V : constant Ghdl_E8_Array_Base_Ptr := Allocate_Result (Res, A_Len);
   begin
      for I in 1 .. A_Len loop
         V (I - 1) := Std_Ulogic'Pos
           (Map (Std_Ulogic'Val (A_Arr (I - 1)), Op));
      end loop;
   end Ghdl_Std_Logic_Vector_Map;

   function Ghdl_Std_Logic_Scalar_Logic (L, R : Ghdl_I32; Op : Ghdl_I32)
                                        return Ghdl_I32 is
   begin
      if Op = 6 then
         case X01_Table (Std_Ulogic'Val (L)) is
            when '0' =>
               return Std_Ulogic'Pos ('0');
            when '1' =>
               return Std_Ulogic'Pos ('1');
            when others =>
               return R;
         end case;
      end if;
      return Std_Ulogic'Pos
        (Logic (Std_Ulogic'Val (L), Std_Ulogic'Val (R), Op));
   end Ghdl_Std_Logic_Scalar_Logic;

   function Ghdl_Std_Logic_Scalar_Map (A : Ghdl_I32; Op : Ghdl_I32)
                                      return Ghdl_I32 is
   begin
      return Std_Ulogic'Pos (Map (Std_Ulogic'Val (A), Op));
   end Ghdl_Std_Logic_Scalar_Map;

   procedure Ghdl_Std_Logic_Vector_To_01 (Res : Ghdl_Str_Len_Ptr;
                                          A : Ghdl_Ptr;
                                          A_Len : Ghdl_Index_Type;
                                          Xmap : Ghdl_I32;
                                          Op : Ghdl_I32)
   is
      A_Arr : constant Ghdl_E8_Array_Base_Ptr :=
        To_Ghdl_E8_Array_Base_Ptr (A);
      V : Ghdl_E8_Array_Base_Ptr;
      Bad : Boolean;
      E : Std_Ulogic;
   begin
      if A_Len = 0 and Op = 1 then
         Res.Str := null;
         return;
      end if;
      V := Allocate_Result (Res, A_Len);
      Bad := False;
      for I in 1 .. A_Len loop
         E := X01_Table (Std_Ulogic'Val (A_Arr (I - 1)));
         Bad := Bad or E = 'X';
         V (I - 1) := Std_Ulogic'Pos (E);
      end loop;
      if Bad then
         for I in 1 .. A_Len loop
            V (I - 1) := Ghdl_E8 (Xmap);
         end loop;
      end if;
   end Ghdl_Std_Logic_Vector_To_01;

   function Ghdl_Std_Logic_Edge
     (Sig : Ghdl_Signal_Ptr; Val : Ghdl_I32; Op : Ghdl_I32) return Ghdl_I32
   is
      New_Val : constant Std_Ulogic := (if Op = 0 then '1' else '0');
      Old_Val : constant Std_Ulogic := (if Op = 0 then '0' else '1');
   begin
      return Boolean'Pos
        (Sig.Event
           and then X01_Table (Std_Ulogic'Val (Val)) = New_Val
           and then X01_Table (Std_Ulogic'Val (Sig.Last_Value.E8)) = Old_Val);
   end Ghdl_Std_Logic_Edge;
end Grt.Std_Logic_1164;
