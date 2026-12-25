--  Simple logic utilities for ieee.std_logic
--  Copyright (C) 2019 Tristan Gingold
--
--  This file is part of GHDL.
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

with Types; use Types;

with Elab.Memtype; use Elab.Memtype;
with Elab.Vhdl_Objtypes; use Elab.Vhdl_Objtypes;
with Elab.Vhdl_Context; use Elab.Vhdl_Context;

with Synth.Ieee.Std_Logic_1164; use Synth.Ieee.Std_Logic_1164;

with Vhdl.Nodes; use Vhdl.Nodes;

package Synth.Ieee.Utils is
   subtype Sl_01 is Std_Ulogic range '0' .. '1';
   subtype Sl_X01 is Std_Ulogic range 'X' .. '1';

   type Carry_Array is array (Sl_01, Sl_01, Sl_01) of Sl_01;
   Compute_Carry : constant Carry_Array :=
     ('0' => ('0' => ('0' => '0', '1' => '0'),
              '1' => ('0' => '0', '1' => '1')),
      '1' => ('0' => ('0' => '0', '1' => '1'),
              '1' => ('0' => '1', '1' => '1')));
   Compute_Sum : constant Carry_Array :=
     ('0' => ('0' => ('0' => '0', '1' => '1'),
              '1' => ('0' => '1', '1' => '0')),
      '1' => ('0' => ('0' => '1', '1' => '0'),
              '1' => ('0' => '0', '1' => '1')));

   type Sl_To_X01_Array is array (Std_Ulogic) of Sl_X01;
   Sl_To_X01 : constant Sl_To_X01_Array :=
     ('0' | 'L' => '0', '1' | 'H' => '1', others => 'X');

   type Sl_To_01_Array is array (Std_Ulogic) of Sl_01;
   Sl_To_01 : constant Sl_To_X01_Array :=
     ('1' | 'H' => '1', others => '0');

   type Uns_To_01_Array is array (Uns64 range 0 .. 1) of Sl_X01;
   Uns_To_01 : constant Uns_To_01_Array := (0 => '0', 1 => '1');

   --  True if V has a non-logic value (U/X/Z/W/-).
   function Has_X (V : Memtyp) return Boolean;

   --  Note: SRC = DST is allowed.
   procedure Neg_Vec (Src : Memory_Ptr; Dst : Memory_Ptr; Len : Uns32);

   --  Function to create the result vector type (from LEN) to most numerical
   --  operations.
   function Create_Res_Type (Otyp : Type_Acc; Len : Uns32) return Type_Acc;

   --  Number of bits needed to represent V.  Same as the functions declared in
   --  the body of numeric_std.
   function Unsigned_Num_Bits (V : Uns64) return Uns32;
   function Signed_Num_Bits (V : Int64) return Uns32;

   --  Function to create a null result.
   function Null_Res (Arr_Typ : Type_Acc) return Memtyp;

   procedure Report_Division_By_Zero (Inst : Synth_Instance_Acc;
                                      Loc : Node;
                                      Msg : String);
end Synth.Ieee.Utils;
