--  Disp a netlist in vhdl.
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

package Netlists.Disp_Vhdl is
   --  Simulation flavour: avoid potential overflow/bound errors
   Flag_Flavour_Sim : Boolean := True;

   --  Display all the submodules of TOP (but not TOP).
   procedure Disp_Vhdl_Submodules (Top : Module);

   --  Display the top user module and its submodules.
   --  (TOP is the Id_Top module).
   procedure Disp_Vhdl_Hierarchy (Top : Module);

   type Name_Id_Array is array (Natural range <>) of Name_Id;

   --  ENT_ATTRS are the names of the attributes declared in the entity: they
   --  are visible in the architecture and must not be declared again.
   procedure Disp_Architecture_Declarations
     (M : Module; Ent_Attrs : Name_Id_Array);
   procedure Disp_Architecture_Statements (M : Module);

   procedure Put_Type (W : Width);

   --  Return True if inout port NAME of the main module cannot be handled as
   --  a std_logic or a std_logic_vector.  In that case, the port is always
   --  referenced bit by bit; if DISP is true, bit OFF is displayed.
   type Inout_Port_Bit_Acc is access function
     (Name : Sname; Off : Uns32; Disp : Boolean) return Boolean;
   Inout_Port_Bit_Hook : Inout_Port_Bit_Acc := null;
end Netlists.Disp_Vhdl;
