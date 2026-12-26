--  Operations synthesis.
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

with Elab.Vhdl_Objtypes; use Elab.Vhdl_Objtypes;
with Elab.Vhdl_Context; use Elab.Vhdl_Context;

with Vhdl.Nodes; use Vhdl.Nodes;
with Synth.Ieee.Std_Logic_1164; use Synth.Ieee.Std_Logic_1164;

package Synth.Vhdl_Eval is
   --  Note: INST is only used to report errors.

   --  Raised when a predefined function is not handled but has a body (it is
   --  declared in an ieee package).  The body has to be used.
   Use_Function_Body : exception;

   --  Raise Use_Function_Body if IMP has a body.
   procedure Maybe_Use_Function_Body (Imp : Node);

   function Eval_Static_Predefined_Function_Call (Inst : Synth_Instance_Acc;
                                                  Param1 : Memtyp;
                                                  Param2 : Memtyp;
                                                  Res_Typ : Type_Acc;
                                                  Expr : Node) return Memtyp;

   --  STYP is the string type.
   function String_To_Memtyp (Str : String; Styp : Type_Acc) return Memtyp;

   --  Also used for matching cases.
   function Eval_Vector_Match (Left, Right : Memtyp) return Std_Ulogic;
end Synth.Vhdl_Eval;
