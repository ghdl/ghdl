--  Analysis for translation.
--  Copyright (C) 2009 Tristan Gingold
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

with Vhdl.Nodes; use Vhdl.Nodes;

package Trans_Analyzes is
   --  Extract a list of drivers from PROC.
   function Extract_Drivers (Proc : Iir) return Iir_List;

   --  Free the list.
   procedure Free_Drivers_List (List : in out Iir_List);

   --  Dump list of drivers (LIST) for process PROC.
   procedure Dump_Drivers (Proc : Iir; List : Iir_List);

   --  Extract the calls to user functions in the statements of process PROC
   --  whose result cannot change during simulation: the function is pure and
   --  all the actuals are static.  When calls are nested, only the outermost
   --  one is returned.  Return Null_Iir_List if there are none.
   --  As the variables for these calls are part of the layout of the process,
   --  the result must be the same when the unit is analyzed and when it is
   --  read again for elaboration.  So it depends neither on the flags nor on
   --  the bodies (which may not be known).
   function Extract_Static_Calls (Proc : Iir) return Iir_List;

   --  Return True if the result of CALL (returned by the above function) can
   --  really be reused.  This may depend on the flags and on the bodies, so
   --  it can only be used to generate code.
   function Is_Reusable_Call (Call : Iir) return Boolean;

end Trans_Analyzes;
