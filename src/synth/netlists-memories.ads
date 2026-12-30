--  Extract memories.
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

with Netlists.Builders; use Netlists.Builders;

package Netlists.Memories is
   --  True iff a RAM can be infered from VAL (the input of an assignment).
   --  EN is the enable of the assignment (if any).
   --  TODO: handle partial write (offset)
   --  TODO: directly check with assignment target.
   function Can_Infere_RAM (Val : Net; Prev_Val : Net; Tail : Net; En : Net)
                           return Boolean;

   --  Pre-transform VAL to a RAM: try to merge Mux2 into the dyn_insert.
   function Infere_RAM (Ctxt : Context_Acc; Val : Net; Tail : Net; En : Net)
                       return Net;

   --  Try to convert dyn_insert/dyn_extract to memory ports.
   procedure Extract_Memories (Ctxt : Context_Acc; M : Module);

   --  Count the number of memidx in a memory address.
   function Count_Memidx (Addr : Net) return Natural;

   --  Extract Memidx from ADDR_NET.
   --  Memidx are ordered from the one with the largest step to the one
   --   with the smallest step.
   procedure Gather_Memidx (Addr_Net : Net; Memidx_Arr : out Instance_Array);

   --  Disconnect and remove memidx/addridx rooted by ADDR_NET, but only if
   --  this is the only connection.
   procedure Remove_Memidx (Addr_Net : Net);

   type Lower_Mode is (Lower_Memory, Lower_Extract, Lower_Insert);

   procedure Lower_Memidx_Address (Ctxt : Context_Acc;
                                   Memidx_Arr : Instance_Array;
                                   Mode : Lower_Mode;
                                   Addr : out Net);

   --  Report the signals written by several processes which have not been
   --  converted to a RAM: there is no gate for them.
   procedure Check_Multiports (M : Module);

   --  Also used by Netlists.Memarray.

   --  Get the address of memidx INST, after possible truncation.
   function Extract_Memidx_Addr (Ctxt : Context_Acc; Inst : Instance)
                                return Net;

   --  From constant net CST (used to initialize a memory), extract DEPTH sub
   --  words (bits OFF:OFF + WD - 1).
   --  Used when memories are split.
   function Extract_Sub_Constant (Ctxt : Context_Acc;
                                  Cst : Instance;
                                  Cst_Wd : Uns32;
                                  Off : Uns32;
                                  Wd : Uns32;
                                  Depth : Uns32) return Net;

   --  Check if the index of Memidx MIDX is of the form: MAX - off,
   --  where MAX is the maximum value of off.
   function Is_Reverse_Range (Midx : Instance) return Boolean;
end Netlists.Memories;
