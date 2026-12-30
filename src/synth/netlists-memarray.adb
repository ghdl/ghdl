--  Split arrays of memories.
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

with Dyn_Tables;
with Std_Names;

with Netlists.Gates; use Netlists.Gates;
with Netlists.Gates_Ports; use Netlists.Gates_Ports;
with Netlists.Folds; use Netlists.Folds;
with Netlists.Utils; use Netlists.Utils;
with Netlists.Locations; use Netlists.Locations;
with Netlists.Memories; use Netlists.Memories;

package body Netlists.Memarray is
   --  Return the first memidx (the one with the smallest step).
   function Get_First_Memidx (Addr : Net) return Instance
   is
      Inst : constant Instance := Get_Net_Parent (Addr);
   begin
      case Get_Id (Inst) is
         when Id_Memidx =>
            return Inst;
         when Id_Addidx =>
            return Get_Input_Instance (Inst, 0);
         when others =>
            raise Internal_Error;
      end case;
   end Get_First_Memidx;

   --  Duplicate the memidx/addidx gates of ADDR, as they can be modified
   --  for each port by Maybe_Remap_Address (which also removes the
   --  subtraction used to reverse an index).
   function Copy_Address (Ctxt : Context_Acc; Addr : Net) return Net
   is
      Inst : constant Instance := Get_Net_Parent (Addr);
      Memidx : constant Instance := Get_First_Memidx (Addr);
      Loc : constant Location_Type := Get_Location (Memidx);
      Idx : Net;
      Sub : Instance;
      Cst : Net;
      Res : Net;
   begin
      Idx := Get_Input_Net (Memidx, 0);
      if Is_Reverse_Range (Memidx) then
         Sub := Get_Net_Parent (Idx);
         Cst := Build_Const_UB32
           (Ctxt, Get_Memidx_Max (Memidx), Get_Width (Idx));
         Set_Location (Cst, Loc);
         Idx := Build_Dyadic (Ctxt, Id_Sub, Cst, Get_Input_Net (Sub, 1));
         Set_Location (Idx, Loc);
      end if;

      Res := Build_Memidx
        (Ctxt, Idx, Get_Memidx_Step (Memidx), Get_Memidx_Max (Memidx),
         Get_Width (Get_Output (Memidx, 0)));
      Set_Location (Res, Loc);

      if Get_Id (Inst) = Id_Addidx then
         Res := Build_Addidx
           (Ctxt, Res, Copy_Address (Ctxt, Get_Input_Net (Inst, 1)));
         Set_Location (Res, Get_Location (Inst));
      end if;
      return Res;
   end Copy_Address;

   --  Subroutines of Split_Memory_Arrays.
   --
   --  An array of memories, like:
   --     type mem_t is array (0 to 255) of std_logic_vector (31 downto 0);
   --     type mems_t is array (0 to 3) of mem_t;
   --  can only be converted to a single memory if both indexes are used by
   --  all the ports.  If a port accesses a fixed memory (as in a loop on all
   --  the memories), it works only on a part of the signal.
   --  Such a signal is replaced by one signal per memory, and then each of
   --  them can be converted to a memory.
   package Memory_Arrays is
      --  Try to split SIG.  Return True if the signal was replaced.
      function Split (Ctxt : Context_Acc; Sig : Instance) return Boolean;
   end Memory_Arrays;

   package body Memory_Arrays is
      --  Maximum number of memories.
      Max_Blocks : constant := 256;

      --  How a port (dyn_insert/dyn_extract) accesses the blocks.
      type Port_Kind is (Port_None, Port_Static, Port_Dynamic);

      --  Gates between the input and the output of the signal.  The operands
      --  of a gate appear before the gate.
      type Gate_Record is record
         Inst : Instance;
         --  Index in Ops of the first operand.
         Ops : Int32;
         --  Index in Parts of the first part (the least significant one).
         Parts : Int32;
      end record;

      package Gate_Tables is new Dyn_Tables
        (Table_Component_Type => Gate_Record,
         Table_Index_Type => Int32,
         Table_Low_Bound => 1);

      package Index_Tables is new Dyn_Tables
        (Table_Component_Type => Int32,
         Table_Index_Type => Int32,
         Table_Low_Bound => 1);

      package Net_Tables is new Dyn_Tables
        (Table_Component_Type => Net,
         Table_Index_Type => Int32,
         Table_Low_Bound => 1);

      type Split_Data is record
         --  Width of a block (one memory).
         Wd : Width;
         Gates : Gate_Tables.Instance;
         Ops : Index_Tables.Instance;
         Parts : Net_Tables.Instance;
      end record;

      function Get_Port_Addr (Inst : Instance) return Net is
      begin
         if Get_Id (Inst) = Id_Dyn_Extract then
            return Get_Input_Net (Inst, 1);
         else
            return Get_Input_Net (Inst, 2);
         end if;
      end Get_Port_Addr;

      function Get_Port_Width (Inst : Instance) return Width is
      begin
         if Get_Id (Inst) = Id_Dyn_Extract then
            return Get_Width (Get_Output (Inst, 0));
         else
            return Get_Width (Get_Input_Net (Inst, 1));
         end if;
      end Get_Port_Width;

      --  Return the last memidx (the one with the largest step).
      function Get_Last_Memidx (Addr : Net) return Instance
      is
         Inst : Instance;
      begin
         Inst := Get_Net_Parent (Addr);
         while Get_Id (Inst) = Id_Addidx loop
            Inst := Get_Input_Instance (Inst, 1);
         end loop;
         return Inst;
      end Get_Last_Memidx;

      --  Number of bits accessible by port INST, from its offset.
      function Get_Port_Reach (Inst : Instance) return Uns64
      is
         Addr : constant Net := Get_Port_Addr (Inst);
         Arr : Instance_Array (1 .. Nat32 (Count_Memidx (Addr)));
         Res : Uns64;
      begin
         Gather_Memidx (Addr, Arr);
         Res := Uns64 (Get_Port_Width (Inst));
         for I in Arr'Range loop
            Res := Res + (Uns64 (Get_Memidx_Step (Arr (I)))
                            * Uns64 (Get_Memidx_Max (Arr (I))));
         end loop;
         return Res;
      end Get_Port_Reach;

      --  MEM_WD is the width of the memory input.
      function Get_Port_Kind (Inst : Instance; Mem_Wd : Width; Wd : Width)
                             return Port_Kind
      is
         Addr : constant Net := Get_Port_Addr (Inst);
         Off : constant Uns64 := Uns64 (Get_Param_Uns32 (Inst, 0));
         Reach : Uns64;
         Last : Instance;
         Max : Uns64;
      begin
         if Get_Width (Addr) = 0 then
            --  No address.
            return Port_None;
         end if;
         Reach := Get_Port_Reach (Inst);
         if (Off mod Uns64 (Wd)) + Reach <= Uns64 (Wd) then
            return Port_Static;
         end if;

         Last := Get_Last_Memidx (Addr);
         Max := Uns64 (Get_Memidx_Max (Last));
         if Get_Memidx_Step (Last) = Wd
           and then Get_Id (Get_Net_Parent (Addr)) = Id_Addidx
           and then Max > 0
           and then Off + Reach - Max * Uns64 (Wd) <= Uns64 (Wd)
           and then (Max + 1) * Uns64 (Wd) <= Uns64 (Mem_Wd)
         then
            return Port_Dynamic;
         end if;

         return Port_None;
      end Get_Port_Kind;

      --  Append the gate that drives N (and its operands) to the table.
      --  IDX is the index in the table, or 0 in case of failure.
      procedure Append_Gate
        (Data : in out Split_Data; N : Net; Idx : out Int32)
      is
         Max_Ops : constant := 256;
         Inst : constant Instance := Get_Net_Parent (N);
         First_Op, Last_Op : Port_Idx;
         Ops : Int32;
         Op_Idx : Int32;
      begin
         Idx := 0;

         if Get_Mark_Flag (Inst) then
            --  Already in the table.  This is often the signal or a recent
            --  gate.
            if Data.Gates.Table (Gate_Tables.First).Inst = Inst then
               Idx := Gate_Tables.First;
               return;
            end if;
            for I in reverse
              Gate_Tables.First .. Gate_Tables.Last (Data.Gates)
            loop
               if Data.Gates.Table (I).Inst = Inst then
                  Idx := I;
                  return;
               end if;
            end loop;
            raise Internal_Error;
         end if;

         case Get_Id (Inst) is
            when Id_Mux2 =>
               First_Op := 1;
               Last_Op := 2;
            when Id_Extract
              | Id_Utrunc =>
               First_Op := 0;
               Last_Op := 0;
            when Concat_Module_Id =>
               if Get_Nbr_Inputs (Inst) > Max_Ops then
                  return;
               end if;
               First_Op := 0;
               Last_Op := Port_Idx (Get_Nbr_Inputs (Inst) - 1);
            when Dyn_Insert_Module_Id =>
               First_Op := 0;
               Last_Op := 0;
            when others =>
               return;
         end case;

         --  Reserve the operands.
         Ops := Index_Tables.Last (Data.Ops) + 1;
         for I in First_Op .. Last_Op loop
            Index_Tables.Append (Data.Ops, 0);
         end loop;

         for I in First_Op .. Last_Op loop
            Append_Gate (Data, Get_Input_Net (Inst, I), Op_Idx);
            if Op_Idx = 0 then
               return;
            end if;
            Data.Ops.Table (Ops + Int32 (I - First_Op)) := Op_Idx;
         end loop;

         Set_Mark_Flag (Inst, True);
         Gate_Tables.Append (Data.Gates, (Inst, Ops, 0));
         Idx := Gate_Tables.Last (Data.Gates);
      end Append_Gate;

      --  Return True if INST (a gate of the table) can be split.
      function Check_Gate (Data : Split_Data; Inst : Instance) return Boolean
      is
         Mem_Wd : constant Width := Get_Width (Get_Output (Inst, 0));
      begin
         if Mem_Wd mod Data.Wd /= 0 then
            return False;
         end if;

         case Get_Id (Inst) is
            when Id_Extract =>
               return Get_Param_Uns32 (Inst, 0) mod Data.Wd = 0;
            when Dyn_Insert_Module_Id =>
               return Get_Port_Kind (Inst, Mem_Wd, Data.Wd) /= Port_None;
            when others =>
               --  Note: for concat, the width of the inputs is checked with
               --  the gates of the operands.
               return True;
         end case;
      end Check_Gate;

      --  Return True if all the gates connected to the output of INST are
      --  either in the table or can read the blocks.
      function Check_Sinks (Data : Split_Data; Inst : Instance) return Boolean
      is
         N : constant Net := Get_Output (Inst, 0);
         Inp : Input;
         Sink : Instance;
         Idx : Port_Idx;
         Off : Uns32;
      begin
         Inp := Get_First_Sink (N);
         while Inp /= No_Input loop
            Sink := Get_Input_Parent (Inp);
            Idx := Get_Input_Idx (Inp);
            if Get_Mark_Flag (Sink) then
               case Get_Id (Sink) is
                  when Id_Mux2 =>
                     if Idx = 0 then
                        return False;
                     end if;
                  when Concat_Module_Id =>
                     null;
                  when others =>
                     if Idx /= 0 then
                        return False;
                     end if;
               end case;
            else
               if Idx /= 0 then
                  return False;
               end if;
               case Get_Id (Sink) is
                  when Id_Dyn_Extract =>
                     if Get_Port_Kind (Sink, Get_Width (N), Data.Wd)
                       = Port_None
                     then
                        return False;
                     end if;
                  when Id_Extract
                    | Id_Utrunc =>
                     if Get_Id (Sink) = Id_Extract then
                        Off := Get_Param_Uns32 (Sink, 0) mod Data.Wd;
                     else
                        Off := 0;
                     end if;
                     if Get_Width (Get_Output (Sink, 0)) > Data.Wd - Off then
                        return False;
                     end if;
                  when others =>
                     return False;
               end case;
            end if;
            Inp := Get_Next_Sink (Inp);
         end loop;
         return True;
      end Check_Sinks;

      --  Create the address of a port without the last memidx.
      function Copy_Block_Address (Ctxt : Context_Acc; Addr : Net) return Net
      is
         Inst : constant Instance := Get_Net_Parent (Addr);
         Rest : constant Net := Get_Input_Net (Inst, 1);
         Memidx : constant Net := Get_Input_Net (Inst, 0);
         Res : Net;
      begin
         Res := Copy_Address (Ctxt, Memidx);
         if Get_Id (Get_Net_Parent (Rest)) = Id_Memidx then
            return Res;
         end if;
         Res := Build_Addidx (Ctxt, Res, Copy_Block_Address (Ctxt, Rest));
         Copy_Location (Res, Inst);
         return Res;
      end Copy_Block_Address;

      --  Number of blocks that can be accessed by index IDX.
      function Get_Nbr_Accessible (Idx : Net; Max : Uns32) return Uns32
      is
         W : constant Width := Get_Width (Idx);
      begin
         if W < 31 and then Max >= 2 ** Natural (W) then
            return 2 ** Natural (W);
         else
            return Max + 1;
         end if;
      end Get_Nbr_Accessible;

      --  Create the parts of dyn_insert INST.  The parts of the memory input
      --  start at SRC, those of the output at DST.
      procedure Split_Insert (Ctxt : Context_Acc;
                              Data : in out Split_Data;
                              Inst : Instance;
                              Src : Int32;
                              Dst : Int32)
      is
         Loc : constant Location_Type := Get_Location (Inst);
         Mem_Wd : constant Width := Get_Width (Get_Output (Inst, 0));
         Off : constant Uns32 := Get_Param_Uns32 (Inst, 0);
         Val : constant Net := Get_Input_Net (Inst, 1);
         Addr : constant Net := Get_Input_Net (Inst, 2);
         En : Net;
         Block_En : Net;
         Idx : Net;
         Res : Net;
         Last : Instance;
         Pos : Int32;
      begin
         if Get_Id (Inst) = Id_Dyn_Insert_En then
            En := Get_Input_Net (Inst, 3);
         else
            En := No_Net;
         end if;

         for I in 0 .. Int32 (Mem_Wd / Data.Wd) - 1 loop
            Data.Parts.Table (Dst + I) := Data.Parts.Table (Src + I);
         end loop;

         case Get_Port_Kind (Inst, Mem_Wd, Data.Wd) is
            when Port_None =>
               raise Internal_Error;
            when Port_Static =>
               Pos := Int32 (Off / Data.Wd);
               if En = No_Net then
                  Res := Build_Dyn_Insert
                    (Ctxt, Data.Parts.Table (Src + Pos), Val,
                     Copy_Address (Ctxt, Addr), Off mod Data.Wd);
               else
                  Res := Build_Dyn_Insert_En
                    (Ctxt, Data.Parts.Table (Src + Pos), Val,
                     Copy_Address (Ctxt, Addr), En, Off mod Data.Wd);
               end if;
               Set_Location (Res, Loc);
               Data.Parts.Table (Dst + Pos) := Res;
            when Port_Dynamic =>
               Last := Get_Last_Memidx (Addr);
               Idx := Extract_Memidx_Addr (Ctxt, Last);
               for I in 1 .. Get_Nbr_Accessible (Idx, Get_Memidx_Max (Last))
               loop
                  Pos := Int32 (I - 1);
                  Block_En := Build_Compare
                    (Ctxt, Id_Eq,
                     Idx, Build_Const_UB32 (Ctxt, I - 1, Get_Width (Idx)));
                  Set_Location (Block_En, Loc);
                  if En /= No_Net then
                     Block_En := Build_Dyadic (Ctxt, Id_And, En, Block_En);
                     Set_Location (Block_En, Loc);
                  end if;
                  Res := Build_Dyn_Insert_En
                    (Ctxt, Data.Parts.Table (Src + Pos), Val,
                     Copy_Block_Address (Ctxt, Addr), Block_En, Off);
                  Set_Location (Res, Loc);
                  Data.Parts.Table (Dst + Pos) := Res;
               end loop;
         end case;
      end Split_Insert;

      --  Create the parts of the gate at index IDX.
      procedure Split_Gate
        (Ctxt : Context_Acc; Data : in out Split_Data; Idx : Int32)
      is
         G : constant Gate_Record := Data.Gates.Table (Idx);
         Mem_Wd : constant Width := Get_Width (Get_Output (G.Inst, 0));
         Nbr : constant Int32 := Int32 (Mem_Wd / Data.Wd);

         --  First part of operand OP.
         function Get_Op_Parts (Op : Int32) return Int32 is
         begin
            return Data.Gates.Table (Data.Ops.Table (G.Ops + Op)).Parts;
         end Get_Op_Parts;

         Src, Src1 : Int32;
         Dst : Int32;
         Res : Net;
      begin
         Dst := G.Parts;
         case Get_Id (G.Inst) is
            when Id_Mux2 =>
               Src := Get_Op_Parts (0);
               Src1 := Get_Op_Parts (1);
               for I in 0 .. Nbr - 1 loop
                  Res := Data.Parts.Table (Src + I);
                  if Data.Parts.Table (Src1 + I) /= Res then
                     Res := Build_Mux2 (Ctxt, Get_Input_Net (G.Inst, 0),
                                        Res, Data.Parts.Table (Src1 + I));
                     Copy_Location (Res, G.Inst);
                  end if;
                  Data.Parts.Table (Dst + I) := Res;
               end loop;
            when Id_Extract
              | Id_Utrunc =>
               Src := Get_Op_Parts (0);
               if Get_Id (G.Inst) = Id_Extract then
                  Src := Src + Int32 (Get_Param_Uns32 (G.Inst, 0) / Data.Wd);
               end if;
               for I in 0 .. Nbr - 1 loop
                  Data.Parts.Table (Dst + I) := Data.Parts.Table (Src + I);
               end loop;
            when Concat_Module_Id =>
               --  Input 0 is the most significant part.
               for I in reverse 0 .. Get_Nbr_Inputs (G.Inst) - 1 loop
                  Src := Get_Op_Parts (Int32 (I));
                  for J in 1 .. Get_Width (Get_Input_Net (G.Inst,
                                                          Port_Idx (I)))
                    / Data.Wd
                  loop
                     Data.Parts.Table (Dst) := Data.Parts.Table (Src);
                     Src := Src + 1;
                     Dst := Dst + 1;
                  end loop;
               end loop;
            when Dyn_Insert_Module_Id =>
               Split_Insert (Ctxt, Data, G.Inst, Get_Op_Parts (0), Dst);
            when others =>
               raise Internal_Error;
         end case;
      end Split_Gate;

      --  Read NBR blocks with address ADDR and select the result with IDX.
      function Read_Blocks (Ctxt : Context_Acc;
                            Data : Split_Data;
                            Inst : Instance;
                            Idx : Net;
                            Src : Int32;
                            Nbr : Uns32) return Net
      is
         Loc : constant Location_Type := Get_Location (Inst);
         Half : Uns32;
         Bit : Natural;
         Lo, Hi : Net;
         Sel : Net;
         Res : Net;
      begin
         if Nbr = 1 then
            Res := Build_Dyn_Extract
              (Ctxt, Data.Parts.Table (Src),
               Copy_Block_Address (Ctxt, Get_Input_Net (Inst, 1)),
               Get_Param_Uns32 (Inst, 0), Get_Width (Get_Output (Inst, 0)));
            Set_Location (Res, Loc);
            return Res;
         end if;

         --  Select with the most significant bit.
         Bit := Natural (Clog2 (Nbr)) - 1;
         Half := 2 ** Bit;
         Lo := Read_Blocks (Ctxt, Data, Inst, Idx, Src, Half);
         Hi := Read_Blocks
           (Ctxt, Data, Inst, Idx, Src + Int32 (Half), Nbr - Half);
         Sel := Build2_Extract (Ctxt, Idx, Width (Bit), 1, Loc);
         Res := Build_Mux2 (Ctxt, Sel, Lo, Hi);
         Set_Location (Res, Loc);
         return Res;
      end Read_Blocks;

      --  Replace the gates which read the output of the gate at index IDX.
      procedure Split_Readers
        (Ctxt : Context_Acc; Data : Split_Data; Idx : Int32)
      is
         G : constant Gate_Record := Data.Gates.Table (Idx);
         N : constant Net := Get_Output (G.Inst, 0);
         Inp, Next_Inp : Input;
         Inst : Instance;
         Addr : Net;
         Off : Uns32;
         Src : Int32;
         Sel : Net;
         Last : Instance;
         Res : Net;
      begin
         Inp := Get_First_Sink (N);
         while Inp /= No_Input loop
            Next_Inp := Get_Next_Sink (Inp);
            Inst := Get_Input_Parent (Inp);
            if not Get_Mark_Flag (Inst) then
               if Get_Id (Inst) = Id_Utrunc then
                  Off := 0;
               else
                  Off := Get_Param_Uns32 (Inst, 0);
               end if;
               Src := G.Parts + Int32 (Off / Data.Wd);
               if Get_Id (Inst) /= Id_Dyn_Extract then
                  Res := Build2_Extract
                    (Ctxt, Data.Parts.Table (Src), Off mod Data.Wd,
                     Get_Width (Get_Output (Inst, 0)), Get_Location (Inst));
               else
                  Addr := Get_Input_Net (Inst, 1);
                  case Get_Port_Kind (Inst, Get_Width (N), Data.Wd) is
                     when Port_None =>
                        raise Internal_Error;
                     when Port_Static =>
                        Res := Build_Dyn_Extract
                          (Ctxt, Data.Parts.Table (Src),
                           Copy_Address (Ctxt, Addr), Off mod Data.Wd,
                           Get_Width (Get_Output (Inst, 0)));
                        Copy_Location (Res, Inst);
                     when Port_Dynamic =>
                        Last := Get_Last_Memidx (Addr);
                        Sel := Extract_Memidx_Addr (Ctxt, Last);
                        Res := Read_Blocks
                          (Ctxt, Data, Inst, Sel, G.Parts,
                           Get_Nbr_Accessible (Sel, Get_Memidx_Max (Last)));
                  end case;
               end if;
               --  INST is now unused.
               Redirect_Inputs (Get_Output (Inst, 0), Res);
            end if;
            Inp := Next_Inp;
         end loop;
      end Split_Readers;

      --  Create the signals.
      procedure Create_Signals
        (Ctxt : Context_Acc; Data : in out Split_Data; Sig : Instance)
      is
         Mem_Wd : constant Width := Get_Width (Get_Output (Sig, 0));
         Name : Sname;
         Init : Net;
         Res : Net;
      begin
         for I in 1 .. Mem_Wd / Data.Wd loop
            Name := New_Sname_Version (I - 1, Get_Instance_Name (Sig));
            if Get_Id (Sig) = Id_Isignal then
               Init := Extract_Sub_Constant
                 (Ctxt, Get_Input_Instance (Sig, 1),
                  Mem_Wd, (I - 1) * Data.Wd, Data.Wd, 1);
               Set_Location (Init, Get_Location (Sig));
               Res := Build_Isignal (Ctxt, Name, Init);
            else
               Res := Build_Signal (Ctxt, Name, Data.Wd);
            end if;
            Copy_Location (Res, Sig);
            Copy_Instance_Attributes (Get_Net_Parent (Res), Sig);
            Data.Parts.Table (Int32 (I)) := Res;
         end loop;
      end Create_Signals;

      --  Find a port that works only on a part of SIG and return the width of
      --  this part (or 0 if none).
      function Find_Block_Width (Data : Split_Data; Mem_Wd : Width)
                                return Width
      is
         Res : Width;

         procedure Check_Port (Inst : Instance)
         is
            Addr : constant Net := Get_Port_Addr (Inst);
            Last : Instance;
            Wd : Uns64;
         begin
            if Get_Width (Addr) = 0 then
               return;
            end if;
            Last := Get_Last_Memidx (Addr);
            Wd := (Uns64 (Get_Memidx_Step (Last))
                     * (Uns64 (Get_Memidx_Max (Last)) + 1));
            if Wd < Uns64 (Mem_Wd) and then Wd > Uns64 (Res) then
               Res := Width (Wd);
            end if;
         end Check_Port;

         Inst : Instance;
         Inp : Input;
      begin
         Res := 0;
         for I in Gate_Tables.First .. Gate_Tables.Last (Data.Gates) loop
            Inst := Data.Gates.Table (I).Inst;
            if Get_Id (Inst) in Dyn_Insert_Module_Id then
               Check_Port (Inst);
            end if;
            Inp := Get_First_Sink (Get_Output (Inst, 0));
            while Inp /= No_Input loop
               if Get_Id (Get_Input_Parent (Inp)) = Id_Dyn_Extract
                 and then Get_Input_Idx (Inp) = 0
               then
                  Check_Port (Get_Input_Parent (Inp));
               end if;
               Inp := Get_Next_Sink (Inp);
            end loop;
         end loop;
         return Res;
      end Find_Block_Width;

      --  Return True if signal SIG must be kept.
      function Has_Keep_Attribute (Sig : Instance) return Boolean
      is
         Attr : Attribute;
      begin
         if not Has_Instance_Attribute (Sig) then
            return False;
         end if;
         Attr := Get_Instance_First_Attribute (Sig);
         while Attr /= No_Attribute loop
            if Get_Attribute_Name (Attr) = Std_Names.Name_Keep then
               return True;
            end if;
            Attr := Get_Attribute_Next (Attr);
         end loop;
         return False;
      end Has_Keep_Attribute;

      --  Fill the table of gates and compute the width of the blocks.
      --  Return False if SIG cannot be split.
      function Analyze (Data : in out Split_Data; Sig : Instance)
                       return Boolean
      is
         Mem_Wd : constant Width := Get_Width (Get_Output (Sig, 0));
         Drv : constant Net := Get_Input_Net (Sig, 0);
         Idx : Int32;
      begin
         if Drv = No_Net or else Has_Keep_Attribute (Sig) then
            return False;
         end if;

         if Get_Id (Sig) = Id_Isignal then
            case Get_Id (Get_Input_Instance (Sig, 1)) is
               when Id_Const_Bit
                 | Id_Const_Log
                 | Id_Const_UB32
                 | Id_Const_UL32
                 | Id_Const_X =>
                  null;
               when others =>
                  return False;
            end case;
         end if;

         Set_Mark_Flag (Sig, True);
         Gate_Tables.Append (Data.Gates, (Sig, 0, 0));

         Append_Gate (Data, Drv, Idx);
         if Idx <= Gate_Tables.First then
            return False;
         end if;
         --  The operand of the signal is the last gate.
         pragma Assert (Idx = Gate_Tables.Last (Data.Gates));

         Data.Wd := Find_Block_Width (Data, Mem_Wd);
         if Data.Wd = 0
           or else Mem_Wd mod Data.Wd /= 0
           or else Mem_Wd / Data.Wd > Max_Blocks
         then
            return False;
         end if;

         for I in Gate_Tables.First .. Gate_Tables.Last (Data.Gates) loop
            if not Check_Gate (Data, Data.Gates.Table (I).Inst)
              or else not Check_Sinks (Data, Data.Gates.Table (I).Inst)
            then
               return False;
            end if;
         end loop;
         return True;
      end Analyze;

      procedure Replace
        (Ctxt : Context_Acc; Data : in out Split_Data; Sig : Instance)
      is
         Nbr : Int32;
         Src : Int32;
         Nsig : Net;
         Drv : Net;
      begin
         --  Allocate the parts.
         for I in Gate_Tables.First .. Gate_Tables.Last (Data.Gates) loop
            Nbr := Int32
              (Get_Width (Get_Output (Data.Gates.Table (I).Inst, 0))
                 / Data.Wd);
            Data.Gates.Table (I).Parts := Net_Tables.Last (Data.Parts) + 1;
            for J in 1 .. Nbr loop
               Net_Tables.Append (Data.Parts, No_Net);
            end loop;
         end loop;

         Create_Signals (Ctxt, Data, Sig);
         for I in Gate_Tables.First + 1 .. Gate_Tables.Last (Data.Gates) loop
            Split_Gate (Ctxt, Data, I);
         end loop;

         --  Connect the signals.
         Nbr := Int32 (Get_Width (Get_Output (Sig, 0)) / Data.Wd);
         Src := Data.Gates.Table (Gate_Tables.Last (Data.Gates)).Parts;
         for I in 0 .. Nbr - 1 loop
            Nsig := Data.Parts.Table (Net_Tables.First + I);
            Drv := Data.Parts.Table (Src + I);
            if Drv = Nsig then
               --  This memory is never written.
               if Get_Id (Sig) = Id_Isignal then
                  Drv := Get_Input_Net (Get_Net_Parent (Nsig), 1);
               else
                  Drv := Build_Const_X (Ctxt, Data.Wd);
                  Copy_Location (Drv, Sig);
               end if;
            end if;
            Connect (Get_Input (Get_Net_Parent (Nsig), 0), Drv);
         end loop;

         for I in Gate_Tables.First .. Gate_Tables.Last (Data.Gates) loop
            Split_Readers (Ctxt, Data, I);
         end loop;

         --  Now the signal and its gates are unused.
         Disconnect (Get_Input (Sig, 0));
      end Replace;

      function Split (Ctxt : Context_Acc; Sig : Instance) return Boolean
      is
         Data : Split_Data;
         Res : Boolean;
      begin
         Data.Wd := 0;
         Gate_Tables.Init (Data.Gates, 16);
         Index_Tables.Init (Data.Ops, 16);
         Net_Tables.Init (Data.Parts, 16);

         Res := Analyze (Data, Sig);
         if Res then
            Replace (Ctxt, Data, Sig);
         end if;

         --  Unmark all the gates.
         for I in Gate_Tables.First .. Gate_Tables.Last (Data.Gates) loop
            Set_Mark_Flag (Data.Gates.Table (I).Inst, False);
         end loop;

         Gate_Tables.Free (Data.Gates);
         Index_Tables.Free (Data.Ops);
         Net_Tables.Free (Data.Parts);

         return Res;
      end Split;
   end Memory_Arrays;

   procedure Split_Memory_Arrays
     (Ctxt : Context_Acc; M : Module; Changed : out Boolean)
   is
      Sigs : Instance_Tables.Instance;
      Inst : Instance;
      Src : Instance;
      Nbr : Uns32;
   begin
      Changed := False;
      Instance_Tables.Init (Sigs, 16);

      --  Gather the signals used by a dyn_insert.
      Inst := Get_First_Instance (M);
      while Inst /= No_Instance loop
         if Get_Id (Inst) in Dyn_Insert_Module_Id then
            Src := Inst;
            Nbr := 0;
            loop
               case Get_Id (Src) is
                  when Dyn_Insert_Module_Id
                    | Concat_Module_Id
                    | Id_Extract
                    | Id_Utrunc =>
                     Src := Get_Input_Instance (Src, 0);
                  when Id_Mux2 =>
                     Src := Get_Input_Instance (Src, 1);
                  when Id_Signal
                    | Id_Isignal =>
                     if not Get_Mark_Flag (Src) then
                        Set_Mark_Flag (Src, True);
                        Instance_Tables.Append (Sigs, Src);
                     end if;
                     exit;
                  when others =>
                     exit;
               end case;
               --  Avoid very long walks (and combinational loops).
               Nbr := Nbr + 1;
               exit when Nbr > 1024;
            end loop;
         end if;
         Inst := Get_Next_Instance (Inst);
      end loop;

      for I in Instance_Tables.First .. Instance_Tables.Last (Sigs) loop
         Set_Mark_Flag (Sigs.Table (I), False);
      end loop;

      for I in Instance_Tables.First .. Instance_Tables.Last (Sigs) loop
         if Memory_Arrays.Split (Ctxt, Sigs.Table (I)) then
            Changed := True;
         end if;
      end loop;

      Instance_Tables.Free (Sigs);
   end Split_Memory_Arrays;
end Netlists.Memarray;
