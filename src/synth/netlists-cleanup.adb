--  Netlist cleanup.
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

with Std_Names;
with Simple_IO;

with Netlists.Utils; use Netlists.Utils;
with Netlists.Gates; use Netlists.Gates;
with Netlists.Locations; use Netlists.Locations;
with Netlists.Concats;
with Netlists.Folds;

with Synth.Errors; use Synth.Errors;
with Synth.Flags;

package body Netlists.Cleanup is
   procedure Remove_Output_Gate (Inst : Instance)
   is
      Inp : constant Input := Get_Input (Inst, 0);
      In_Drv : constant Net := Get_Driver (Inp);
      O : constant Net := Get_Output (Inst, 0);
   begin
      if In_Drv = O then
         --  Connected to itself.
         --  TODO: convert to initial value or to X.
         return;
      end if;

      if In_Drv /= No_Net then
         --  Only when the output is driven.
         Disconnect (Inp);
         Redirect_Inputs (O, In_Drv);
      else
         Disconnect (Get_First_Sink (O));
      end if;

      if Get_Id (Inst) = Id_Ioutput then
         --  Disconnect the initial value.
         Disconnect (Get_Input (Inst, 1));
      end if;

      Set_Location (Inst, No_Location);
      Remove_Instance (Inst);
   end Remove_Output_Gate;

   procedure Replace_Inout_Record_Gate (Ctxt : Context_Acc;
                                        Inout_Inst : Instance;
                                        Conc_Inst : Instance;
                                        Drv_Val : Net;
                                        Loc : Location_Type)
   is
      use Netlists.Folds;
      Inout_O : constant Net := Get_Output (Inout_Inst, 0);
      W : constant Width := Get_Width (Inout_O);
      Inp : Input;
      Inp_N : Net;
      Inp_W : Width;
      Off : Uns32;
      Gate : Instance;
      Gate_O : Net;
      Conc_Inp : Input;
   begin
      --  Create one inout gate per port.
      Off := W;
      for I in Port_Nbr loop
         Inp := Get_Input (Conc_Inst, I);
         Inp_N := Get_Driver (Inp);
         pragma Assert (Is_Self_Instance (Get_Net_Parent (Inp_N)));
         pragma Assert (Has_One_Connection (Inp_N));
         Inp_W := Get_Width (Inp_N);

         Off := Off - Inp_W;

         Gate := Build_Inout (Ctxt, Inp_W);
         Set_Location (Gate, Loc);

         --  Port
         Disconnect (Inp);
         Connect (Get_Input (Gate, 1), Inp_N);

         --  Driving value.
         if Drv_Val /= No_Net then
            Connect (Get_Input (Gate, 0),
                     Build2_Extract (Ctxt, Drv_Val, Off, Inp_W, Loc));
         end if;

         Gate_O := Get_Output (Gate, 0);

         --  Connect the output of the inout gate.
         --  By default, it is connected to the old concat gate.
         --  But try to follow the net: directly connect the output to inputs
         --  which were connected to an extract gate of the concat gate.
         --  This simplifies the netlist, but also allow direct connections
         --  to user sub-modules.
         Conc_Inp := Get_First_Sink (Inout_O);
         while Conc_Inp /= No_Input loop
            declare
               Sub_Inst : constant Instance := Get_Input_Parent (Conc_Inp);
               Sub_Out : Net;
            begin
               if Get_Id (Sub_Inst) = Id_Extract
                 and then Get_Param_Uns32 (Sub_Inst, 0) = Off
               then
                  Sub_Out := Get_Output (Sub_Inst, 0);
                  if Get_Width (Sub_Out) = Inp_W then
                     Redirect_Inputs (Sub_Out, Gate_O);
                  end if;
               end if;
            end;
            Conc_Inp := Get_Next_Sink (Conc_Inp);
         end loop;

         --  Connect the output of the inout to the concat gate.
         Connect (Inp, Gate_O);

         exit when Off = 0;
      end loop;
   end Replace_Inout_Record_Gate;

   procedure Remove_Inout_Gate (Ctxt : Context_Acc; Inst : Instance) is
   begin
      if Get_Id (Inst) = Id_Iinout then
         --  Remove default value (not used).
         --  The gate could be replaced with an Inout gate.
         Disconnect (Get_Input (Inst, 2));
      end if;

      declare
         Inp : constant Input := Get_Input (Inst, 1);
         P : constant Net := Get_Driver (Inp);
         Out0 : constant Net := Get_Output (Inst, 0);
         P_Parent : constant Instance := Get_Net_Parent (P);
         Conc_Out : Net;
      begin
         if Get_Id (P_Parent) in Concat_Module_Id then
            --  If the input of the inout gate is a concat, it means the gate
            --  is for a split record port.
            --  Add one inout gate per single port.
            Conc_Out := Disconnect_And_Get (Inst, 0);
            Replace_Inout_Record_Gate
              (Ctxt, Inst, P_Parent, Conc_Out, Get_Location (Inst));

            --  Remove the inout gate (redirect output of the concat to
            --  what was connected to the inout gate output).
            Disconnect (Inp);
            Redirect_Inputs (Out0, P);
            Remove_Instance (Inst);
            return;
         end if;

         --  Redirect all the readers of the output of that inout
         --  gate to the port.  This is important so that the inout
         --  port of sub-instances are directly connected to the
         --  inout port rather than going through this inout gate.
         --  This allows a correct vhdl output (as it is difficult
         --  to express a bidirectional assignment).
         if Get_Input_Net (Inst, 0) = No_Net then
            --  If there is no input, also remove the gate.
            Disconnect (Inp);
            Redirect_Inputs (Out0, P);
            Remove_Instance (Inst);
         else
            Redirect_Inputs (Out0, P);
         end if;
      end;
   end Remove_Inout_Gate;

   --  Remove the temporary ioport gate INST and directly connect nets.
   procedure Remove_Ioport_Gate (Inst : Instance)
   is
      N : Net;
      Inp : Input;
   begin
      --  Input 0 'i' is redirected to output 1 'oport'.
      N := Disconnect_And_Get (Inst, 0);
      if N /= No_Net then
         Redirect_Inputs (Get_Output (Inst, 1), N);
      end if;

      --  Input 1 'iport' is redirected to output 0 'o'.
      N := Disconnect_And_Get (Inst, 1);
      Redirect_Inputs (Get_Output (Inst, 0), N);

      --  Remove 'init' connection.
      Inp := Get_Input (Inst, 2);
      if Get_Driver (Inp) /= No_Net then
         Disconnect (Inp);
      end if;

      Remove_Instance (Inst);
   end Remove_Ioport_Gate;

   --  INST is an output gate.  Return True if the output is not driven but
   --  is read.
   function Is_Undriven_Read_Output (Inst : Instance) return Boolean
   is
      Drv : constant Net := Get_Input_Net (Inst, 0);
      O : constant Net := Get_Output (Inst, 0);
   begin
      return Drv /= No_Net
        and then Get_Id (Get_Net_Parent (Drv)) = Id_Const_X
        and then Is_Connected (O)
        and then not Has_One_Connection (O);
   end Is_Undriven_Read_Output;

   --  Replace output gate INST by a signal, so that all the readers get the
   --  same value (which isn't the case if each of them is connected to X).
   procedure Replace_Output_By_Signal
     (Ctxt : Context_Acc; M : Module; Inst : Instance)
   is
      O : constant Net := Get_Output (Inst, 0);
      Self : constant Instance := Get_Self_Instance (M);
      Inp : Input;
      Drv : Net;
      Sig : Net;
      Name : Sname;
   begin
      --  Search the port, for the name of the signal (which must be different
      --  from the name of the port).
      Inp := Get_First_Sink (O);
      while Inp /= No_Input and then Get_Input_Parent (Inp) /= Self loop
         Inp := Get_Next_Sink (Inp);
      end loop;
      if Inp = No_Input then
         Remove_Output_Gate (Inst);
         return;
      end if;

      Name := New_Sname_Version
        (0, Get_Output_Desc (M, Get_Input_Idx (Inp)).Name);
      if Get_Id (Inst) = Id_Ioutput then
         Sig := Build_Isignal (Ctxt, Name, Disconnect_And_Get (Inst, 1));
      else
         Sig := Build_Signal (Ctxt, Name, Get_Width (O));
      end if;
      Copy_Location (Sig, Inst);

      Drv := Disconnect_And_Get (Inst, 0);
      Connect (Get_Input (Get_Net_Parent (Sig), 0), Drv);
      Redirect_Inputs (O, Sig);

      Set_Location (Inst, No_Location);
      Remove_Instance (Inst);
   end Replace_Output_By_Signal;

   --  True if N is a latch or if a part of N is a latch.
   function Is_Latch (N : Net) return Boolean
   is
      Inst : Instance;
   begin
      if N = No_Net then
         return False;
      end if;
      Inst := Get_Net_Parent (N);
      case Get_Id (Inst) is
         when Id_Dlatch =>
            return True;
         when Concat_Module_Id =>
            for I in 1 .. Get_Nbr_Inputs (Inst) loop
               if Is_Latch (Get_Input_Net (Inst, I - 1)) then
                  return True;
               end if;
            end loop;
            return False;
         when others =>
            return False;
      end case;
   end Is_Latch;
   --  INST is an isignal without driver: it is driven by an inout port of an
   --  instance.  So the initial value is the one of that driver.
   procedure Replace_Isignal_By_Signal (Ctxt : Context_Acc; Inst : Instance)
   is
      O : constant Net := Get_Output (Inst, 0);
      Sig : Net;
   begin
      Sig := Build_Signal (Ctxt, Get_Instance_Name (Inst), Get_Width (O));
      Set_Location (Sig, Get_Location (Inst));
      Copy_Instance_Attributes (Get_Net_Parent (Sig), Inst);
      Redirect_Inputs (O, Sig);
      Disconnect (Get_Input (Inst, 1));
      Remove_Instance (Inst);
   end Replace_Isignal_By_Signal;

   procedure Remove_Output_Gates (Ctxt : Context_Acc; M : Module)
   is
      Inst : Instance;
      Next_Inst : Instance;
      Mid : Module_Id;
   begin
      Inst := Get_First_Instance (M);
      while Inst /= No_Instance loop
         Next_Inst := Get_Next_Instance (Inst);

         Mid := Get_Id (Inst);
         case Mid is
            when Id_Output
               | Id_Ioutput
               | Id_Port
               | Id_Enable
               | Id_Nop =>
               --  Keep gates with an attribute.
               if Has_Instance_Attribute (Inst) then
                  null;
               elsif Mid = Id_Output and then Is_Undriven_Read_Output (Inst)
               then
                  Replace_Output_By_Signal (Ctxt, M, Inst);
               elsif Mid = Id_Ioutput
                 and then Is_Latch (Get_Input_Net (Inst, 0))
               then
                  --  Keep the initial value, as a latch has none.
                  Replace_Output_By_Signal (Ctxt, M, Inst);
               else
                  Remove_Output_Gate (Inst);
               end if;
            when Id_Inout
              | Id_Iinout =>
               Remove_Inout_Gate (Ctxt, Inst);
            when Id_Ioport =>
               Remove_Ioport_Gate (Inst);
            when Id_Isignal =>
               if Get_Input_Net (Inst, 0) = No_Net then
                  Replace_Isignal_By_Signal (Ctxt, Inst);
               end if;
            when others =>
               null;
         end case;

         Inst := Next_Inst;
      end loop;
   end Remove_Output_Gates;

   function Has_Keep (Inst : Instance) return Boolean
   is
      Attr : Attribute;
      Val : Pval;
      V, V1 : Logic_32;
   begin
      if not Has_Instance_Attribute (Inst) then
         return False;
      end if;

      Attr := Get_Instance_First_Attribute (Inst);
      while Attr /= No_Attribute loop
         if Get_Attribute_Name (Attr) = Std_Names.Name_Keep then
            Val := Get_Attribute_Pval (Attr);
            case Get_Attribute_Type (Attr) is
               when Param_Pval_Boolean
                  | Param_Pval_Vector =>
                  pragma Assert (Get_Pval_Length (Val) = 1);
                  return Read_Pval (Val, 0) = (1, 0);
               when Param_Pval_String =>
                  if Get_Pval_Length (Val) = 4 * 8 then
                     --  Compare with "true" (case insensitive).
                     V := Read_Pval (Val, 0);
                     V.Val := V.Val and 16#df_df_df_df#;
                     if V = (16#54_52_55_45#, 0) then
                        return True;
                     end if;
                  elsif Get_Pval_Length (Val) = 5 * 8 then
                     --  Compare with "false" (case insensitive).
                     V := Read_Pval (Val, 0);
                     V.Val := V.Val and 16#df_df_df_df#;
                     V1 := Read_Pval (Val, 1);
                     V1.Val := V1.Val and 16#df#;
                     if V = (16#41_4c_53_45#, 0) and then V1 = (16#46#, 0) then
                        return False;
                     end if;
                  end if;
                  Warning_Msg_Synth
                    (Get_Location (Inst),
                     "keep attribute must be 'true' or 'false'");
                  return False;
               when Param_Invalid =>
                  raise Internal_Error;
               when Param_Uns32
                  | Param_Pval_Signed
                  | Param_Pval_Unsigned
                  | Param_Pval_Real
                  | Param_Pval_Time_Ps =>
                  raise Internal_Error;
            end case;
         end if;
         Attr := Get_Attribute_Next (Attr);
      end loop;

      return False;
   end Has_Keep;

   procedure Insert_Mark_And_Sweep (Inspect : in out Instance_Tables.Instance;
                                    Inst : Instance) is
   begin
      if not Get_Mark_Flag (Inst) then
         Set_Mark_Flag (Inst, True);
         Instance_Tables.Append (Inspect, Inst);
      end if;
   end Insert_Mark_And_Sweep;

   procedure Mark_And_Sweep (M : Module)
   is
      --  Table of new gates to be inspected.
      Inspect : Instance_Tables.Instance;

      Num : Uns32;

      Inst : Instance;
      Inp : Input;
   begin
      Instance_Tables.Init (Inspect, 64);

      --  1.  Check instances are not marked.
      --  1.1 Insert assertion gates.
      Inst := Get_First_Instance (M);
      while Inst /= No_Instance loop
         pragma Assert (Get_Mark_Flag (Inst) = False);

         case Get_Id (Inst) is
            when Id_Assert
               | Id_Assume
               | Id_Cover
               | Id_Assert_Cover =>
               Insert_Mark_And_Sweep (Inspect, Inst);
            when Id_Inout
              | Id_Iinout =>
               --  Input 0 is for local assignment.
               --  As the output is not connected, keep the gate if input 0
               --  is.
               if Get_Input (Inst, 0) /= No_Input then
                  Insert_Mark_And_Sweep (Inspect, Inst);
               end if;
            when Id_User_None
               | Id_User_Parameters =>
               --  Always keep user modules.
               Insert_Mark_And_Sweep (Inspect, Inst);
            when Id_Signal
              | Id_Isignal =>
               if Has_Keep (Inst) then
                  Insert_Mark_And_Sweep (Inspect, Inst);
               end if;
            when others =>
               null;
         end case;
         Inst := Get_Next_Instance (Inst);
      end loop;

      --  1.2 Insert output drivers.
      --      This corresponds to the input of the self instance.
      Insert_Mark_And_Sweep (Inspect, Get_Self_Instance (M));

      --  2. While the table is not empty, extract an element and insert
      --     all the input drivers.
      loop
         declare
            Idx : Int32;
            N : Net;
         begin
            Idx := Instance_Tables.Last (Inspect);
            exit when Idx < Instance_Tables.First;
            Inst := Inspect.Table (Idx);
            Instance_Tables.Decrement_Last (Inspect);

            for I in 1 .. Get_Nbr_Inputs (Inst) loop
               N := Get_Input_Net (Inst, I - 1);
               if N /= No_Net then
                  Insert_Mark_And_Sweep (Inspect, Get_Net_Parent (N));
               end if;
            end loop;

            case Get_Id (Inst) is
               when Id_Mem_Rd
                 | Id_Mem_Rd_Sync =>
                  --  When a memory read port is found, mark the whole
                  --  memory.
                  --  FIXME: free unused read ports.
                  declare
                     Inp : Input;
                  begin
                     loop
                        N := Get_Output (Inst, 0);
                        Inp := Get_First_Sink (N);
                        exit when Inp = No_Input;
                        pragma Assert (Get_Next_Sink (Inp) = No_Input);
                        Inst := Get_Input_Parent (Inp);
                        exit when Get_Mark_Flag (Inst);
                        Insert_Mark_And_Sweep (Inspect, Inst);
                        N := Get_Output (Inst, 0);
                     end loop;
                  end;
               when others =>
                  null;
            end case;
         end;
      end loop;

      --  3.  Remove unused instances; unmark used instances.
      Num := 0;
      Instance_Tables.Free (Inspect);
      declare
         Next_Inst : Instance;
         First_Unused : Instance;
         Last_Unused : Instance;
      begin
         First_Unused := No_Instance;
         Last_Unused := No_Instance;

         Extract_All_Instances (M, Inst);
         --  But keep the self-instance.
         pragma Assert (Get_Mark_Flag (Inst));
         Set_Mark_Flag (Inst, False);
         Next_Inst := Get_Next_Instance (Inst);
         Append_Instance (M, Inst);
         Inst := Next_Inst;
         while Inst /= No_Instance loop
            Next_Inst := Get_Next_Instance (Inst);
            if Get_Mark_Flag (Inst) then
               --  Instance was marked, keep it.
               Set_Mark_Flag (Inst, False);
               Append_Instance (M, Inst);
            else
               --  Instance was not marked, disconnect it.
               Num := Num + 1;
               for I in 1 .. Get_Nbr_Inputs (Inst) loop
                  Inp := Get_Input (Inst, I - 1);
                  if Get_Driver (Inp) /= No_Net then
                     --  Disconnect the input.
                     Disconnect (Inp);
                  end if;
               end loop;

               if First_Unused = No_Instance then
                  First_Unused := Inst;
               else
                  Set_Next_Instance (Last_Unused, Inst);
               end if;
               Last_Unused := Inst;
            end if;
            Inst := Next_Inst;
         end loop;

         --  Free unused instances.  This must be done at the end so that
         --  their outputs are disconnected.
         if First_Unused /= No_Instance then
            Set_Next_Instance (Last_Unused, No_Instance);
            loop
               Inst := First_Unused;
               exit when Inst = No_Instance;
               First_Unused := Get_Next_Instance (Inst);
               Set_Next_Instance (Inst, No_Instance);
               Set_Prev_Instance (Inst, No_Instance);
               Free_Instance (Inst);
            end loop;
         end if;
      end;

      if Synth.Flags.Flag_Debug_Stats then
         Simple_IO.Put_Line_Err
           ("clean up:" & Uns32'Image(Num) & " instances removed");
      end if;
   end Mark_And_Sweep;

   procedure Replace_Concat_Null_Inputs (Ctxt : Context_Acc; Inst : Instance)
   is
      use Netlists.Concats;
      Conc : Concat_Type;
      Inp : Input;
      Drv : Net;
      Res : Net;
   begin
      for I in reverse 1 .. Get_Nbr_Inputs (Inst) loop
         Inp := Get_Input (Inst, I - 1);
         Drv := Get_Driver (Inp);
         if Drv /= No_Net then
            Disconnect (Inp);
            if Get_Width (Drv) /= 0 then
               Append (Conc, Drv);
            end if;
         end if;
      end loop;

      Build (Ctxt, Conc, Get_Location (Inst), Res);
      Redirect_Inputs (Get_Output (Inst, 0), Res);
      Set_Location (Inst, No_Location);
      Remove_Instance (Inst);
   end Replace_Concat_Null_Inputs;

   procedure Replace_Null_Inputs (Ctxt : Context_Acc; M : Module)
   is
      Inst, Next_Inst : Instance;
      Drv : Net;
      Inp : Input;
      Null_X : Net;
      Has_Null : Boolean;
   begin
      Null_X := No_Net;

      --  For each sub-instance, including the self one (in order to deal
      --  with null outputs):
      Inst := Get_Self_Instance (M);
      while Inst /= No_Instance loop
         Has_Null := False;
         Next_Inst := Get_Next_Instance (Inst);

         --  For each inputs of the sub-instance:
         for I in 1 .. Get_Nbr_Inputs (Inst) loop
            Inp := Get_Input (Inst, I - 1);
            Drv := Get_Driver (Inp);
            if Drv /= No_Net and then Get_Width (Drv) = 0 then
               if Null_X = No_Net then
                  Null_X := Build_Const_X (Ctxt, 0);
               end if;
               Disconnect (Inp);
               Connect (Inp, Null_X);
               Has_Null := True;
            end if;
         end loop;

         if Has_Null and then Get_Id (Inst) in Gates.Concat_Module_Id then
            Replace_Concat_Null_Inputs (Ctxt, Inst);
         end if;

         Inst := Next_Inst;
      end loop;
   end Replace_Null_Inputs;

end Netlists.Cleanup;
