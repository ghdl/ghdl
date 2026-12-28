--  Inference in synthesis.
--  Copyright (C) 2017 Tristan Gingold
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

with Errorout;

with Netlists.Utils; use Netlists.Utils;
with Netlists.Gates; use Netlists.Gates;
with Netlists.Gates_Ports; use Netlists.Gates_Ports;
with Netlists.Locations; use Netlists.Locations;
with Netlists.Errors; use Netlists.Errors;
with Netlists.Internings;
with Netlists.Concats;
with Netlists.Folds; use Netlists.Folds;
with Netlists.Memories; use Netlists.Memories;

with Synth.Errors; use Synth.Errors;
with Synth.Flags;

package body Netlists.Inference is
   --  DFF inference.
   --  As an initial implementation, the following 'styles' must be
   --  supported:
   --  Note: rising_edge is any clock_edge; '<=' can be ':='.
   --
   --  1)
   --  if rising_edge(clk) then
   --    r <= x;
   --  end if;
   --
   --  2)
   --  if rst = '0' then
   --    r <= x;
   --  elsif rising_edge (clk) then
   --    r <= y;
   --  end if;
   --
   --  3)
   --  wait until rising_edge(clk);
   --   r <= x;
   --  Which is equivalent to 1) when the wait statement is the only and first
   --  statement, as it can be converted to an if statement.
   --
   --  Netlist derived from 1)
   --      +------+
   --      |      |
   --      |   /| |
   --      |  |0+-+
   --  Q --+--+ |
   --         |1+--- D
   --          \|
   --         CLK
   --  This is a memorizing element as there is a loop, the value is changed
   --  to D on a rising edge of the clock.
   --
   --  Netlist derived from 2)
   --      +------------+
   --      |         /| |
   --      |   /|   |0+-+
   --      |  |0+---+ |
   --  Q --+--+ |   |1+----- D
   --         |1+-+  \|
   --          \| | CLK
   --         RST +--------- '0'
   --  This is a memorizing element as there is a loop.  It is an asynchronous
   --  reset as Q is forced to '0' when RST is asserted.

   function Has_Clock (N : Net) return Boolean
   is
      Inst : constant Instance := Get_Net_Parent (N);
   begin
      case Get_Id (Inst) is
         when Edge_Module_Id =>
            return True;
         when Id_And =>
            --  The condition is canonicalized, ie of the form:
            --  CLK and EXPR (as AND gates must be always built with
            --  build2_Canon_And).
            return Get_Id (Get_Input_Instance (Inst, 0)) in Edge_Module_Id;
         when others =>
            return False;
      end case;
   end Has_Clock;

   --  Walk the And-net N, and extract clock (posedge/negedge) if found.
   --  ENABLE is N without the clock.
   --  If not found, CLK and ENABLE are set to No_Net.
   procedure Extract_Clock (N : Net; Clk : out Net; Enable : out Net)
   is
      Inst : constant Instance := Get_Net_Parent (N);
   begin
      Clk := No_Net;
      Enable := No_Net;

      case Get_Id (Inst) is
         when Edge_Module_Id =>
            Clk := N;
         when Id_And =>
            --  Condition should be in the form: CLK and EXPR
            declare
               I0 : constant Net := Get_Input_Net (Inst, 0);
               Inst0 : constant Instance := Get_Net_Parent (I0);
            begin
               if Get_Id (Inst0) in Edge_Module_Id then
                  --  INST is clearly not synthesizable (boolean operation on
                  --  an edge).  Will be removed at the end by
                  --  remove_unused_instances.  Do not remove it now as its
                  --  output may be used by other nets.
                  Clk := I0;
                  Enable := Get_Input_Net (Inst, 1);
                  return;
               end if;
            end;
         when others =>
            null;
      end case;
   end Extract_Clock;

   --  If all the bits of N are constant (N can be an extract or a concat of
   --  constants), return the constant.  Otherwise, return N.
   function Fold_Constant (Ctxt : Context_Acc; N : Net) return Net
   is
      W : constant Width := Get_Width (N);
      Inst : constant Instance := Get_Net_Parent (N);
      Res : Net;
   begin
      if W = 0 or else Get_Id (Inst) not in Id_Extract | Concat_Module_Id then
         return N;
      end if;

      declare
         V : Uns32_Arr (0 .. Natural ((W - 1) / 32)) := (others => 0);
      begin
         for I in 1 .. W loop
            case Get_Const_Bit (N, I - 1) is
               when Const_Bit_0 =>
                  null;
               when Const_Bit_1 =>
                  V (Natural ((I - 1) / 32)) := V (Natural ((I - 1) / 32))
                    or Shift_Left (1, Natural ((I - 1) mod 32));
               when Const_Bit_None =>
                  return N;
            end case;
         end loop;
         Res := Build2_Const_Vec (Ctxt, W, V);
         Set_Location (Res, Get_Location (Inst));
         return Res;
      end;
   end Fold_Constant;

   --  Build the FF or the RAM according to the inputs.
   function Infere_FF_Create (Ctxt       : Context_Acc;
                              Prev_Val   : Net;
                              Off        : Uns32;
                              Last_Mux   : Instance;
                              Init       : Net;
                              Rst        : Net;
                              Rst_Val    : Net;
                              Data       : Net;
                              Els        : Net;
                              Clk        : Net;
                              Clk_Enable : Net;
                              Loc        : Location_Type) return Net
   is
      Ndata : Net;
      Res   : Net;
      Els_Net : Net;
      Els_Inst : Instance;
      Nrst_Val : Net;
   begin
      Els_Net := Els;
      pragma Unreferenced (Els);

      if Off = 0
        and then Rst = No_Net
        and then not Synth.Flags.Flag_Debug_Nomemory1
        and then Can_Infere_RAM (Data, Prev_Val, Els_Net, Clk_Enable)
      then
         --  Maybe it is a RAM.
         Ndata := Infere_RAM (Ctxt, Data, Els_Net, Clk_Enable);
      else
         if Clk_Enable /= No_Net then
            --  If there is a condition with the clock, that's an enable which
            --  keep the previous value if the condition is false.  Add the mux
            --  for it, to create a synchronous enable.
            declare
               Prev : Net;
            begin
               Prev := Build2_Extract
                 (Ctxt, Prev_Val, Off, Get_Width (Data), Loc);

               Ndata := Build_Mux2 (Ctxt, Clk_Enable, Prev, Data);
               Set_Location (Ndata, Loc);
            end;
         else
            Ndata := Data;
         end if;
      end if;

      --  Create the FF.
      if Rst = No_Net then
         --  No async reset
         pragma Assert (Rst_Val = No_Net);

         if Els_Net /= No_Net then
            Els_Inst := Get_Net_Parent (Els_Net);
            if Get_Id (Els_Inst) in Dff_Module_Id
              and then Same_Clock (Clk, Get_Input_Net (Els_Inst, 0))
            then
               Els_Net := No_Net;
            end if;
         end if;

         if Els_Net = No_Net then
            if Init /= No_Net
              and then Get_Id (Get_Net_Parent (Init)) /= Id_Const_X
            then
               Res := Build_Idff (Ctxt, Clk, D => Ndata, Init => Init);
            else
               Res := Build_Dff (Ctxt, Clk, D => Ndata);
            end if;
         else
            if Init /= No_Net then
               Res := Build_Midff (Ctxt, Clk, D => Ndata,
                                   Els => Els_Net, Init => Init);
            else
               Res := Build_Mdff (Ctxt, Clk, D => Ndata, Els => Els_Net);
            end if;
         end if;
      else
         if Els_Net /= No_Net then
            Error_Msg_Netlist
              (Loc, "synchronous code does not expect else part");
         end if;

         --  The reset value is often built from parts of constants.  Use a
         --  constant so that it is a plain asynchronous reset.
         Nrst_Val := Fold_Constant (Ctxt, Rst_Val);

         if Init /= No_Net then
            Res := Build_Iadff (Ctxt, Clk, D => Ndata,
                                Rst => Rst, Rst_Val => Nrst_Val,
                                Init => Init);
         else
            Res := Build_Adff (Ctxt, Clk, D => Ndata,
                               Rst => Rst, Rst_Val => Nrst_Val);
         end if;
      end if;

      Set_Location (Res, Loc);

      --  The output may already be used (if the target is a variable that
      --  is read).  So redirect the net.
      Redirect_Inputs (Get_Output (Last_Mux, 0), Res);
      return Res;
   end Infere_FF_Create;

   --  Push extract after mux2.
   --  This is a kind of reduction.
   procedure Push_Extract (Ctxt : Context_Acc;
                           Val : in out Net;
                           Off : Uns32;
                           Last_Mux : in out Instance;
                           W : Width)
   is
      Inst : constant Instance := Get_Net_Parent (Val);
      Loc : constant Location_Type := Get_Location (Inst);
   begin
      case Get_Id (Inst) is
         when Id_Mux2 =>
            --  There is: extract(mux2(sel, A, B), off)
            --  Create: mux2(sel, extract(A, off), extract(B, off))
            declare
               Res : Net;
               I0, I1 : Net;
               Mux : Instance;
            begin
               I0 := Get_Input_Net (Inst, 1);
               Push_Extract (Ctxt, I0, Off, Last_Mux, W);
               I1 := Get_Input_Net (Inst, 2);
               Push_Extract (Ctxt, I1, Off, Last_Mux, W);
               Res := Build_Mux2 (Ctxt, Get_Input_Net (Inst, 0), I0, I1);
               Mux := Get_Net_Parent (Res);
               Set_Location (Mux, Loc);
               if Inst = Last_Mux then
                  Last_Mux := Mux;
               end if;
               Val := Res;
            end;
         when Concat_Module_Id =>
            --  Select the input if it has all the bits.
            declare
               Ioff : Uns32;
               N : Net;
            begin
               Ioff := Get_Width (Val);
               for I in 1 .. Get_Nbr_Inputs (Inst) loop
                  N := Get_Input_Net (Inst, I - 1);
                  Ioff := Ioff - Get_Width (N);
                  if Off >= Ioff and then Off + W <= Ioff + Get_Width (N) then
                     Val := N;
                     Push_Extract (Ctxt, Val, Off - Ioff, Last_Mux, W);
                     return;
                  end if;
               end loop;
            end;
            Val := Build2_Extract (Ctxt, Val, Off, W, Loc);
         when others =>
            Val := Build2_Extract (Ctxt, Val, Off, W, Loc);
      end case;
   end Push_Extract;

   function Is_Prev_FF_Value (V : Net; Prev_Val : Net; Off : Uns32)
                             return Boolean
   is
      Inst : Instance;
   begin
      if V = Prev_Val then
         return True;
      end if;
      Inst := Get_Net_Parent (V);
      return Get_Id (Inst) = Id_Extract
        and then Get_Param_Uns32 (Inst, 0) = Off
        and then Get_Input_Net (Inst, 0) = Prev_Val;
   end Is_Prev_FF_Value;

   --  Remove the Mux2 and handle the 'else' branch.
   procedure Infere_FF_Mux (Ctxt : Context_Acc;
                            Prev_Val : Net;
                            Off : Uns32;
                            W : Width;
                            Last_Mux : Instance;
                            Off_Mux : Uns32;
                            Els : out Net;
                            Data : out Net)
   is
      Mux_Loc  : constant Location_Type := Get_Location (Last_Mux);
      Sel      : constant Input := Get_Mux2_Sel (Last_Mux);
      I0       : constant Input := Get_Mux2_I0 (Last_Mux);
      I1       : constant Input := Get_Mux2_I1 (Last_Mux);
      Els2     : Net;
      Els_Inst : Instance;
      Els_Clk  : Net;
      Els_En   : Net;
      Els_Data : Net;
      Els_Els  : Net;
      Els_Off  : Uns32;
   begin
      Els := Get_Driver (I0);
      if Is_Prev_FF_Value (Els, Prev_Val, Off_Mux) then
         --  The 'else' part of the mux2 is the logical loop.
         Els := No_Net;
      else
         --  The 'else' part is not a loop.  It should be a second FF for a
         --  DDR (not yet supported) or a true-dual-port RAM.
         Els_Inst := Get_Net_Parent (Els);
         if Get_Id (Els_Inst) = Id_Extract then
            Els_Off := Get_Param_Uns32 (Els_Inst, 0);
            Els2 := Get_Input_Net (Els_Inst, 0);
            Push_Extract (Ctxt, Els2, Els_Off, Els_Inst, Get_Width (Els));
            Els_Inst := Get_Net_Parent (Els2);
         end if;
         if Get_Id (Els_Inst) = Id_Mux2 then
            Extract_Clock (Get_Driver (Get_Mux2_Sel (Els_Inst)),
                           Els_Clk, Els_En);
         else
            Els_Clk := No_Net;
         end if;
         if Els_Clk = No_Net then
            Error_Msg_Netlist
              (Mux_Loc,
               "clocked logic requires clocked logic on else part for net %n",
               (1 => +Get_Net_Parent (Prev_Val)));
            Els := No_Net;
         else
            --  Create and return the DFF.

            --  1. Remove the mux that creates the loop (will be replaced by
            --     the dff).
            Infere_FF_Mux
              (Ctxt, Prev_Val, Off, W, Els_Inst, Els_Off, Els_Els, Els_Data);

            Els := Infere_FF_Create (Ctxt, Prev_Val, Off, Els_Inst, No_Net,
                                     No_Net, No_Net, Els_Data, Els_Els,
                                     Els_Clk, Els_En, Get_Location (Els_Inst));
            Remove_Instance (Els_Inst);
         end if;
      end if;

      Data := Get_Driver (I1);
      if Get_Width (Data) > W then
         Data := Build2_Extract (Ctxt, Data, Off, W, Mux_Loc);
         --  Do not disconnect as this mux is certainly used somewhere else.
      else
         Disconnect (Sel);
         --  Don't try to free driver of I0 as this is Prev_Val or a selection
         --  of it.
         Disconnect (I0);
         --  Don't try to free driver of I1 as it is reconnected.
         Disconnect (I1);
      end if;
   end Infere_FF_Mux;

   --  A Mux2 with a logical loop and a clock has been found.
   --  Determine the kind of FF and extract the asynchronous reset.
   --  Build the FF (or the RAM).
   --
   --  CLOCK_MUX is the mux2 whose input 0 is the loop (so PREV_VAL)
   --  and clock for selector.  It is the last mux of the chain.
   --  There can be previous mux2 for asynchronous set/reset.
   --  OFF_MUX is the offset used for the output of the mux.
   --
   --  The selector of CLOCK_MUX is divided into CLK and CLK_ENABLE.
   --  CLK is a posedge or a negedge, while CLK_ENABLE, if set, is a
   --  synchronous enable.
   --
   --  VAL is the value to be assigned.
   --  PREV_VAL is the output of the gate (signal or output) whose input
   --  should have been VAL (before the DFF is created).  It is also the loop
   --  signal of VAL.
   --  OFF is the offset in PREV_VAL (for partial assignments).
   function Infere_FF (Ctxt : Context_Acc;
                       Val : Net;
                       Prev_Val : Net;
                       Off : Uns32;
                       Clock_Mux : Instance;
                       Off_Mux : Uns32;
                       Clk : Net;
                       Clk_Enable : Net;
                       Loc : Location_Type) return Net
   is
      O : constant Net := Get_Output (Clock_Mux, 0);
      Mux_Loc : constant Location_Type := Get_Location (Clock_Mux);
      W : constant Width := Get_Width (Val);
      Data : Net;
      Res : Net;
      Sig : Instance;
      Init : Net;
      Rst : Net;
      Rst_Val : Net;
      Enable : Net;
      Els : Net;
      Last_Mux : Instance;
      --  Previous mux to be free.
      Prev_Mux : Instance;
   begin
      --  Create and return the DFF.

      --  1. Remove the mux CLOCK_MUX that creates the loop.
      --     Check the ELS branch (for multi-port DFF/RAM)
      Infere_FF_Mux (Ctxt, Prev_Val, Off, W, Clock_Mux, Off_Mux, Els, Data);

      --  If the signal declaration has an initial value, get it.
      Sig := Get_Net_Parent (Prev_Val);
      case Get_Id (Get_Module (Sig)) is
         when Id_Isignal
           | Id_Ioutput =>
            Init := Get_Input_Net (Sig, 1);
         when Id_Iinout =>
            Init := Get_Input_Net (Sig, 2);
         when Id_Ioport =>
            --  The initial value is optional.
            Init := Get_Input_Net (Sig, 2);
         when Id_Signal
           | Id_Output
           | Id_Inout =>
            Init := No_Net;
         when others => raise Internal_Error;
      end case;
      if Init /= No_Net then
         Init := Build2_Extract (Ctxt, Init, Off, W, Loc);
      end if;

      --  As an enable signal, start with the enable extracted from the clock
      --  to handle conditions like: `rising_edge(clk) and en`
      Enable := Clk_Enable;

      --  Look for asynchronous set/reset.  They are muxes before the clock
      --  mux.  In theory, there can be many set/reset with a defined order.
      Rst_Val := No_Net;
      Rst := No_Net;
      declare
         Mux : Instance;
         Sel : Net;
         Last_Out : Net;
         Mux_Not_Rst : Net;
         Mux_Rst : Net;
         Mux_Rst_Val : Net;
         Prev_Input : Input;
         Snk : Input;
         Loop_Off, Prev_Off : Uns32;
      begin
         --  Start from the end (mux2 with clock).
         Loop_Off := Off;
         Prev_Mux := Clock_Mux;

         --  LAST_MUX is the last handled mux and LAST_OUT its output.
         Last_Mux := Clock_Mux;
         Last_Out := O;

         --  Initially, the final output is not connected.  So walk from the
         --  clocked mux until reaching the final output.
         while Last_Out /= Val loop
            Snk := Get_First_Sink (Last_Out);

            --  Search for the right driver.
            Prev_Off := Loop_Off;
            loop
               Mux := Get_Input_Parent (Snk);
               case Get_Id (Mux) is
                  when Id_Nop | Id_Mux2 =>
                     --  End of the loop has been reached.
                     exit;
                  when Id_Extract =>
                     if Get_Param_Uns32 (Mux, 0) = Loop_Off then
                        --  Skip extract.
                        Last_Out := Get_Output (Mux, 0);
                        Mux := Get_Input_Parent (Get_First_Sink (Last_Out));
                        pragma Assert (Get_Id (Mux) = Id_Mux2);
                        Prev_Mux := No_Instance;
                        Loop_Off := 0;
                        exit;
                     end if;
                  when others => raise Internal_Error;
               end case;
               Snk := Get_Next_Sink (Snk);
            end loop;

            --  TODO: improve
            --  Cannot immediately extract the right value (there are multiple
            --  choices).
            declare
               Nxt_Snk : constant Input := Get_Next_Sink (Snk);
               Nxt_Inst : Instance;
               Eloc : Location_Type;
            begin
               if Nxt_Snk /= No_Input then
                  Nxt_Inst := Get_Input_Parent (Nxt_Snk);
                  loop
                     if Get_Id (Nxt_Inst) /= Id_Extract then
                        Eloc := Get_Location (Nxt_Inst);
                     elsif Extract_Overlap (Nxt_Inst, Prev_Off, W) then
                        Eloc := Loc;
                     else
                        exit;
                     end if;
                     --  So an output of a mux2 between the clock_mux and
                     --  the final value is used somewhere else.
                     --  We cannot collapse the asynchronous set/reset.
                     Error_Msg_Netlist
                       (Eloc, "intermediate value of the FF is read");
                     exit;
                  end loop;
               end if;
            end;

            --  Search for the 'right' driver.
            --  if not Has_One_Connection (Last_Out)
            --    and then not Is_Const_Net (Last_Out)
            --  then
            --     --  TODO.
            --     raise Internal_Error;
            --  end if;

            --  The parent must be a mux (it's a chain of muxes).
            if Get_Id (Mux) = Id_Nop then
               --  Should have stopped.
               exit;
            end if;
            pragma Assert (Get_Id (Mux) = Id_Mux2);

            --  Extract the reset condition and the reset value.
            Sel := Get_Driver (Get_Mux2_Sel (Mux));
            Prev_Input := Get_Mux2_I0 (Mux);
            if Get_Driver (Prev_Input) = Last_Out then
               --  Normal reset
               Mux_Rst_Val := Get_Driver (Get_Mux2_I1 (Mux));
               Mux_Rst := Sel;
            else
               --  Inverted reset.
               Prev_Input := Get_Mux2_I1 (Mux);
               pragma Assert (Get_Driver (Prev_Input) = Last_Out);
               Mux_Rst_Val := Get_Driver (Get_Mux2_I0 (Mux));
               Mux_Rst := Build_Monadic (Ctxt, Id_Not, Sel);
            end if;

            --  Disconnect this mux.
            Disconnect (Get_Mux2_I0 (Mux));
            Disconnect (Get_Mux2_I1 (Mux));
            Disconnect (Get_Mux2_Sel (Mux));

            --  Next net to be handled.
            Last_Mux := Mux;
            Last_Out := Get_Output (Mux, 0);

            if Is_Prev_FF_Value (Mux_Rst_Val, Prev_Val, Off) then
               --  The mux is like an enable.  Like in this example, q2 is not
               --  assigned when RST is true:
               --    if rst then
               --      q1 <= '0';
               --    elsif rising_edge(clk) then
               --      q2 <= d2;
               --      q1 <= d1;
               --    end if;

               --  Add the negation of the condition to the enable signal.
               --  Negate the condition for the current reset.
               Mux_Not_Rst := Build_Monadic (Ctxt, Id_Not, Mux_Rst);
               Set_Location (Mux_Not_Rst, Loc);
               if Rst /= No_Net then
                  Rst := Build_Dyadic (Ctxt, Id_And, Rst, Mux_Not_Rst);
                  Set_Location (Rst, Loc);
               end if;
               if Enable = No_Net then
                  Enable := Mux_Not_Rst;
               else
                  Enable := Build_Dyadic (Ctxt, Id_And, Enable, Mux_Not_Rst);
                  Set_Location (Enable, Loc);
               end if;

               if Prev_Mux /= No_Instance then
                  --  Clean up.
                  if not Is_Connected (Get_Output (Prev_Mux, 0)) then
                     --  But do not crash if the intermediate value is reused.
                     Remove_Instance (Prev_Mux);
                  end if;
               end if;
               Prev_Mux := Mux;
            else
               --  Assume this is a reset value.
               --  FIXME: check for no logical loop.

               if Rst = No_Net then
                  --  First async reset condition.

                  --  Keep reset value and condition
                  Rst := Mux_Rst;
                  Rst_Val := Mux_Rst_Val;

                  --  Remove the last mux.  Will free this mux.
                  if Prev_Mux /= No_Instance then
                     if not Is_Connected (Get_Output (Prev_Mux, 0)) then
                        --  But do not crash if the intermediate value
                        --  is reused.
                        Remove_Instance (Prev_Mux);
                     end if;
                  end if;
                  Prev_Mux := Mux;
               else
                  --  New async reset condition.
                  Rst := Build_Dyadic (Ctxt, Id_Or, Mux_Rst, Rst);
                  Copy_Location (Rst, Mux_Rst);

                  --  Use prev_mux to select the reset value.
                  Connect (Get_Mux2_Sel (Prev_Mux), Mux_Rst);
                  Connect (Get_Mux2_I0 (Prev_Mux), Rst_Val);
                  Connect (Get_Mux2_I1 (Prev_Mux), Mux_Rst_Val);

                  --  The reset value is the output of prev_mux.
                  Rst_Val := Get_Output (Prev_Mux, 0);

                  --  Allow to free this mux.
                  Prev_Mux := Mux;
               end if;
            end if;
         end loop;

         pragma Assert (Prev_Mux = No_Instance or else Prev_Mux = Last_Mux);
      end;

      Res := Infere_FF_Create (Ctxt, Prev_Val, Off, Last_Mux, Init,
                               Rst, Rst_Val, Data, Els, Clk, Enable, Mux_Loc);

      if Prev_Mux /= No_Instance then
         Remove_Instance (Prev_Mux);
      end if;

      return Res;
   end Infere_FF;

   --  Whether N is the value of an inout port.  It is used by the port even
   --  if nothing else reads it.
   function Is_Inout_Value (N : Net) return Boolean is
   begin
      return Get_Id (Get_Net_Parent (N)) in Id_Inout | Id_Iinout | Id_Ioport;
   end Is_Inout_Value;

   --  Detect false combinational loop.  They can easily appear when variables
   --  are only used in one branch:
   --    process (all)
   --      variable a : std_logic;
   --    begin
   --      r <= '1';
   --      if sel = '1' then
   --        a := '1';
   --        r <= '0';
   --      end if;
   --    end process;
   --  There is a combinational path from 'a' to 'a' as
   --    a := (sel = '1') ? '1' : a;
   --  But this is a false loop because the value of 'a' is never used.  In
   --  that case, 'a' is assigned to 'x' and all the unused logic will be
   --  removed during clean-up.
   --
   --  Detection is very simple: the closure of readers of 'a' must be only
   --  muxes (which were inserted by controls).
   function Is_False_Loop (Prev_Val : Net) return Boolean
   is
      package Inst_Interning renames
        Netlists.Internings.Dyn_Instance_Interning;
      use Inst_Interning;
      T : Inst_Interning.Instance;

      function Add_From_Net (N : Net) return Boolean
      is
         Inst : Netlists.Instance;
         Inp : Input;
      begin
         Inp := Get_First_Sink (N);
         while Inp /= No_Input loop
            Inst := Get_Input_Parent (Inp);
            case Get_Id (Inst) is
               when Mux_Module_Id
                 | Id_Pmux =>
                  null;
               when others =>
                  return False;
            end case;

            --  Add to T (if not already).
            Get (T, Inst, Inst);

            Inp := Get_Next_Sink (Inp);
         end loop;

         return True;
      end Add_From_Net;

      function Walk_Nets (N : Net) return Boolean
      is
         Inst : Netlists.Instance;
      begin
         --  Put gates that read the value.
         if not Add_From_Net (N) then
            return False;
         end if;

         --  Follow the outputs.
         for I in First_Index .. Index_Type'Last loop
            exit when I > Inst_Interning.Last_Index (T);
            Inst := Get_By_Index (T, I);
            if not Add_From_Net (Get_Output (Inst, 0)) then
               return False;
            end if;
         end loop;

         --  No external readers.
         return True;
      end Walk_Nets;

      Res : Boolean;
   begin
      if Is_Inout_Value (Prev_Val) then
         return False;
      end if;

      Inst_Interning.Init (T);

      Res := Walk_Nets (Prev_Val);

      Inst_Interning.Free (T);

      return Res;
   end Is_False_Loop;

   --  Return 1 if INP is connected to input 1 (i0),
   --  return 2 if INP is connected to input 2 (i1).
   function Get_Mux_Index (Mux : Instance; Inp : Net; Off : Uns32; W : Width)
                          return Port_Idx
   is
      Loff : Uns32;
      N : Net;
      Ninst : Instance;
   begin
      for I in Port_Nbr range 1 .. 2 loop
         N := Get_Input_Net (Mux, I);
         if N = Inp then
            pragma Assert (Off = 0);
            pragma Assert (Get_Width (N) = W);
            return I;
         end if;

         --  Handle one Id_Extract
         Loff := Off;
         Ninst := Get_Net_Parent (N);
         if Get_Id (Ninst) = Id_Extract
           and then Get_Param_Uns32 (Ninst, 0) = Loff
           and then Get_Input_Net (Ninst, 0) = Inp
         then
            return I;
         end if;
      end loop;

      raise Internal_Error;
   end Get_Mux_Index;

   --  Create a latch and merge all the mux2 above the last_mux.
   function Infere_Latch_Create (Ctxt : Context_Acc;
                                 Val : Net;
                                 Prev_Val : Net;
                                 Off : Uns32;
                                 Last_Mux : Instance;
                                 Loc : Location_Type) return Net
   is
      W : constant Width := Get_Width (Val);
      Idx : Port_Idx;
      Res_In : Net;
      Res_En : Net;
      Last : Instance;
      Last_Out : Net;
      Is_First : Boolean;
      Pinp : Input;
      Sel : Net;
      Res : Net;
   begin
      --  Disconnect the last mux.
      --  The selection input will be part of the latch enable logic.
      --  One of the input is the target, will the other is kept for latch
      --  data input.
      Res_En := Disconnect_And_Get (Last_Mux, 0);
      Idx := Get_Mux_Index (Last_Mux, Prev_Val, Off, W);
      if Idx = 2 then
         --  prev_val on pin i1, so data on pin i0, inverted.
         Res_En := Build_Monadic (Ctxt, Id_Not, Res_En);
         Set_Location (Res_En, Loc);
      end if;
      Res_In := Disconnect_And_Get (Last_Mux, 1 + (2 - Idx));
      Disconnect (Get_Input (Last_Mux, Idx));

      --  Build the latch control logic using the select input of the mux2
      --  before the last one.
      Last := Last_Mux;
      Last_Out := Get_Output (Last, 0);
      Is_First := True;

      while Last_Out /= Val loop
         --  Get the previous mux2
         Pinp := Get_First_Sink (Last_Out);
         pragma Assert (Pinp /= No_Input);
         pragma Assert (Get_Next_Sink (Pinp) = No_Input);
         Last := Get_Input_Parent (Pinp);
         pragma Assert (Get_Id (Last) = Id_Mux2);

         Sel := Get_Input_Net (Last, 0);
         --  The output of a mux is used from its first bit.
         Idx := Get_Mux_Index (Last, Last_Out, 0, W);
         if Idx = 2 then
            --  Inverted
            Sel := Build_Monadic (Ctxt, Id_Not, Sel);
            Set_Location (Sel, Loc);
         end if;
         Res_En := Build_Dyadic (Ctxt, Id_Or, Res_En, Sel);
         Set_Location (Res_En, Loc);

         --  For the first mux, redirect input.
         if Is_First then
            Is_First := False;
            Disconnect (Get_Input (Last, Idx));
            Connect (Get_Input (Last, Idx), Res_In);
            Remove_Instance (Last_Mux);
         end if;

         Last_Out := Get_Output (Last, 0);
         Res_In := Last_Out;
      end loop;

      Res := Build_Dlatch (Ctxt, Res_En, Res_In);
      Set_Location (Res, Loc);

      return Res;
   end Infere_Latch_Create;

   --  Return a name for PREV_VAL (the target).
   --  Used in error messages for latches.
   function Get_Prev_Val_Name (Prev_Val : Net) return Sname
   is
      Name : Sname;
   begin
      if Get_Id (Get_Net_Parent (Prev_Val)) = Id_Output then
         --  Outputs are connected to a port.  The port is the first
         --  connection made, so it is the last sink.  Be  more tolerant and
         --  look for the (only) port connected to the output.
         declare
            Inp : Input;
            Inst : Instance;
         begin
            Inp := Get_First_Sink (Prev_Val);
            loop
               pragma Assert (Inp /= No_Input);
               Inst := Get_Input_Parent (Inp);

               --  Handle partial assignment (records).
               while Get_Id (Inst) = Id_Extract loop
                  declare
                     Eout : constant Net := Get_Output (Inst, 0);
                     Einp : constant Input := Get_First_Sink (Eout);
                  begin
                     if Einp /= No_Input
                       and then Get_Next_Sink (Einp) = No_Input
                     then
                        Inst := Get_Input_Parent (Einp);
                     else
                        exit;
                     end if;
                  end;
               end loop;

               if Get_Id (Inst) >= Id_User_None then
                  Name := Get_Output_Desc (Get_Module (Inst),
                                           Get_Input_Idx (Inp)).Name;
                  exit;
               end if;
               Inp := Get_Next_Sink (Inp);
            end loop;
         end;
      elsif Get_Id (Get_Net_Parent (Prev_Val)) in Id_Inout | Id_Iinout then
         --  Input 1 of the gate is the port of the module.
         declare
            Port : constant Net :=
              Get_Input_Net (Get_Net_Parent (Prev_Val), 1);
         begin
            Name := Get_Input_Desc (Get_Module (Get_Net_Parent (Port)),
                                    Get_Output_Idx (Port)).Name;
         end;
      else
         Name := Get_Instance_Name (Get_Net_Parent (Prev_Val));
      end if;

      return Name;
   end Get_Prev_Val_Name;

   function Is_Mux2_Chain (Last_Mux : Instance; Val : Net) return Boolean
   is
      Last : Instance;
      Last_Out : Net;
      Pinp : Input;
   begin
      Last := Last_Mux;

      loop
         Last_Out := Get_Output (Last, 0);
         exit when Last_Out = Val;

         --  Get the previous mux2
         Pinp := Get_First_Sink (Last_Out);
         pragma Assert (Pinp /= No_Input);
         if Get_Next_Sink (Pinp) /= No_Input then
            return False;
         end if;
         Last := Get_Input_Parent (Pinp);
         pragma Assert (Get_Id (Last) = Id_Mux2);
      end loop;

      return True;
   end Is_Mux2_Chain;

   --  Return True iff the W bits of R at offset R_OFF are constant and equal
   --  to L.
   function Same_Const_Bits (L, R : Net; R_Off : Uns32) return Boolean
   is
      B : Const_Bit_Type;
   begin
      for I in 1 .. Get_Width (L) loop
         B := Get_Const_Bit (L, I - 1);
         if B = Const_Bit_None or else B /= Get_Const_Bit (R, R_Off + I - 1)
         then
            return False;
         end if;
      end loop;
      return True;
   end Same_Const_Bits;

   --  VAL is the output of a chain of mux2, ending at LAST_MUX whose other
   --  input is PREV_VAL (with offset OFF).
   --  If all the values assigned are the same constant, return it.  In that
   --  case, the net is either that constant or not yet assigned.
   function Get_Latch_Constant (Val : Net;
                                Prev_Val : Net;
                                Off : Uns32;
                                Last_Mux : Instance) return Net
   is
      W : constant Width := Get_Width (Val);
      Prev_Inst : constant Instance := Get_Net_Parent (Prev_Val);
      Mux : Instance;
      Prev : Net;
      Prev_Off : Uns32;
      N : Net;
      Res : Net;
   begin
      Res := No_Net;
      Mux := Last_Mux;
      Prev := Prev_Val;
      Prev_Off := Off;
      loop
         N := Get_Input_Net (Mux, 3 - Get_Mux_Index (Mux, Prev, Prev_Off, W));
         if Res = No_Net then
            Res := N;
         end if;
         if not Same_Const_Bits (Res, N, 0) then
            return No_Net;
         end if;

         Prev := Get_Output (Mux, 0);
         Prev_Off := 0;
         exit when Prev = Val;
         Mux := Get_Input_Parent (Get_First_Sink (Prev));
      end loop;

      --  The initial value (if any) must be the same.
      case Get_Id (Prev_Inst) is
         when Id_Signal
           | Id_Output =>
            return Res;
         when Id_Isignal
           | Id_Ioutput =>
            if Same_Const_Bits (Res, Get_Input_Net (Prev_Inst, 1), Off) then
               return Res;
            else
               return No_Net;
            end if;
         when others =>
            return No_Net;
      end case;
   end Get_Latch_Constant;

   function Infere_Latch (Ctxt : Context_Acc;
                          Val : Net;
                          Prev_Val : Net;
                          Off : Uns32;
                          Last_Mux : Instance;
                          Loc : Location_Type) return Net
   is
      use Errorout;
      Name : Sname;
      Cst : Net;
   begin
      --  In case of false loop, do not close the loop but assign X.
      if Is_False_Loop (Prev_Val) then
         return Build_Const_X (Ctxt, Get_Width (Val));
      end if;

      --  As the mux2 are modified, they should form a simple chain
      --  (the output of a mux2 is only connected to an input of the mux2
      --  before it).
      if not Is_Mux2_Chain (Last_Mux, Val) then
         Name := Get_Prev_Val_Name (Prev_Val);
         Warning_Msg_Netlist (Warnid_Logic_Loop, Loc,
                              "logical loop for net %n", (1 => +Name));
         return Val;
      end if;

      --  Latch.
      if not Flag_Latches then
         --  Not a latch if only a constant can be stored (like a part of a
         --  register that is only assigned by the asynchronous reset).
         Cst := Get_Latch_Constant (Val, Prev_Val, Off, Last_Mux);
         if Cst /= No_Net then
            Name := Get_Prev_Val_Name (Prev_Val);
            Warning_Msg_Netlist
              (Warnid_Nowrite, Loc,
               "net %n (or a part) only assigned with a constant, no latch",
               (1 => +Name));
            return Cst;
         end if;

         Name := Get_Prev_Val_Name (Prev_Val);
         Error_Msg_Netlist
           (Loc, "latch infered for net %n (use --latches)", (1 => +Name));
      end if;

      return Infere_Latch_Create (Ctxt, Val, Prev_Val, Off, Last_Mux, Loc);
   end Infere_Latch;

   function Infere_Tri (Ctxt : Context_Acc;
                        Val : Net) return Net
   is
      First_Mux : constant Instance := Get_Net_Parent (Val);
      Nsel, N0, N1 : Net;
      Res : Net;
   begin
      --  Infere tri-buf.
      if Get_Id (First_Mux) /= Id_Mux2 then
         return Val;
      end if;

      --  Check for VAL <= SEL ? N1 : 'Z'
      if Get_Id (Get_Input_Instance (First_Mux, 1)) = Id_Const_Z then
         --  Disconnect the mux.
         Nsel := Disconnect_And_Get (First_Mux, 0);
         N0 := Disconnect_And_Get (First_Mux, 1);
         N1 := Disconnect_And_Get (First_Mux, 2);
         --  Build the tri buf.
         Res := Build_Tri (Ctxt, Nsel, N1);
         --  Remove the 'Z' (shouldn't be connected).
         Remove_Instance (Get_Net_Parent (N0));
         --  Copy location.
         Copy_Location (Res, First_Mux);
         --  Redirect tri output.
         Redirect_Inputs (Get_Output (First_Mux, 0), Res);
         Remove_Instance (First_Mux);
         return Res;
      else
         return Val;
      end if;
   end Infere_Tri;

   --  Find the longest chain of mux starting from VAL with a final input
   --  of PREV_VAL (assigned at OFF), or until a mux selected by a clock.
   --  Such a chain means this is a memorising element.
   --  RES is the last mux in the chain, DIST the number of mux in the chain.
   procedure Find_Longest_Loop (Val : Net;
                                Prev_Val : Net;
                                Off : Uns32;
                                Res : out Instance;
                                Res_Off : out Uns32;
                                Dist : out Integer)
   is
      Inst : Instance;
      Nval : Net;
   begin
      Inst := Get_Net_Parent (Val);
      Nval := Val;

      pragma Unreferenced (Val);

      Res_Off := Off;

      --  Skip extract (if any).
      --  An extract before the loop means only a part of the memoryzing
      --   element is used (the other part can be later overwritten).
      --  An extract at the end of the loop is expected when the memoryzing
      --   element is only for a part of a signal.
      if Get_Id (Inst) = Id_Extract then
         declare
            E_Src : constant Net := Get_Input_Net (Inst, 0);
            E_Off : constant Uns32 := Get_Param_Uns32 (Inst, 0);
            E_W : constant Width := Get_Width (E_Src);
            V_W : constant Width := Get_Width (Nval);
         begin
            --  Must contain enough bits for Val.
            --  (but not wider than Prev_Val)
            if E_Off <= Off
              and then E_Off + E_W >= Off + V_W
              and then E_W <= Get_Width (Prev_Val)
            then
               Nval := E_Src;
               Inst := Get_Net_Parent (Nval);
               --  Adjust the offset.
               Res_Off := Off - E_Off;
            end if;
         end;
      end if;

      if Get_Id (Inst) = Id_Mux2 then
         declare
            Res0, Res1 : Instance;
            Res_Off0, Res_Off1 : Uns32;
            Dist0, Dist1 : Integer;
         begin
            if Has_Clock (Get_Driver (Get_Mux2_Sel (Inst))) then
               --  Mux selected by a clock, simply check this is really
               --  a memorizing element (ie, there is a loop).
               Find_Longest_Loop
                 (Get_Driver (Get_Mux2_I0 (Inst)), Prev_Val, Res_Off,
                 Res0, Res_Off0, Dist0);
               if Dist0 >= 0 then
                  Res := Inst;
                  Dist := 1;
               else
                  Res := No_Instance;
                  Dist := -1;
               end if;
            else
               --  Get the minimum of both paths.
               Find_Longest_Loop
                 (Get_Driver (Get_Mux2_I0 (Inst)), Prev_Val, Off,
                  Res0, Res_Off0, Dist0);
               Find_Longest_Loop
                 (Get_Driver (Get_Mux2_I1 (Inst)), Prev_Val, Off,
                  Res1, Res_Off1, Dist1);
               --  Input1 has an higher priority than input0 in case
               --  the selector is a clock.
               --  FIXME: improve algorithm.
               if Dist1 > Dist0 then
                  Dist := Dist1 + 1;
                  Res_Off := Res_Off1;
                  if Dist1 > 0 then
                     Res := Res1;
                  else
                     Res := Inst;
                  end if;
               elsif Dist0 >= 0 then
                  Dist := Dist0 + 1;
                  Res_Off := Res_Off0;
                  if Dist0 > 0 then
                     Res := Res0;
                  else
                     Res := Inst;
                  end if;
               else
                  pragma Assert (Dist1 < 0 and Dist0 < 0);
                  Res := No_Instance;
                  Dist := -1;
               end if;
            end if;
         end;
      elsif Nval = Prev_Val and then Res_Off = 0 then
         --  Found it!
         Res := No_Instance;
         Dist := 0;
      else
         Res := No_Instance;
         Dist := -1;
      end if;
   end Find_Longest_Loop;

   --  Whether N, through muxes and concatenations, depends on PREV_VAL.  SEEN
   --  contains the instances already walked.
   function Has_Feedback (N : Net;
                          Prev_Val : Net;
                          Seen : in out
                            Netlists.Internings.Dyn_Instance_Interning.Instance)
                          return Boolean
   is
      use Netlists.Internings.Dyn_Instance_Interning;
      Inst : constant Instance := Get_Net_Parent (N);
      Last : constant Index_Type'Base := Last_Index (Seen);
      Idx : Index_Type;
   begin
      if N = Prev_Val then
         return True;
      end if;
      Get_Index (Seen, Inst, Idx);
      if Idx <= Last then
         return False;
      end if;
      case Get_Id (Inst) is
         when Id_Mux2 =>
            return Has_Feedback (Get_Input_Net (Inst, 1), Prev_Val, Seen)
              or else Has_Feedback
                        (Get_Input_Net (Inst, 2), Prev_Val, Seen);
         when Id_Extract =>
            return Has_Feedback (Get_Input_Net (Inst, 0), Prev_Val, Seen);
         when Concat_Module_Id =>
            for I in 1 .. Get_Nbr_Inputs (Inst) loop
               if Has_Feedback (Get_Input_Net (Inst, I - 1), Prev_Val, Seen)
               then
                  return True;
               end if;
            end loop;
            return False;
         when others =>
            return False;
      end case;
   end Has_Feedback;

   --  Return a concatenation with a feedback between VAL and the clock muxes
   --  (if any).  Such a concatenation hides the loop.
   function Find_Loop_Concat
     (N : Net;
      Prev_Val : Net;
      Seen : in out Netlists.Internings.Dyn_Instance_Interning.Instance;
      Feed : in out Netlists.Internings.Dyn_Instance_Interning.Instance)
     return Instance
   is
      use Netlists.Internings.Dyn_Instance_Interning;
      Inst : constant Instance := Get_Net_Parent (N);
      Last : constant Index_Type'Base := Last_Index (Seen);
      Idx : Index_Type;
      Res : Instance;
   begin
      Get_Index (Seen, Inst, Idx);
      if Idx <= Last then
         return No_Instance;
      end if;
      case Get_Id (Inst) is
         when Id_Mux2 =>
            if Has_Clock (Get_Driver (Get_Mux2_Sel (Inst))) then
               return No_Instance;
            end if;
            Res := Find_Loop_Concat
              (Get_Input_Net (Inst, 1), Prev_Val, Seen, Feed);
            if Res = No_Instance then
               Res := Find_Loop_Concat
                 (Get_Input_Net (Inst, 2), Prev_Val, Seen, Feed);
            end if;
            return Res;
         when Concat_Module_Id =>
            if Has_Feedback (N, Prev_Val, Feed) then
               return Inst;
            end if;
            return No_Instance;
         when others =>
            return No_Instance;
      end case;
   end Find_Loop_Concat;

   --  Remove the muxes and concatenations which are no more used.
   procedure Remove_Unused (N : Net)
   is
      Inst : constant Instance := Get_Net_Parent (N);
      Nbr : Port_Nbr;
   begin
      if Is_Connected (N) then
         return;
      end if;
      case Get_Id (Inst) is
         when Id_Mux2 =>
            Nbr := 3;
         when Id_Extract =>
            Nbr := 1;
         when Concat_Module_Id =>
            Nbr := Get_Nbr_Inputs (Inst);
         when others =>
            return;
      end case;
      --  One input at a time, as a net may be used by several of them.
      for I in 1 .. Nbr loop
         Remove_Unused (Disconnect_And_Get (Inst, I - 1));
      end loop;
      Remove_Instance (Inst);
   end Remove_Unused;

   function Infere (Ctxt : Context_Acc;
                    Val : Net;
                    Off : Uns32;
                    Prev_Val : Net;
                    Loc : Location_Type) return Net;

   --  Infere separately the parts of VAL defined by the inputs of CAT, and
   --  concatenate the results.
   function Infere_Parts (Ctxt : Context_Acc;
                          Val : Net;
                          Off : Uns32;
                          Prev_Val : Net;
                          Cat : Instance;
                          Loc : Location_Type) return Net
   is
      Nbr : constant Port_Nbr := Get_Nbr_Inputs (Cat);
      Parts : array (1 .. Nbr) of Net;
      Offs : array (1 .. Nbr) of Uns32;
      Concat : Netlists.Concats.Concat_Type;
      Last_Mux : Instance;
      Poff : Uns32;
      W : Width;
      Res : Net;
   begin
      --  The first input of CAT is the most significant part.
      Poff := 0;
      for I in reverse Parts'Range loop
         W := Get_Width (Get_Input_Net (Cat, I - 1));
         Offs (I) := Poff;
         Parts (I) := Val;
         Last_Mux := No_Instance;
         Push_Extract (Ctxt, Parts (I), Poff, Last_Mux, W);
         Poff := Poff + W;
      end loop;

      for I in reverse Parts'Range loop
         Netlists.Concats.Append
           (Concat,
            Infere (Ctxt, Parts (I), Off + Offs (I), Prev_Val, Loc));
      end loop;
      Netlists.Concats.Build (Ctxt, Concat, Loc, Res);

      --  VAL may also be read, for example when the target is a variable.
      Redirect_Inputs (Val, Res);
      Remove_Unused (Val);
      return Res;
   end Infere_Parts;

   --  To be called when there is an assignment to a signal/output of VAL and
   --  the previous value is PREV_VAL (an Id_Signal or Id_Output).
   --  If there is a loop, infere a dff or a latch or emit an error.
   --
   --  This function is called by Infere_Pass, when synthesis of the module
   --  is complete.  So PREV_VAL won't be reused anywhere else.  If
   --   PREV_VAL is only used in VAL, this is a closed logic that could be
   --   ignored.
   --
   --  VAL is the value to be assigned to a wire at offset OFF.
   --  Note: PREV_VAL is the wire gate, so with full width and no offset.
   function Infere (Ctxt : Context_Acc;
                    Val : Net;
                    Off : Uns32;
                    Prev_Val : Net;
                    Loc : Location_Type) return Net
   is
      pragma Assert (Val /= No_Net);
      pragma Assert (Prev_Val /= No_Net);
      First_Mux, Last_Mux : Instance;
      Last_Off : Uns32;
      Len : Integer;
      Sel : Input;
      Clk : Net;
      Enable : Net;
      Val2 : Net;
      Res : Net;
   begin
      if Get_First_Sink (Prev_Val) = No_Input then
         --  PREV_VAL is never read, so there cannot be any loop.
         --  This is an important optimization for control signals.
         return Val;
      end if;

      --  Infere tri-buf.
      Res := Infere_Tri (Ctxt, Val);
      if Res /= Val then
         return Res;
      end if;

      First_Mux := Get_Net_Parent (Val);

      if Has_One_Connection (Prev_Val) and then not Is_Connected (Val)
        and then not Is_Inout_Value (Prev_Val)
      then
         --  Value is not used, to be removed.  Do not try to infere anything.
         --  Conditions:
         --   * Prev_val must be connected once (to create a loop).
         --   * Val must not be connected (for variables).
         --   * Not an inout port.
         return Val;
      end if;

      --  A concatenation between VAL and the clock hides the loops: handle
      --  separately each of its parts.
      if Get_Id (First_Mux) = Id_Mux2 then
         declare
            use Netlists.Internings.Dyn_Instance_Interning;
            Seen, Feed : Netlists.Internings.Dyn_Instance_Interning.Instance;
            Cat : Instance;
         begin
            Init (Seen);
            Init (Feed);
            Cat := Find_Loop_Concat (Val, Prev_Val, Seen, Feed);
            Free (Seen);
            Free (Feed);
            if Cat /= No_Instance then
               return Infere_Parts (Ctxt, Val, Off, Prev_Val, Cat, Loc);
            end if;
         end;
      end if;

      --  Detect latches in case.
      --  TODO: too simple!
      if not Flag_Latches and then Get_Id (First_Mux) = Id_Pmux then
         if not Is_False_Loop (Prev_Val) then
            for I in 1 .. Get_Nbr_Inputs (First_Mux) - 1 loop
               if Get_Input_Net (First_Mux, I) = Prev_Val then
                  Error_Msg_Netlist
                    (Loc, "latch infered for net %n (use --latches)",
                    (1 => +Get_Prev_Val_Name (Prev_Val)));
               end if;
            end loop;
         end if;
         return Val;
      end if;

      --  Find memorizing elememt.
      Find_Longest_Loop (Val, Prev_Val, Off, Last_Mux, Last_Off, Len);
      if Len <= 0 then
         --  No logical loop or self assignment.
         return Val;
      end if;

      --  Because of the extract gate, the muxes may be reused for
      --  another DFF or latch, but maybe slightly different (more or
      --  less async reset, ...).
      --  Duplicate the muxes construct to do inference only for VAL.
      --  The extract are pushed around this new construct.
      First_Mux := Get_Net_Parent (Val);
      if Get_Id (First_Mux) = Id_Extract then
         pragma Assert (Get_Param_Uns32 (First_Mux, 0) = Off);
         Val2 := Get_Input_Net (First_Mux, 0);
         Push_Extract (Ctxt, Val2, Off, Last_Mux, Get_Width (Val));
         Last_Off := Off;
      else
         Val2 := Val;
      end if;

      pragma Unreferenced (Val);

      --  So there is a logical loop.
      Sel := Get_Mux2_Sel (Last_Mux);
      Extract_Clock (Get_Driver (Sel), Clk, Enable);
      if Clk = No_Net then
         --  No clock -> latch or combinational loop
         Res := Infere_Latch (Ctxt, Val2, Prev_Val, Off, Last_Mux, Loc);
      else
         --  Clock -> FF
         First_Mux := Get_Net_Parent (Val2);
         pragma Assert (Get_Id (First_Mux) = Id_Mux2);

         Res := Infere_FF (Ctxt, Val2, Prev_Val, Off, Last_Mux, Last_Off,
                           Clk, Enable, Loc);
      end if;

      return Res;
   end Infere;

   --  INST is a mux2 of a condition chain.
   --  Return the input that is not 0.  Could be either a mux2 or a const.
   function Find_Condition_Chain_Next (Inst : Instance) return Instance
   is
      Mux_In0, Mux_In1 : Net;
      In0_Inst, In1_Inst : Instance;
   begin
      Mux_In0 := Get_Input_Net (Inst, 1);
      In0_Inst := Get_Net_Parent (Mux_In0);

      Mux_In1 := Get_Input_Net (Inst, 2);
      In1_Inst := Get_Net_Parent (Mux_In1);

      if Get_Id (In0_Inst) /= Id_Const_UB32 then
         --  The other input must be const 0.
         pragma Assert (Get_Id (In1_Inst) = Id_Const_UB32
                          and then Get_Param_Uns32 (In1_Inst, 0) = 0);
         return In0_Inst;
      else
         --  Either both are const, or the other input must be const 0.
         if Get_Id (In1_Inst) = Id_Const_UB32 then
            --  Both are const.  Return the const 1.
            if Get_Param_Uns32 (In1_Inst, 0) = 0 then
               pragma Assert (Get_Param_Uns32 (In0_Inst, 0) = 1);
               return In0_Inst;
            else
               pragma Assert (Get_Param_Uns32 (In1_Inst, 0) = 1);
               pragma Assert (Get_Param_Uns32 (In0_Inst, 0) = 0);
               return In1_Inst;
            end if;
         end if;

         pragma Assert (Get_Param_Uns32 (In0_Inst, 0) = 0);
         return In1_Inst;
      end if;
   end Find_Condition_Chain_Next;

   --  VAL is a chain of mux2 that define the conditions to enable assertions.
   function Infere_Assert (Ctxt : Context_Acc;
                           Val : Net;
                           En_Gate : Net;
                           Loc : Location_Type) return Net
   is
      Inst       : Instance;
      First_Inst : Instance;
      Last_Inst  : Instance;
      Clk, En    : Net;
      Areset     : Net;
      One        : Net;
   begin
      --  Extract clock (if any) from VAL.  Return VAL is no clock.
      First_Inst := Get_Net_Parent (Val);
      Inst := First_Inst;
      loop
         case Get_Id (Inst) is
            when Id_Mux2 =>
               null;
            when Id_Const_UB32
               | Id_Pmux =>
               return Val;
            when others => raise Internal_Error;
         end case;
         Extract_Clock (Get_Input_Net (Inst, 0), Clk, En);
         exit when Clk /= No_Net;

         --  No clock.  Try the father.
         Inst := Find_Condition_Chain_Next (Inst);
      end loop;

      --  INST is the mux2 with clock CLK.

      --  Extract enable and asynchronous reset (if any).
      Last_Inst := Inst;
      Areset := No_Net;
      Inst := First_Inst;
      while Inst /= Last_Inst loop
         declare
            Cond : Net;
            Next_Inst : Instance;
         begin
            Cond := Get_Input_Net (Inst, 0);

            --  Find the next mux.
            Next_Inst := Find_Condition_Chain_Next (Inst);

            --  If the next mux is in1, negate COND.
            if Next_Inst = Get_Net_Parent (Get_Input_Net (Inst, 2)) then
               Cond := Build_Monadic (Ctxt, Id_Not, Cond);
               Set_Location (Cond, Loc);
            end if;

            --  'And' COND to Areset.
            Areset := Build2_And (Ctxt, Areset, Cond, Loc);

            Inst := Next_Inst;
         end;
      end loop;

      --  Same for LAST_INST, but check it is on in1.
      declare
         Next_Inst : Instance;
      begin
         Next_Inst := Find_Condition_Chain_Next (Last_Inst);
         if Next_Inst /= Get_Net_Parent (Get_Input_Net (Inst, 2)) then
            Error_Msg_Netlist
              (+Last_Inst, "assertion checked on else branch of an edge");
            return Val;
         end if;

         En := Build2_And (Ctxt, En, Get_Output (Next_Inst, 0), Loc);
      end;

      One := Build_Const_UB32 (Ctxt, 1, 1);

      --  Build an idff/iadff for each condition of the assertions.
      --  The caller will connect the returned value (En) to the enable gate.
      declare
         En_Inp : Input;
         Assert_Inp : Input;
         N : Net;
         Dff : Net;
      begin
         En_Inp := Get_First_Sink (En_Gate);
         pragma Assert (En_Inp /= No_Input);
         while En_Inp /= No_Input loop
            --  The Enable gate is connected to an implication.
            Inst := Get_Input_Parent (En_Inp);
            pragma Assert (Get_Id (Inst) = Id_Not);
            N := Get_Output (Inst, 0);
            pragma Assert (Has_One_Connection (N));
            Inst := Get_Input_Parent (Get_First_Sink (N));
            pragma Assert (Get_Id (Inst) = Id_Or);

            N := Get_Output (Inst, 0);
            pragma Assert (Has_One_Connection (N));
            Inst := Get_Input_Parent (Get_First_Sink (N));

            pragma Assert (Get_Id (Inst) = Id_Assert);

            Assert_Inp := Get_Input (Inst, 0);
            Disconnect (Assert_Inp);

            if Areset = No_Net then
               Dff := Build_Idff (Ctxt, Clk, N, One);
            else
               Dff := Build_Iadff (Ctxt, Clk, N, Areset, One, One);
            end if;
            Set_Location (Dff, Loc);

            Connect (Assert_Inp, Dff);

            En_Inp := Get_Next_Sink (En_Inp);
         end loop;
      end;

      return En;
   end Infere_Assert;

   procedure Infere_On_Port (Ctxt : Context_Acc;
                             Port : Input;
                             Off : Uns32;
                             Outp : Net;
                             Inst : Instance)
   is
      Drv : constant Net := Get_Driver (Port);
      Res : Net;
   begin
      Disconnect (Port);
      Res := Infere (Ctxt, Drv, Off, Outp, Get_Location (Inst));
      Connect (Port, Res);
   end Infere_On_Port;

   --  INST is a signal (or similar, like a port).
   --  Try to infere on that signal.
   procedure Infere_On_Signal (Ctxt : Context_Acc; Inst : Instance)
   is
      Outp : constant Net := Get_Output (Inst, 0);
      --  Input of the signal
      Inpp : constant Input := Get_Input (Inst, 0);
      --  Driver for the input
      Inpd : constant Net := Get_Driver (Inpp);
      Drv : Instance;
   begin
      if Inpd = No_Net then
         --  Signal not driven.
         return;
      end if;

      --  Instance driving the signal.
      Drv := Get_Net_Parent (Inpd);
      case Get_Id (Drv) is
         when Id_Mem_Multiport =>
            --  So, multiple driver.
            Infere_On_Port (Ctxt, Get_Input (Drv, 0), 0, Outp, Inst);
            Infere_On_Port (Ctxt, Get_Input (Drv, 1), 0, Outp, Inst);
         when Concat_Module_Id =>
            declare
               Off : Uns32;
               Concp : Input;
            begin
               Off := Get_Width (Outp);
               for I in 1 .. Get_Nbr_Inputs (Drv) loop
                  Concp := Get_Input (Drv, I - 1);
                  Off := Off - Get_Width (Get_Driver (Concp));
                  Infere_On_Port (Ctxt, Concp, Off, Outp, Inst);
               end loop;
               pragma Assert (Off = 0);
            end;
         when others =>
            Infere_On_Port (Ctxt, Get_Input (Inst, 0), 0, Outp, Inst);
      end case;
   end Infere_On_Signal;

   procedure Infere_Pass (Ctxt : Context_Acc; M : Module)
   is
      Inst, Next_Inst : Instance;
   begin
      Inst := Get_First_Instance (M);
      while Inst /= No_Instance loop
         Next_Inst := Get_Next_Instance (Inst);
         case Get_Id (Inst) is
            when Id_Output
              | Id_Ioutput
              | Id_Inout
              | Id_Iinout
              | Id_Ioport
              | Id_Signal
              | Id_Isignal =>
               Infere_On_Signal (Ctxt, Inst);
            when others =>
               null;
         end case;
         Inst := Next_Inst;
      end loop;
   end Infere_Pass;

   --  Whether N, a clock edge or a condition on it, only drives clocks (or
   --  assertions).
   function Only_Drives_Clocks (N : Net) return Boolean
   is
      Inp : Input;
      Inst : Instance;
   begin
      Inp := Get_First_Sink (N);
      while Inp /= No_Input loop
         Inst := Get_Input_Parent (Inp);
         case Get_Id (Inst) is
            when Dff_Module_Id
              | Id_Mdff
              | Id_Midff =>
               if Get_Input_Idx (Inp) /= 0 then
                  return False;
               end if;
            when Id_Mem_Rd_Sync
              | Id_Mem_Wr_Sync =>
               if Get_Input_Idx (Inp) /= 2 then
                  return False;
               end if;
            when Id_Assert
              | Id_Assume
              | Id_Cover
              | Id_Assert_Cover =>
               null;
            when Dyadic_Module_Id
              | Monadic_Module_Id
              | Compare_Module_Id =>
               --  A condition: clock and enable, or part of an assertion.
               if not Only_Drives_Clocks (Get_Output (Inst, 0)) then
                  return False;
               end if;
            when others =>
               return False;
         end case;
         Inp := Get_Next_Sink (Inp);
      end loop;
      return True;
   end Only_Drives_Clocks;

   procedure Check_Clock_Edges (M : Module)
   is
      Inst : Instance;
   begin
      Inst := Get_First_Instance (M);
      while Inst /= No_Instance loop
         if Get_Id (Inst) in Edge_Module_Id
           and then not Only_Drives_Clocks (Get_Output (Inst, 0))
         then
            Error_Msg_Netlist
              (Get_Location (Inst),
               "cannot infer a flip-flop for this clock edge");
         end if;
         Inst := Get_Next_Instance (Inst);
      end loop;
   end Check_Clock_Edges;

end Netlists.Inference;
