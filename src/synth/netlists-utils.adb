--  Netlist utilities (composed of a few calls).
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

with Mutils;

with Netlists.Gates; use Netlists.Gates;


package body Netlists.Utils is
   function Get_Nbr_Inputs (Inst : Instance) return Port_Nbr
   is
      M : constant Module := Get_Module (Inst);
   begin
      case Get_Id (M) is
         when Id_Concatn
           | Id_Pmux =>
            return Port_Nbr (Get_Param_Uns32 (Inst, 0));
         when others =>
            if Is_Self_Instance (Inst) then
               return Get_Nbr_Outputs (M);
            else
               return Get_Nbr_Inputs (M);
            end if;
      end case;
   end Get_Nbr_Inputs;

   function Get_Nbr_Outputs (Inst : Instance) return Port_Nbr
   is
      M : constant Module := Get_Module (Inst);
   begin
      if Is_Self_Instance (Inst) then
         return Get_Nbr_Inputs (M);
      else
         return Get_Nbr_Outputs (M);
      end if;
   end Get_Nbr_Outputs;

   function Get_Nbr_Params (Inst : Instance) return Param_Nbr
   is
      M : constant Module := Get_Module (Inst);
   begin
      case Get_Id (M) is
         when Id_Const_Bit =>
            return Param_Nbr ((Get_Width (Get_Output (Inst, 0)) + 31) / 32);
         when Id_Const_Log =>
            return Param_Nbr
              (2 * ((Get_Width (Get_Output (Inst, 0)) + 31) / 32));
         when others =>
            return Get_Nbr_Params (M);
      end case;
   end Get_Nbr_Params;

   function Get_Param_Desc
     (Inst : Instance; Param : Param_Idx) return Param_Desc is
   begin
      return Get_Param_Desc (Get_Module (Inst), Param);
   end Get_Param_Desc;

   function Get_Id (Inst : Instance) return Module_Id is
   begin
      return Get_Id (Get_Module (Inst));
   end Get_Id;

   function Get_Output_Name (M : Module; I : Port_Idx) return Sname is
   begin
      return Get_Output_Desc (M, I).Name;
   end Get_Output_Name;

   --  GCOV_EXCL_START (called by libghdl)

   function Get_Input_Name (M : Module; I : Port_Idx) return Sname is
   begin
      return Get_Input_Desc (M, I).Name;
   end Get_Input_Name;

   function Get_Input_Width (M : Module; I : Port_Idx) return Width is
   begin
      return Get_Input_Desc (M, I).W;
   end Get_Input_Width;

   function Get_Output_Width (M : Module; I : Port_Idx) return Width is
   begin
      return Get_Output_Desc (M, I).W;
   end Get_Output_Width;

   function Get_Inout_Flag (M : Module; I : Port_Idx) return Boolean is
   begin
      return Get_Input_Desc (M, I).Dir = Port_Inout;
   end Get_Inout_Flag;

   function Get_Param_Name (M : Module; I : Param_Idx) return Sname is
   begin
      return Get_Param_Desc (M, I).Name;
   end Get_Param_Name;

   function Get_Param_Type (M : Module; I : Param_Idx) return Param_Type is
   begin
      return Get_Param_Desc (M, I).Typ;
   end Get_Param_Type;

   --  GCOV_EXCL_STOP

   function Get_Input_Net (Inst : Instance; Idx : Port_Idx) return Net is
   begin
      return Get_Driver (Get_Input (Inst, Idx));
   end Get_Input_Net;

   function Get_Input_Instance (Inst : Instance; Idx : Port_Idx)
                               return Instance is
   begin
      return Get_Net_Parent (Get_Input_Net (Inst, Idx));
   end Get_Input_Instance;

   function Is_Const_Net (N : Net) return Boolean is
   begin
      if Get_Width (N) = 0 then
         return True;
      end if;
      return Get_Id (Get_Net_Parent (N)) in Constant_Defined_Module_Id;
   end Is_Const_Net;

   function Get_Net_Uns64 (N : Net) return Uns64
   is
      Inst : constant Instance := Get_Net_Parent (N);
   begin
      case Get_Id (Inst) is
         when Id_Const_UB32 =>
            declare
               Va : constant Uns32 := Get_Param_Uns32 (Inst, 0);
               Wd : constant Width := Get_Width (N);
            begin
               --  There must not be any garbage.
               pragma Assert (Shift_Right (Va, Natural (Wd)) = 0);
               return Uns64 (Va);
            end;
         when Id_Const_SB32 =>
            declare
               Va : constant Uns32 := Get_Param_Uns32 (Inst, 0);
               Wd : constant Natural := Natural (Get_Width (N));
               Res : Uns64;
            begin
               Res := Uns64 (Va);
               Res := Shift_Left (Res, 64 - Wd);
               Res := Shift_Right_Arithmetic (Res, 64 - Wd);
               return Res;
            end;
         when Id_Const_Bit =>
            declare
               Wd : constant Natural := Natural (Get_Width (N));
               Res : Uns64;
               V : Uns32;
            begin
               Res := 0;
               for I in 0 .. (Wd - 1) / 32 loop
                  V := Get_Param_Uns32 (Inst, Param_Idx (I));
                  if V /= 0 and I >= 2 then
                     raise Internal_Error;
                  end if;
                  Res := Res or Shift_Left (Uns64 (V), 32 * I);
               end loop;
               return Res;
            end;
         when others =>
            if Get_Width (N) = 0 then
               return 0;
            end if;
            raise Internal_Error;
      end case;
   end Get_Net_Uns64;

   function Skip_Signal (N : Net) return Net
   is
      Inst : constant Instance := Get_Net_Parent (N);
   begin
      case Get_Id (Inst) is
         when Id_Signal =>
            return Get_Input_Net (Inst, 0);
         when others =>
            return N;
      end case;
   end Skip_Signal;

   function Is_Connected (O : Net) return Boolean is
   begin
      return Get_First_Sink (O) /= No_Input;
   end Is_Connected;

   function Has_One_Connection (O : Net) return Boolean
   is
      Inp : Input;
   begin
      Inp := Get_First_Sink (O);
      if Inp = No_Input then
         --  No connection.
         return False;
      end if;
      Inp := Get_Next_Sink (Inp);
      return Inp = No_Input;
   end Has_One_Connection;

   function Disconnect_And_Get (I : Input) return Net
   is
      N : Net;
   begin
      N := Get_Driver (I);
      if N /= No_Net then
         Disconnect (I);
      end if;
      return N;
   end Disconnect_And_Get;

   function Disconnect_And_Get (Inst : Instance; I : Port_Idx) return Net is
   begin
      return Disconnect_And_Get (Get_Input (Inst, I));
   end Disconnect_And_Get;

   --  DEPTH is the maximum number of gates to cross.
   function Same_Net_Depth (L, R : Net; Depth : Natural) return Boolean is
   begin
      if L = R then
         --  Obvious case.
         return True;
      end if;

      if Get_Width (L) /= Get_Width (R) then
         --  Must have the same width.
         return False;
      end if;

      if Depth = 0 then
         --  Too complex.
         return False;
      end if;

      declare
         Linst : constant Instance := Get_Net_Parent (L);
         Rinst : constant Instance := Get_Net_Parent (R);
      begin
         if Get_Id (Linst) /= Get_Id (Rinst) then
            return False;
         end if;
         case Get_Id (Linst) is
            when Dyadic_Module_Id
              | Monadic_Module_Id
              | Shift_Rotate_Module_Id
              | Compare_Module_Id
              | Reduce_Module_Id
              | Concat_Module_Id
              | Mux_Module_Id
              | Truncate_Module_Id
              | Extend_Module_Id
              | Id_Extract
              | Id_Dyn_Extract
              | Id_Memidx
              | Id_Const_UB32
              | Id_Const_SB32 =>
               --  Combinational gates (which are not shared).
               --  When index is extended from a subtype, extracted from a
               --  record or is the result of an expression.
               null;
            when others =>
               return False;
         end case;

         if Get_Nbr_Inputs (Linst) /= Get_Nbr_Inputs (Rinst) then
            return False;
         end if;
         for I in 1 .. Get_Nbr_Params (Linst) loop
            if Get_Param_Uns32 (Linst, I - 1) /= Get_Param_Uns32 (Rinst, I - 1)
            then
               return False;
            end if;
         end loop;
         for I in 1 .. Get_Nbr_Inputs (Linst) loop
            if not Same_Net_Depth (Get_Input_Net (Linst, I - 1),
                                   Get_Input_Net (Rinst, I - 1),
                                   Depth - 1)
            then
               return False;
            end if;
         end loop;
         return True;
      end;
   end Same_Net_Depth;

   function Same_Net (L, R : Net) return Boolean is
   begin
      return Same_Net_Depth (L, R, 8);
   end Same_Net;

   function Same_Clock (L, R : Net) return Boolean
   is
      Linst : constant Instance := Get_Net_Parent (L);
      Rinst : constant Instance := Get_Net_Parent (R);
   begin
      if Get_Id (Linst) /= Get_Id (Rinst) then
         return False;
      end if;
      pragma Assert (Get_Id (Linst) in Edge_Module_Id);
      return Same_Net (Get_Input_Net (Linst, 0),
                       Get_Input_Net (Rinst, 0));
   end Same_Clock;

   function Extract_Overlap (Extr_Inst : Instance; Off : Uns32; W : Width)
                            return Boolean
   is
      Ext_Off : constant Uns32 := Get_Param_Uns32 (Extr_Inst, 0);
      Ext_W : constant Width := Get_Width (Get_Output (Extr_Inst, 0));
   begin
      return Off + W > Ext_Off and Ext_Off + Ext_W > Off;
   end Extract_Overlap;

   procedure Copy_Instance_Attributes (Dest : Instance; Src : Instance)
   is
      Attr : Attribute;
   begin
      Attr := Get_Instance_First_Attribute (Src);
      while Attr /= No_Attribute loop
         Set_Instance_Attribute (Dest,
                                 Get_Attribute_Name (Attr),
                                 Get_Attribute_Type (Attr),
                                 Get_Attribute_Pval (Attr));
         Attr := Get_Attribute_Next (Attr);
      end loop;
   end Copy_Instance_Attributes;

   --  Extract the first user submodule.
   function Extract_Main_User_Module (Top : Module) return Module
   is
      Main : Module;
   begin
      Main := Get_First_Sub_Module (Top);
      while Get_Id (Main) < Id_User_None loop
         Main := Get_Next_Sub_Module (Main);
      end loop;
      return Main;
   end Extract_Main_User_Module;

   function Clog2 (W : Width) return Width is
   begin
      return Uns32 (Mutils.Clog2 (Uns64 (W)));
   end Clog2;

   function Is_Pow2 (W : Width) return Boolean is
   begin
      return (W and (W - 1)) = 0;
   end Is_Pow2;
   function Get_Const_Bit (N : Net; Off : Uns32) return Const_Bit_Type
   is
      function To_Const_Bit (Word : Uns32; O : Uns32) return Const_Bit_Type is
      begin
         if (Shift_Right (Word, Natural (O)) and 1) = 1 then
            return Const_Bit_1;
         else
            return Const_Bit_0;
         end if;
      end To_Const_Bit;

      Inst : Instance;
      O : Uns32;
      Idx : Param_Idx;
      W : Width;
      Inp : Net;
   begin
      Inst := Get_Net_Parent (N);
      O := Off;
      loop
         Idx := Param_Idx (O / 32);
         case Get_Id (Inst) is
            when Id_Extract =>
               O := O + Get_Param_Uns32 (Inst, 0);
               Inst := Get_Input_Instance (Inst, 0);
            when Concat_Module_Id =>
               --  The last input is the least significant one.
               for I in reverse 1 .. Get_Nbr_Inputs (Inst) loop
                  Inp := Get_Input_Net (Inst, Port_Idx (I - 1));
                  W := Get_Width (Inp);
                  exit when O < W;
                  O := O - W;
               end loop;
               Inst := Get_Net_Parent (Inp);
            when Id_Const_UB32 =>
               if O >= 32 then
                  return Const_Bit_0;
               end if;
               return To_Const_Bit (Get_Param_Uns32 (Inst, 0), O);
            when Id_Const_SB32 =>
               return To_Const_Bit
                 (Get_Param_Uns32 (Inst, 0), Uns32'Min (O, 31));
            when Id_Const_UL32 =>
               if O >= 32 then
                  return Const_Bit_0;
               elsif To_Const_Bit (Get_Param_Uns32 (Inst, 1), O) = Const_Bit_1
               then
                  return Const_Bit_None;
               end if;
               return To_Const_Bit (Get_Param_Uns32 (Inst, 0), O);
            when Id_Const_Bit =>
               return To_Const_Bit (Get_Param_Uns32 (Inst, Idx), O mod 32);
            when Id_Const_Log =>
               if To_Const_Bit (Get_Param_Uns32 (Inst, 2 * Idx + 1), O mod 32)
                 = Const_Bit_1
               then
                  return Const_Bit_None;
               end if;
               return To_Const_Bit
                 (Get_Param_Uns32 (Inst, 2 * Idx), O mod 32);
            when others =>
               return Const_Bit_None;
         end case;
      end loop;
   end Get_Const_Bit;

end Netlists.Utils;
