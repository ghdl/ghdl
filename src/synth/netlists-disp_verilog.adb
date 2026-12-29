--  Disp a netlist in verilog.
--  Copyright (C) 2021 Tristan Gingold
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

with Outputs; use Outputs;
with Types_Utils; use Types_Utils;
with Files_Map;
with Name_Table;

with Netlists.Utils; use Netlists.Utils;
with Netlists.Iterators; use Netlists.Iterators;
with Netlists.Gates; use Netlists.Gates;
with Netlists.Locations;
with Netlists.Disp_Common; use Netlists.Disp_Common;
with Netlists.Rename;

package body Netlists.Disp_Verilog is
   Flag_Merge_Lit : constant Boolean := True;
   Flag_Merge_Edge : constant Boolean := True;

   --  Wires/regs/parameters of size 0 are not possible in verilog.
   --  Do not display them.
   Flag_Null_Wires : constant Boolean := False;

   --  Also display the location of instances as "src" attributes, in the
   --  format used by yosys, so that tools reading the netlist can refer
   --  to the original sources.
   Flag_Src_Attribute : constant Boolean := True;

   procedure Put_Type (W : Width) is
   begin
      if W > 1 then
         Wr ("[");
         Wr_Uns32 (W - 1);
         Wr (":0] ");
      end if;
   end Put_Type;

   procedure Put_Name (N : Sname) is
   begin
      Disp_Common.Put_Name (N, Language_Verilog);
   end Put_Name;

   --  Write the name of a user module, which may be a verilog keyword.
   procedure Put_Module_Name (Name : Sname) is
   begin
      if Get_Sname_Kind (Name) = Sname_User
        and then Get_Sname_Prefix (Name) = No_Sname
        and then Netlists.Rename.Is_Verilog_Keyword (Get_Sname_Suffix (Name))
      then
         Wr ("\");
         Put_Name (Name);
         Wr (" ");
      else
         Put_Name (Name);
      end if;
   end Put_Module_Name;

   procedure Disp_Net_Name (N : Net) is
   begin
      Disp_Common.Disp_Net_Name (N, Language_Verilog);
   end Disp_Net_Name;

   procedure Disp_Pval_Vector (Pv : Pval)
   is
      Pvlen : constant Uns32 := Get_Pval_Length (Pv);
   begin
      if Pvlen = 0 then
         Wr ('"');
         Wr ('"');
      else
         Wr_Uns32 (Pvlen);
         Wr ("'b");
         Disp_Pval_Binary_Digits (Pv);
      end if;
   end Disp_Pval_Vector;

   --  If DRV drives a single Id_Nop return the output of the Nop gate.
   --  This gate is used to simple rename the output.
   function Is_Nop_Drv (Drv : Net) return Net
   is
      Inp : Input;
      Parent : Instance;
   begin
      Inp := Get_First_Sink (Drv);
      if Inp = No_Input then
         --  Not connected.
         return No_Net;
      end if;
      if Get_Next_Sink (Inp) /= No_Input then
         --  Not a single output.
         return No_Net;
      end if;

      Parent := Get_Input_Parent (Inp);
      case Get_Id (Parent) is
         when Id_Nop
           | Id_Signal =>
            return Get_Output (Parent, 0);
         when others =>
            return No_Net;
      end case;
   end Is_Nop_Drv;

   --  Return True iff the driver for INP is the output of a user defined
   --  module which only drives INP
   function Has_Single_User_Driver (Inp : Input) return Boolean
   is
      O : constant Net := Get_Driver (Inp);
      Inst : Instance;
   begin
      if O = No_Net then
         return False;
      end if;
      if Get_First_Sink (O) /= Inp
        or else Get_Next_Sink (Inp) /= No_Input
      then
         --  Not a single driver.
         return False;
      end if;
      Inst := Get_Net_Parent (O);
      if Is_Self_Instance (Inst) then
         return False;
      end if;
      if Get_Id (Inst) < Id_User_None then
         return False;
      end if;
      return True;
   end Has_Single_User_Driver;

   procedure Disp_Binary_Lit (Va : Uns32; Zx : Uns32; Wd : Width) is
   begin
      Wr_Uns32 (Wd);
      Wr ("'b");
      Disp_Binary_Digits (Va, Zx, Natural (Wd));
   end Disp_Binary_Lit;

   procedure Disp_Const_Bit (Inst : Instance)
   is
      W : constant Width := Get_Width (Get_Output (Inst, 0));
      Nd : constant Width := W / 32;
      Ld : constant Natural := Natural (W mod 32);
   begin
      Wr_Uns32 (W);
      Wr ("'b");
      if Ld > 0 then
         Disp_Binary_Digits (Get_Param_Uns32 (Inst, Param_Idx (Nd)), 0, Ld);
      end if;
      for I in reverse 1 .. Nd loop
         Disp_Binary_Digits
           (Get_Param_Uns32 (Inst, Param_Idx (I - 1)), 0, 32);
      end loop;
   end Disp_Const_Bit;

   procedure Disp_Const_Log (Inst : Instance)
   is
      W : constant Width := Get_Width (Get_Output (Inst, 0));
      Nd : constant Width := W / 32;
      Ld : constant Natural := Natural (W mod 32);
   begin
      Wr_Uns32 (W);
      Wr ("'b");
      if Ld > 0 then
         Disp_Binary_Digits (Get_Param_Uns32 (Inst, Param_Idx (2 * Nd)),
                             Get_Param_Uns32 (Inst, Param_Idx (2 * Nd + 1)),
                             Ld);
      end if;
      for I in reverse 1 .. Nd loop
         Disp_Binary_Digits
           (Get_Param_Uns32 (Inst, Param_Idx (2 * (I - 1))),
            Get_Param_Uns32 (Inst, Param_Idx (2 * (I - 1)) + 1),
            32);
      end loop;
   end Disp_Const_Log;

   procedure Disp_X_Lit (W : Width; C : Character) is
   begin
      Wr_Uns32 (W);
      Wr ("'b");
      Wr (C);
   end Disp_X_Lit;

   procedure Disp_Extract (Inst : Instance);

   procedure Disp_Constant_Inline (Inst : Instance)
   is
      Imod : constant Module := Get_Module (Inst);
      O : constant Net := Get_Output (Inst, 0);
   begin
      case Get_Id (Imod) is
         when Id_Const_UB32 =>
            Disp_Binary_Lit (Get_Param_Uns32 (Inst, 0), 0,  Get_Width (O));
         when Id_Const_SB32 =>
            Wr_Uns32 (Get_Width (O));
            Wr ("'b");
            Disp_Binary_Digits_Signed
              (Get_Param_Uns32 (Inst, 0), Natural (Get_Width (O)));
         when Id_Const_UL32 =>
            Disp_Binary_Lit (Get_Param_Uns32 (Inst, 0),
                             Get_Param_Uns32 (Inst, 1),
                             Get_Width (O));
         when Id_Const_Z =>
            Disp_X_Lit (Get_Width (O), 'Z');
         when Id_Const_X =>
            Disp_X_Lit (Get_Width (O), 'X');
         when Id_Const_Bit =>
            Disp_Const_Bit (Inst);
         when Id_Const_Log =>
            Disp_Const_Log (Inst);
         when Id_Extract =>
            Disp_Extract (Inst);
         when others => raise Internal_Error;
      end case;
   end Disp_Constant_Inline;

   procedure Disp_Attributes (Attrs : Attribute)
   is
      Attr : Attribute;
      Val : Pval;
   begin
      Wr ("(* ");
         Attr := Attrs;
         loop
            Put_Id (Get_Attribute_Name (Attr));
            Wr ('=');
            Val := Get_Attribute_Pval (Attr);
            case Get_Attribute_Type (Attr) is
               when Param_Pval_String =>
                  Disp_Pval_String (Val, Language_Verilog);
               when others =>
                  Disp_Pval_Vector (Val);
            end case;
            Attr := Get_Attribute_Next (Attr);
            exit when Attr = No_Attribute;
            Wr (", ");
         end loop;
         Wr (" *) ");
   end Disp_Attributes;

   --  Display the location of INST as a "src" attribute instance followed
   --  by a space, or nothing if INST has no location.
   --  The format is the one used by yosys: (* src="FILE:LINE.COL" *)
   procedure Disp_Src_Attribute (Inst : Instance)
   is
      Loc : constant Location_Type := Locations.Get_Location (Inst);
      File : Name_Id;
      Line : Positive;
      Col : Natural;
   begin
      if not Flag_Src_Attribute or else Loc = No_Location then
         return;
      end if;
      Files_Map.Location_To_Position (Loc, File, Line, Col);
      Wr ("(* src=""");
      --  The file name is within a string literal.
      for C of Name_Table.Image (File) loop
         if C = '"' or C = '\' then
            Wr ('\');
         end if;
         Wr (C);
      end loop;
      Wr (':');
      Wr_Uns32 (Uns32 (Line));
      Wr ('.');
      Wr_Uns32 (Uns32 (Col));
      Wr (""" *) ");
   end Disp_Src_Attribute;

   --  Display the location and the attributes of INST (if any).
   --  The user attributes are last, so that a user "src" attribute wins.
   procedure Disp_Instance_Attributes (Inst : Instance) is
   begin
      Disp_Src_Attribute (Inst);
      if Has_Instance_Attribute (Inst) then
         Disp_Attributes (Get_Instance_First_Attribute (Inst));
      end if;
   end Disp_Instance_Attributes;

   procedure Disp_Instance_Gate (Inst : Instance)
   is
      Imod : constant Module := Get_Module (Inst);
      Idx : Port_Idx;
      Drv : Net;
      Max_Idx : Port_Idx;
      Name : Sname;
      First : Boolean;
      Param : Param_Desc;
      Desc : Port_Desc;
      Drv_Inst : Instance;
   begin
      Wr ("  ");

      Disp_Instance_Attributes (Inst);

      --  Gate name
      Name := Get_Module_Name (Imod);
      if Get_Id (Imod) < Id_User_None then
         Wr (" gate_");
         pragma Assert (Get_Sname_Kind (Name) = Sname_System);
         Put_Id (Get_Sname_Suffix (Name));
      else
         Put_Module_Name (Name);
      end if;

      if Get_Nbr_Params (Imod) /= 0 then
         Wr_Line (" #(");
         for P in 1 .. Get_Nbr_Params (Inst) loop
            Param := Get_Param_Desc (Imod, P - 1);
            if P > 1 then
               Wr_Line (",");
            end if;
            Wr ("    .");
            Put_Interface_Name (Param.Name, Language_Vhdl);
            Wr ("(");
            case Param.Typ is
               when Param_Uns32 =>
                  Wr_Uns32 (Get_Param_Uns32 (Inst, P - 1));
               when Param_Pval_String =>
                  Disp_Pval_String
                    (Get_Param_Pval (Inst, P - 1), Language_Verilog);
               when Param_Pval_Vector
                 | Param_Pval_Time_Ps
                 | Param_Pval_Boolean =>
                  Disp_Pval_Vector (Get_Param_Pval (Inst, P - 1));
               when Param_Pval_Signed =>
                  Disp_Pval_Signed (Get_Param_Pval (Inst, P - 1));
               when Param_Pval_Unsigned =>
                  Disp_Pval_Unsigned (Get_Param_Pval (Inst, P - 1));
               when Param_Pval_Real =>
                  Disp_Pval_Fp64 (Get_Param_Pval (Inst, P - 1));
               when Param_Invalid =>
                  Wr ("*invalid*");
            end case;
            Wr (")");
         end loop;
         Wr_Line (")");
         Wr ("    ");
      else
         Wr (" ");
      end if;

      --  Instance name
      Put_Instance_Name (Get_Instance_Name (Inst), Language_Verilog);
      Wr_Line (" (");

      First := True;
      --  Inputs
      Idx := 0;
      Max_Idx := Get_Nbr_Inputs (Imod);
      for I of Inputs (Inst) loop
         Drv := Get_Driver (I);
         if Flag_Null_Wires or else Get_Width (Drv) /= 0 then
            if First then
               First := False;
            else
               Wr_Line (",");
            end if;
            Wr ("    ");
            if Idx < Max_Idx then
               Wr (".");
               Put_Interface_Name
                 (Get_Input_Desc (Imod, Idx).Name, Language_Verilog);
               Wr ("(");
            end if;
            Drv_Inst := Get_Net_Parent (Drv);
            if Get_Id (Drv_Inst) in Constant_Module_Id then
               --  An inout port cannot be connected to a value: it was not
               --  connected, leave it empty.
               if not (Idx < Max_Idx and then Get_Inout_Flag (Imod, Idx)) then
                  Disp_Constant_Inline (Drv_Inst);
               end if;
            elsif Get_Id (Drv_Inst) = Id_Extract
              and then Idx < Max_Idx
              and then Get_Inout_Flag (Imod, Idx)
            then
               --  An inout port must be connected to the net itself:
               --  through a wire assigned from the slice, the values driven
               --  by the instance would not reach the net.
               Disp_Extract (Drv_Inst);
            else
               Disp_Net_Name (Drv);
            end if;
            if Idx < Max_Idx then
               Wr (")");
            end if;
         end if;
         Idx := Idx + 1;
      end loop;
      --  Outputs
      Idx := 0;
      for O of Outputs_Iterate (Inst) loop
         Desc := Get_Output_Desc (Imod, Idx);
         Idx := Idx + 1;
         if Flag_Null_Wires or else Desc.W /= 0 then
            if First then
               First := False;
            else
               Wr_Line (",");
            end if;
            Wr ("    .");
            Put_Interface_Name (Desc.Name, Language_Verilog);
            Wr ("(");
            declare
               I : Input;
               Nop : Net;
            begin
               I := Get_First_Sink (O);
               if I /= No_Input then
                  --  Output is connected.
                  if Direct_Conn_Output (Inst, O) then
                     declare
                        I_Inst : constant Instance := Get_Input_Parent (I);
                        I_M : constant Module := Get_Module (I_Inst);
                        I_Idx : constant Port_Idx := Get_Input_Idx (I);
                     begin
                        Put_Name (Get_Output_Desc (I_M, I_Idx).Name);
                     end;
                  else
                     Nop := Is_Nop_Drv (O);
                     if Nop /= No_Net then
                        --  Output has been renamed.
                        Disp_Net_Name (Nop);
                     else
                        Disp_Net_Name (O);
                     end if;
                  end if;
               end if;
            end;
            Wr (")");
         end if;
      end loop;
      Wr_Line (");");
   end Disp_Instance_Gate;

   procedure Disp_Const_Bit (Inst : Instance; Off : Uns32)
   is
      Val : Uns32;
      Zx : Uns32;
   begin
      case Get_Id (Inst) is
         when Id_Const_Bit =>
            Zx := 0;
            Val := Get_Param_Uns32 (Inst, Param_Idx (Off / 32));
            Val := Shift_Right (Val, Natural (Off mod 32)) and 1;
         when Id_Const_Log =>
            Zx := Get_Param_Uns32 (Inst, 2 * Param_Idx (Off / 32) + 1);
            Zx := Shift_Right (Zx, Natural (Off mod 32)) and 1;
            Val := Get_Param_Uns32 (Inst, 2 * Param_Idx (Off / 32));
            Val := Shift_Right (Val, Natural (Off mod 32)) and 1;
         when Id_Const_UB32 =>
            Zx := 0;
            if Off < 32 then
               Val := Get_Param_Uns32 (Inst, 0);
               Val := Shift_Right (Val, Natural (Off mod 32)) and 1;
            else
               Val := 0;
            end if;
         when Id_Const_SB32 =>
            Zx := 0;
            Val := Get_Param_Uns32 (Inst, 0);
            Val := Shift_Right (Val, Natural (Uns32'Min (Off, 31))) and 1;
         when Id_Const_UL32 =>
            if Off < 32 then
               Val := Get_Param_Uns32 (Inst, 0);
               Val := Shift_Right (Val, Natural (Off mod 32)) and 1;
               Zx := Get_Param_Uns32 (Inst, 1);
               Zx := Shift_Right (Zx, Natural (Off mod 32)) and 1;
            else
               Val := 0;
               Zx := 0;
            end if;
         when Id_Const_X =>
            Zx := 1;
            Val := 1;
         when others => raise Internal_Error;
      end case;
      Wr (Bchar (Zx * 2 + Val));
   end Disp_Const_Bit;

   procedure Disp_Memory_Init
     (Mem : Instance; Val : Net; W : Width; Depth : Width)
   is
      Inst : constant Instance := Get_Net_Parent (Val);
   begin
      case Get_Id (Inst) is
         when Id_Const_X =>
            return;
         when others =>
            null;
      end case;

      Wr_Line ("  initial begin");
      for I in reverse 0 .. Depth - 1 loop
         Wr ("    ");
         Put_Name (Get_Instance_Name (Mem));
         Wr ("[");
         Wr_Uns32 (I);
         Wr ("] = ");
         Wr_Uns32 (W);
         Wr ("'b");
         for J in reverse 0 .. W - 1 loop
            Disp_Const_Bit (Inst, I * W + J);
         end loop;
         Wr_Line (";");
      end loop;
      Wr_Line ("    end");
   end Disp_Memory_Init;

   --  Return True if constant INST is connected to an instance that needs
   --  a name.  In that case, a signal will be created and driven.
   function Need_Signal (Inst : Instance) return Boolean
   is
      O : constant Net := Get_Output (Inst, 0);
      I : Input;
   begin
      if not Flag_Null_Wires and then Get_Width (O) = 0 then
         return False;
      end if;

      I := Get_First_Sink (O);
      while I /= No_Input loop
         if Need_Name (Get_Input_Parent (I)) then
            return True;
         end if;
         I := Get_Next_Sink (I);
      end loop;
      return False;
   end Need_Signal;

   type Conv_Type is
     (Conv_None, Conv_Unsigned, Conv_Signed, Conv_Edge, Conv_Const);

   procedure Disp_Net_Expr (N : Net; Inst : Instance; Conv : Conv_Type)
   is
      Net_Inst : Instance;
   begin
      if N = No_Net then
         Wr ("<unassigned>");
         return;
      end if;

      Net_Inst := Get_Net_Parent (N);
      if Flag_Merge_Lit
        and then Get_Id (Net_Inst) in Constant_Module_Id
        and then not Need_Name (Inst)
      then
         case Conv is
            when Conv_None
              | Conv_Const =>
               Disp_Constant_Inline (Net_Inst);
            when Conv_Unsigned =>
               Wr ("$unsigned(");
               Disp_Constant_Inline (Net_Inst);
               Wr (")");
            when Conv_Signed =>
               Wr ("$signed(");
               Disp_Constant_Inline (Net_Inst);
               Wr (")");
            when Conv_Edge => raise Internal_Error; --  Not expected
         end case;
      else
         case Conv is
            when Conv_None =>
               Disp_Net_Name (N);
            when Conv_Edge =>
               case Edge_Module_Id (Get_Id (Net_Inst)) is
                  when Id_Posedge =>
                     Wr ("posedge ");
                  when Id_Negedge =>
                     Wr ("negedge ");
               end case;
               Disp_Net_Name (Get_Input_Net (Net_Inst, 0));
            when Conv_Const =>
               Disp_Constant_Inline (Net_Inst);
            when Conv_Unsigned =>
               Wr ("$unsigned(");
               Disp_Net_Name (N);
               Wr (")");
            when Conv_Signed =>
               Wr ("$signed(");
               Disp_Net_Name (N);
               Wr (")");
         end case;
      end if;
   end Disp_Net_Expr;

   NL : constant Character := ASCII.LF;

   type Uns32_Array is array (Natural range <>) of Uns32;
   No_Uns32_Arr : constant Uns32_Array := (1 .. 0 => 0);

   --  Template:
   --  \[C]AN
   --   C: conversion  u: unsigned, s: signed, f: force logic, C: const
   --   A: argument    o: output, i: input, n: value, p: parameter, l: label
   --                  a: src attribute (location of INST)
   --   N: argument number (0-9)
   procedure Disp_Template
     (S : String; Inst : Instance; Val : Uns32_Array := No_Uns32_Arr)
   is
      I : Positive;
      C : Character;
      Idx : Natural;
      N : Net;
      Conv : Conv_Type;
      V : Uns32;
   begin
      I := S'First;
      while I <= S'Last loop
         C := S (I);
         --  Escape character.
         if C = '\' then
            I := I + 1;
            --  Conversion (optional).
            case S (I) is
               when 'u' =>
                  Conv := Conv_Unsigned;
                  I := I + 1;
               when 's' =>
                  Conv := Conv_Signed;
                  I := I + 1;
               when 'e' =>
                  Conv := Conv_Edge;
                  I := I + 1;
               when 'C' =>
                  Conv := Conv_Const;
                  I := I + 1;
               when others =>
                  Conv := Conv_None;
            end case;
            Idx := Character'Pos (S (I + 1)) - Character'Pos ('0');
            case S (I) is
               when 'o' =>
                  pragma Assert (Conv = Conv_None);
                  N := Get_Output (Inst, Port_Idx (Idx));
                  Disp_Net_Name (N);
               when 'i' =>
                  N := Get_Input_Net (Inst, Port_Idx (Idx));
                  Disp_Net_Expr (N, Inst, Conv);
               when 'n' =>
                  V := Val (Idx);
                  Wr_Uns32 (V);
               when 'p' =>
                  V := Get_Param_Uns32 (Inst, Param_Idx (Idx));
                  case Conv is
                     when Conv_None
                       | Conv_Unsigned =>
                        Wr_Uns32 (V);
                     when Conv_Signed =>
                        Wr_Int32 (To_Int32 (V));
                     when Conv_Edge | Conv_Const => raise Internal_Error;
                  end case;
               when 'l' =>
                  pragma Assert (Idx = 0);
                  pragma Assert (Conv = Conv_None);
                  Put_Name (Get_Instance_Name (Inst));
               when 'a' =>
                  pragma Assert (Idx = 0);
                  pragma Assert (Conv = Conv_None);
                  Disp_Src_Attribute (Inst);
               when others => raise Internal_Error;
            end case;

            I := I + 2;
         else
            Wr (C);
            I := I + 1;
         end if;
      end loop;
   end Disp_Template;

   procedure Disp_Extract (Inst : Instance)
   is
      O : constant Net := Get_Output (Inst, 0);
      I : constant Net := Get_Input_Net (Inst, 0);
      Wd : constant Width := Get_Width (O);
      Off : constant Uns32 := Get_Param_Uns32 (Inst, 0);
   begin
      Disp_Template ("\i0", Inst);
      if Get_Width (I) > 1 then
         --  If width is 1, the signal is declared as a scalar and
         --  therefore cannot be indexed.
         if Wd > 1 then
            Disp_Template ("[\n0:\n1]", Inst,
                           (0 => Off + Wd - 1, 1 => Off));
         elsif Wd = 1 then
            Disp_Template ("[\n0]", Inst, (0 => Off));
         else
            Disp_Template (" (-1 downto 0)", Inst);
         end if;
      end if;
   end Disp_Extract;

   --  Return True if synchronous memory ports A and B (Id_Mem_Rd_Sync or
   --  Id_Mem_Wr_Sync) are clocked by the same edge of the same clock.
   function Same_Mem_Clock (A, B : Instance) return Boolean
   is
      Ca : constant Net := Get_Input_Net (A, 2);
      Cb : constant Net := Get_Input_Net (B, 2);
      Ea, Eb : Instance;
   begin
      if Ca = Cb then
         return True;
      end if;
      Ea := Get_Net_Parent (Ca);
      Eb := Get_Net_Parent (Cb);
      return Get_Id (Ea) in Edge_Module_Id
        and then Get_Id (Ea) = Get_Id (Eb)
        and then Get_Input_Net (Ea, 0) = Get_Input_Net (Eb, 0);
   end Same_Mem_Clock;

   --  Return True if a synchronous read port follows a write port with the
   --  same clock in the chain starting at PORTS.  That read must return the
   --  data just written (write-first).
   function Has_Read_After_Write (Ports : Net) return Boolean
   is
      Wr_Port, Rd_Port : Net;
      Wr_Inst, Rd_Inst : Instance;
   begin
      Wr_Port := Ports;
      loop
         Wr_Inst := Get_Input_Parent (Get_First_Sink (Wr_Port));
         exit when Get_Id (Wr_Inst) in Id_Memory | Id_Memory_Init;
         Wr_Port := Get_Output (Wr_Inst, 0);

         if Get_Id (Wr_Inst) = Id_Mem_Wr_Sync then
            Rd_Port := Wr_Port;
            loop
               Rd_Inst := Get_Input_Parent (Get_First_Sink (Rd_Port));
               exit when Get_Id (Rd_Inst) in Id_Memory | Id_Memory_Init;
               if Get_Id (Rd_Inst) = Id_Mem_Rd_Sync
                 and then Same_Mem_Clock (Wr_Inst, Rd_Inst)
               then
                  return True;
               end if;
               Rd_Port := Get_Output (Rd_Inst, 0);
            end loop;
         end if;
      end loop;
      return False;
   end Has_Read_After_Write;

   procedure Disp_Memory (Mem : Instance)
   is
      Ports : constant Net := Get_Output (Mem, 0);
      Port : Net;
      Port_Inst : Instance;
      Port2 : Net;
      Port2_Inst : Instance;
      Seen : Boolean;
      Blocking : Boolean;
      S : Net;
      Data_W : Width;
      Depth : Uns32;
   begin
      --  Display a process, with as sensitivity elements:
      --    * write clocks
      --    * read address
      --  As statements:
      Data_W := 0;
      Port := Ports;
      loop
         Port_Inst := Get_Input_Parent (Get_First_Sink (Port));
         case Get_Id (Port_Inst) is
            when Id_Mem_Wr_Sync =>
               --  Clock
               S := Get_Input_Net (Port_Inst, 2);
               --  Strip the edge.
               S := Get_Input_Net (Get_Net_Parent (S), 0);
               Data_W := Get_Width (Get_Input_Net (Port_Inst, 4));
            when Id_Mem_Rd =>
               --  Address
               S := Get_Input_Net (Port_Inst, 1);
               Data_W := Get_Width (Get_Output (Port_Inst, 1));
            when Id_Mem_Rd_Sync =>
               --  Clock
               S := Get_Input_Net (Port_Inst, 2);
               --  Strip the edge.
               S := Get_Input_Net (Get_Net_Parent (S), 0);
               Data_W := Get_Width (Get_Output (Port_Inst, 1));
            when Id_Memory
              | Id_Memory_Init =>
               exit;
            when others => raise Internal_Error;
         end case;
         Port := Get_Output (Port_Inst, 0);
      end loop;

      Depth := Get_Width (Ports) / Data_W;

      --  Declare the memory.
      Wr ("  ");
      Disp_Instance_Attributes (Mem);
      Wr ("reg ");
      Put_Type (Data_W);
      Put_Name (Get_Instance_Name (Mem));
      Put_Type (Depth);
      Wr_Line("; // memory");

      --  Initialization
      if Get_Id (Mem) = Id_Memory_Init then
         declare
            Val : Net;
            Val_Inst : Instance;
         begin
            Val := Get_Input_Net (Mem, 1);
            Val_Inst := Get_Net_Parent (Val);
            case Get_Id (Val_Inst) is
               when Id_Isignal =>
                  Val := Get_Input_Net (Val_Inst, 1);
               when Id_Signal =>
                  Val := Get_Input_Net (Val_Inst, 0);
               when others =>
                  null;
            end case;
            Disp_Memory_Init (Mem, Val, Data_W, Depth);
         end;
      end if;

      --  The order of the ports in the chain is the order of action (see
      --  Id_Memory in netlists-gates.ads), as in the VHDL writer where all
      --  the ports are statements of one process acting on a variable:
      --  a write port before a read port on the same edge means the read
      --  returns the new data (write-first), a read port before a write
      --  port means it returns the old data (read-first).
      --  Emitting one always block per port with non-blocking assignments
      --  loses that order: every synchronous read then returns the old
      --  data.  So put all the synchronous ports clocked by the same edge
      --  in one always block, in chain order, use blocking assignments for
      --  the writes to the memory (so that following reads in the block see
      --  them) and non-blocking assignments for the read registers.
      --
      --  But use blocking assignments only if there is such a read.  An
      --  asynchronous read port can feed a register displayed in another
      --  always block with the same clock: with a blocking assignment, this
      --  register gets either the old or the new data, depending on which
      --  block is executed first.
      Blocking := Has_Read_After_Write (Ports);
      Port := Ports;
      loop
         Port_Inst := Get_Input_Parent (Get_First_Sink (Port));
         case Get_Id (Port_Inst) is
            when Id_Mem_Rd =>
               Disp_Template ("  assign \o1 = ", Port_Inst);
               Disp_Template ("\l0", Mem);
               Disp_Template ("[\i1];" & NL, Port_Inst);
            when Id_Mem_Wr_Sync
              | Id_Mem_Rd_Sync =>
               --  Already displayed if an earlier port has the same clock.
               Seen := False;
               Port2 := Ports;
               while Port2 /= Port loop
                  Port2_Inst := Get_Input_Parent (Get_First_Sink (Port2));
                  if Get_Id (Port2_Inst) /= Id_Mem_Rd
                    and then Same_Mem_Clock (Port2_Inst, Port_Inst)
                  then
                     Seen := True;
                     exit;
                  end if;
                  Port2 := Get_Output (Port2_Inst, 0);
               end loop;

               if not Seen then
                  Disp_Template
                    ("  \a0always @(\ei2)" & NL &
                     "    begin" & NL, Port_Inst);
                  Port2 := Port;
                  loop
                     Port2_Inst := Get_Input_Parent (Get_First_Sink (Port2));
                     case Get_Id (Port2_Inst) is
                        when Id_Mem_Wr_Sync =>
                           if Same_Mem_Clock (Port2_Inst, Port_Inst) then
                              Disp_Template
                                ("      if (\i3)" & NL, Port2_Inst);
                              Disp_Template ("        \l0", Mem);
                              if Blocking then
                                 Disp_Template
                                   ("[\i1] = \i4;" & NL, Port2_Inst);
                              else
                                 Disp_Template
                                   ("[\i1] <= \i4;" & NL, Port2_Inst);
                              end if;
                           end if;
                        when Id_Mem_Rd_Sync =>
                           if Same_Mem_Clock (Port2_Inst, Port_Inst) then
                              Disp_Template
                                ("      if (\i3)" & NL &
                                 "        \o1 <= ", Port2_Inst);
                              Disp_Template ("\l0", Mem);
                              Disp_Template ("[\i1];" & NL, Port2_Inst);
                           end if;
                        when Id_Mem_Rd =>
                           null;
                        when Id_Memory
                          | Id_Memory_Init =>
                           exit;
                        when others => raise Internal_Error;
                     end case;
                     Port2 := Get_Output (Port2_Inst, 0);
                  end loop;
                  Wr_Line ("    end");
               end if;
            when Id_Memory
              | Id_Memory_Init =>
               exit;
            when others => raise Internal_Error;
         end case;
         Port := Get_Output (Port_Inst, 0);
      end loop;
   end Disp_Memory;

   procedure Disp_Pmux (Inst : Instance)
   is
      Def : constant Net := Get_Input_Net (Inst, 0);
      W : constant Width := Get_Width (Def);
   begin
      Disp_Template ("  \a0always @*" & NL &
                       "    case (\i0)" & NL, Inst);
      for I in 1 .. W loop
         Wr ("      ");
         --  One hot encoding.
         Wr_Uns32 (W);
         Wr ("'b");
         for J in 1 .. W loop
            if I = J then
               Wr ('1');
            else
               Wr ('0');
            end if;
         end loop;
         Disp_Template (": \o0 = ", Inst);
         Disp_Net_Expr
           (Get_Input_Net (Inst, Port_Idx (2 + W - I)), Inst, Conv_None);
         Wr_Line (";");
      end loop;
      Disp_Template ("      default: \o0 = \i1;" & NL, Inst);
      Disp_Template ("    endcase" & NL, Inst);
   end Disp_Pmux;

   --  Display a register with several clocks: one always statement per
   --  clock.  The other clocks and values are given by the chain of registers
   --  connected to the ELSE input.
   --  Note: there is no priority if several clocks have an edge at the same
   --  time.
   procedure Disp_Multiclock_Dff (Inst : Instance)
   is
      Q : constant Net := Get_Output (Inst, 0);

      procedure Disp_Clock (El : Instance) is
      begin
         pragma Assert (Get_Id (El) in Dff_Module_Id | Id_Mdff | Id_Midff);
         if Get_Id (El) in Id_Mdff | Id_Midff then
            --  Start with the lowest priority.
            Disp_Clock (Get_Net_Parent (Get_Input_Net (El, 2)));
         end if;
         Disp_Template ("  \a0always @(\ei0)" & NL, El);
         Wr ("    ");
         Disp_Net_Name (Q);
         Disp_Template (" <= \i1;" & NL, El);
      end Disp_Clock;
   begin
      Disp_Clock (Inst);
      if Get_Id (Inst) = Id_Midff then
         Disp_Template ("  \a0initial" & NL &
                        "    \o0 = \Ci3;" & NL, Inst);
      end if;
   end Disp_Multiclock_Dff;

   --  Return the state register of the PSL directive which created the check
   --  INST, or No_Instance for another check.  Its condition reads bits of
   --  the next states, which are the input of a register created by the same
   --  directive.
   function Find_Psl_States (Inst : Instance) return Instance
   is
      Loc : constant Location_Type := Locations.Get_Location (Inst);
      N : Net := Get_Input_Net (Inst, 0);
      Parent : Instance;
      Sink : Input;
   begin
      --  Look through the logic added around the next states.
      loop
         Parent := Get_Net_Parent (N);
         exit when Get_Id (Parent)
           not in Id_Not | Id_And | Id_Red_Or | Id_Extract;
         N := Get_Input_Net (Parent, 0);
         exit when Get_Id (Parent) in Id_Red_Or | Id_Extract;
      end loop;

      Sink := Get_First_Sink (N);
      while Sink /= No_Input loop
         Parent := Get_Input_Parent (Sink);
         if Get_Id (Parent) in Id_Dff | Id_Idff | Id_Adff | Id_Iadff
           and then Sink = Get_Input (Parent, 1)
           and then Locations.Get_Location (Parent) = Loc
         then
            return Parent;
         end if;
         Sink := Get_Next_Sink (Sink);
      end loop;
      return No_Instance;
   end Find_Psl_States;

   --  Display the always statement of the check INST.  A PSL directive is
   --  checked at the edge of its clock: before the edge, the inputs may still
   --  change.
   procedure Disp_Check_Always (Inst : Instance)
   is
      States : constant Instance := Find_Psl_States (Inst);
   begin
      if States = No_Instance then
         Disp_Template ("  \a0always @*" & NL, Inst);
      else
         Disp_Template ("  \a0", Inst);
         Disp_Template ("always @(\ei0)" & NL, States);
      end if;
   end Disp_Check_Always;

   procedure Disp_Instance_Inline (Inst : Instance)
   is
      Imod : constant Module := Get_Module (Inst);
      Loc : constant Location_Type := Locations.Get_Location (Inst);
      Id : constant Module_Id := Get_Id (Imod);
   begin
      if Loc /= No_Location then
         declare
            File : Name_Id;
            Line : Positive;
            Col : Natural;
         begin
            Files_Map.Location_To_Position (Loc, File, Line, Col);
            Wr ("  /*# ");
            Put_Id (File);
            Wr (':');
            Wr_Uns32 (Uns32 (Line));
            Wr (':');
            Wr_Uns32 (Uns32 (Col));
            Wr (" */");
            Wr_Line;
         end;
      end if;
      case Id is
         when Id_Memory
           |  Id_Memory_Init =>
            Disp_Memory (Inst);
         when Id_Mem_Rd
           | Id_Mem_Rd_Sync
           | Id_Mem_Wr_Sync =>
            null;
         when Id_Output =>
            Disp_Template ("  assign \o0 = \i0; // (output)" & NL, Inst);
         when Id_Inout
            | Id_Iinout =>
            --  Gates inout are special: output 1 must be connected to an
            --  output (with the is_inout flag set) of the module.
            --  Gates inout are special: output 1 must be connected to an
            --  input (with the is_inout flag set) of the module.
            if Get_Input_Net (Inst, 0) /= No_Net then
               Disp_Template
                 ("  assign \i1 = \i0; // (inout - port)" & NL, Inst);
            end if;
            if Is_Connected (Get_Output (Inst, 0)) then
               --  Disconnected by cleanup.
               Disp_Template
                 ("  assign \o0 = \i1; // (inout - output)" & NL, Inst);
            end if;
         when Id_Signal =>
            --  Not driven if connected to an inout port of an instance.
            if Get_Driver (Get_Input (Inst, 0)) /= No_Net then
               Disp_Template ("  assign \o0 = \i0; // (signal)" & NL, Inst);
            end if;
         when Id_Isignal =>
            declare
               Inet : constant Net := Get_Input_Net (Inst, 0);
            begin
               if Inet /= No_Net then
                  Disp_Template ("  \a0always @*" & NL &
                                 "    \o0 = \i0; // (isignal)" & NL, Inst);
               end if;
               Disp_Template ("  \a0initial" & NL &
                              "    \o0 = \Ci1;" & NL, Inst);
            end;
         when Id_Port =>
            Disp_Template ("  \o0 <= \i0; -- (port)" & NL, Inst);
         when Id_Nop =>
            Disp_Template ("  \o0 <= \i0; //(nop)" & NL, Inst);
         when Id_Enable =>
            Disp_Template ("  \o0 <= \i0; -- (enable)" & NL, Inst);
         when Id_Not =>
            Disp_Template ("  assign \o0 = ~\a0\i0;" & NL, Inst);
         when Id_Neg =>
            Disp_Template ("  assign \o0 = -\a0\i0;" & NL, Inst);
         when Id_Abs=>
            Disp_Template
              ("  assign \o0 = \si0 >= \a00 ? \a0\i0 : -\a0\i0;" & NL, Inst);
         when Id_Extract =>
            Disp_Template ("  assign \o0 = ", Inst);
            Disp_Extract (Inst);
            Wr_Line ("; // extract");
         when Id_Memidx =>
            declare
               Step : constant Uns32 := Get_Param_Uns32 (Inst, 0);
            begin
               Disp_Template ("  assign \o0 = \i0 * \a0\p0; // memidx" & NL,
                              Inst, (0 => Step));
            end;
         when Id_Addidx =>
            Disp_Template ("  \o0 <= \i0 + \i1; // addidx " & NL, Inst);
         when Id_Dyn_Extract =>
            declare
               O : constant Net := Get_Output (Inst, 0);
               Wd : constant Width := Get_Width (O);
               Off : constant Uns32 := Get_Param_Uns32 (Inst, 0);
            begin
               Disp_Template
                 ("  assign \o0 = \i0[\i1 + \n0 +: \n1]; // dyn_extract" & NL,
                  Inst, (0 => Off, 1 => Wd));
            end;
         when Id_Dyn_Insert
           | Id_Dyn_Insert_En =>
            declare
               --  I0: Input, I1: Value, I2: position
               --  P0: offset
               Iw : constant Width := Get_Width (Get_Input_Net (Inst, 1));
            begin
               Disp_Template ("  \a0always @* begin // dyn_insert" & NL, Inst);
               Disp_Template ("    \o0 = \i0;" & NL, Inst);
               if Id = Id_Dyn_Insert_En then
                  --  TODO: fix indentation.
                  Disp_Template ("    if (\i3)" & NL, Inst);
               end if;
               Disp_Template
                 ("    \o0 [\i2 + \p0 +: \n0] = \i1;" & NL, Inst, (0 => Iw));
               Disp_Template ("  end" & NL, Inst);
            end;
         when Id_Const_UB32
           | Id_Const_UL32
           | Id_Const_Z
           | Id_Const_X =>
            Disp_Template ("  \o0 <= ", Inst);
            Disp_Constant_Inline (Inst);
            Wr_Line (";");
         when Id_Const_Bit =>
            null;
         when Id_Adff
           | Id_Iadff =>
            Disp_Template ("  \a0always @(\ei0 or posedge \i2)" & NL &
                           "    if (\i2)" & NL &
                           "      \o0 <= \i3;" & NL &
                           "    else" & NL &
                           "      \o0 <= \i1;" & NL, Inst);
            if Id = Id_Iadff then
               Disp_Template ("  \a0initial" & NL &
                              "    \o0 = \Ci4;" & NL, Inst);
            end if;
         when Id_Dff
            | Id_Idff =>
            Disp_Template ("  \a0always @(\ei0)" & NL &
                             "    \o0 <= \i1;" & NL, Inst);
            if Id = Id_Idff then
               Disp_Template ("  \a0initial" & NL &
                              "    \o0 = \Ci2;" & NL, Inst);
            end if;
         when Id_Mdff
            | Id_Midff =>
            Disp_Multiclock_Dff (Inst);
         when Id_Dlatch =>
            Disp_Template ("  \a0always @*" & NL &
                           "    if (\i1) \o0 <= \i0;" & NL, Inst);
            declare
               W : constant Width := Get_Width (Get_Output (Inst, 0));
               Init : Instance;
               Off : Uns32;
            begin
               Get_Latch_Init (Inst, Init, Off);
               if Init /= No_Instance and then W > 0 then
                  Disp_Template ("  \a0initial" & NL &
                                 "    \o0 = ", Inst);
                  Wr_Uns32 (W);
                  Wr ("'b");
                  for I in reverse 1 .. W loop
                     Disp_Const_Bit (Init, Off + I - 1);
                  end loop;
                  Wr_Line (";");
               end if;
            end;
         when Id_Mux2 =>
            Disp_Template ("  assign \o0 = \i0 ? \a0\i2 : \i1;" & NL, Inst);
         when Id_Mux4 =>
            Disp_Template ("  \a0always @*" & NL &
                           "    case (\i0)" & NL &
                           "      2'b00: \o0 = \i1;" & NL &
                           "      2'b01: \o0 = \i2;" & NL &
                           "      2'b10: \o0 = \i3;" & NL &
                           "      2'b11: \o0 = \i4;" & NL &
                           "    endcase" & NL, Inst);
         when Id_Pmux =>
            Disp_Pmux (Inst);
         when Id_Bmux =>
            declare
               O : constant Net := Get_Output (Inst, 0);
               Wd : constant Width := Get_Width (O);
            begin
               Disp_Template
                 ("  assign \o0 = \i0[\i1 * \n0 +: \n0]; //(Bmux)" & NL,
                  Inst, (0 => Wd));
            end;
         when Id_Add =>
            Disp_Template ("  assign \o0 = \i0 + \a0\i1;" & NL, Inst);
         when Id_Sub =>
            Disp_Template ("  assign \o0 = \i0 - \a0\i1;" & NL, Inst);
         when Id_Umin =>
            Disp_Template
              ("  assign \o0 = (\i0 < \a0\i1) ? \a0\i0 : \i1;" & NL, Inst);
         when Id_Smin =>
            Disp_Template
              ("  assign \o0 = (\si0 < \a0\si1) ? \a0\i0 : \i1;" & NL, Inst);
         when Id_Umax =>
            Disp_Template
              ("  assign \o0 = (\i0 > \a0\i1) ? \a0\i0 : \i1;" & NL, Inst);
         when Id_Smax =>
            Disp_Template
              ("  assign \o0 = (\si0 > \a0\si1) ? \a0\i0 : \i1;" & NL, Inst);
         when Id_Umul =>
            Disp_Template ("  assign \o0 = \i0 * \a0\i1; // umul" & NL, Inst);
         when Id_Smul =>
            Disp_Template
              ("  assign \o0 = \si0 * \a0\si1; // smul" & NL, Inst);
         when Id_Smod =>
            --  The sign of the result is the sign of the right operand, but
            --  in verilog this is the sign of the left operand.
            Disp_Template
              ("  assign \o0 = (\si0 % \a0\si1 != 0" & NL &
               "                && (\si0 < 0) != (\si1 < 0))" & NL &
               "    ? \si0 % \a0\si1 + \si1 : \si0 % \a0\si1; // smod" & NL,
               Inst);
         when Id_Srem =>
            Disp_Template
              ("  assign \o0 = \si0 % \a0\si1; // srem" & NL, Inst);
         when Id_Umod =>
            Disp_Template ("  assign \o0 = \i0 % \a0\i1; // umod" & NL, Inst);
         when Id_Sdiv =>
            Disp_Template
              ("  assign \o0 = \si0 / \a0\si1; // sdiv" & NL, Inst);
         when Id_Udiv =>
            Disp_Template ("  assign \o0 = \i0 / \a0\i1; // udiv" & NL, Inst);
         when Id_Lsl =>
            Disp_Template ("  assign \o0 = \i0 << \a0\i1;" & NL, Inst);
         when Id_Lsr =>
            Disp_Template ("  assign \o0 = \i0 >> \a0\i1;" & NL, Inst);
         when Id_Asr =>
            Disp_Template ("  assign \o0 = \si0 >>> \a0\i1;" & NL, Inst);
         when Id_Rol =>
            Disp_Template
              ("  assign \o0 = {\i0, \i0} >> \a0(\n0 - \i1 % \n0); // rol"
                 & NL, Inst, (0 => Get_Width (Get_Output (Inst, 0))));
         when Id_Ror =>
            Disp_Template
              ("  assign \o0 = {\i0, \i0} >> \a0(\i1 % \n0); // ror" & NL,
               Inst, (0 => Get_Width (Get_Output (Inst, 0))));

         when Id_Ult =>
            Disp_Template ("  assign \o0 = \ui0 < \a0\ui1;" & NL, Inst);
         when Id_Ule =>
            Disp_Template ("  assign \o0 = \ui0 <= \a0\ui1;" & NL, Inst);
         when Id_Ugt =>
            Disp_Template ("  assign \o0 = \ui0 > \a0\ui1;" & NL, Inst);
         when Id_Uge =>
            Disp_Template ("  assign \o0 = \ui0 >= \a0\ui1;" & NL, Inst);
         when Id_Slt =>
            Disp_Template ("  assign \o0 = \si0 < \a0\si1;" & NL, Inst);
         when Id_Sle =>
            Disp_Template ("  assign \o0 = \si0 <= \a0\si1;" & NL, Inst);
         when Id_Sgt =>
            Disp_Template ("  assign \o0 = \si0 > \a0\si1;" & NL, Inst);
         when Id_Sge =>
            Disp_Template ("  assign \o0 = \si0 >= \a0\si1;" & NL, Inst);
         when Id_Eq =>
            Disp_Template ("  assign \o0 = \i0 == \a0\i1;" & NL, Inst);
         when Id_Ne =>
            Disp_Template ("  assign \o0 = \i0 != \a0\i1;" & NL, Inst);
         when Id_Or =>
            Disp_Template ("  assign \o0 = \i0 | \a0\i1;" & NL, Inst);
         when Id_And =>
            Disp_Template ("  assign \o0 = \i0 & \a0\i1;" & NL, Inst);
         when Id_Xor =>
            Disp_Template ("  assign \o0 = \i0 ^ \a0\i1;" & NL, Inst);
         when Id_Nor =>
            Disp_Template ("  assign \o0 = ~\a0(\i0 | \a0\i1);" & NL, Inst);
         when Id_Nand =>
            Disp_Template ("  assign \o0 = ~\a0(\i0 & \a0\i1);" & NL, Inst);
         when Id_Xnor =>
            Disp_Template ("  assign \o0 = ~\a0(\i0 ^ \a0\i1);" & NL, Inst);

         when Id_Concat2 =>
            Disp_Template ("  assign \o0 = {\i0, \i1};" & NL, Inst);
         when Id_Concat3 =>
            Disp_Template ("  assign \o0 = {\i0, \i1, \i2};" & NL, Inst);
         when Id_Concat4 =>
            Disp_Template ("  assign \o0 = {\i0, \i1, \i2, \i3};" & NL, Inst);
         when Id_Concatn =>
            Disp_Template ("  assign \o0 = {\i0", Inst);
            for I in 1 .. Get_Nbr_Inputs (Inst) - 1 loop
               Disp_Template (", ", Inst);
               Disp_Net_Expr (Get_Input_Net (Inst, I), Inst, Conv_None);
            end loop;
            Disp_Template("};" & NL, Inst);
         when Id_Utrunc
           | Id_Strunc =>
            declare
               W : constant Width := Get_Width (Get_Output (Inst, 0));
            begin
               if W = 0 then
                  --  Do not try to slice the input, as it can be a single
                  --  wire.
                  Disp_Template ("  assign \o0 = """"", Inst);
               else
                  Disp_Template ("  assign \o0 = \i0", Inst);
                  if W = 1 then
                     Disp_Template ("[0]", Inst);
                  else
                     Disp_Template ("[\n0:0]", Inst, (0 => W - 1));
                  end if;
               end if;
               Disp_Template (";  // trunc" & NL, Inst);
            end;
         when Id_Uextend =>
            declare
               Ow : constant Width := Get_Width (Get_Output (Inst, 0));
               Iw : constant Width := Get_Width (Get_Input_Net (Inst, 0));
            begin
               pragma Assert (Ow > Iw);
               Disp_Template ("  assign \o0 = {", Inst);
               Wr_Uns32 (Ow - Iw);
               Disp_Template ("'b0, \i0};  // uext" & NL, Inst);
            end;
         when Id_Sextend =>
            declare
               Ow : constant Width := Get_Width (Get_Output (Inst, 0));
               Iw : constant Width := Get_Width (Get_Input_Net (Inst, 0));
            begin
               pragma Assert (Ow > Iw);
               Disp_Template ("  assign \o0 = {{\n0{\i0",
                              Inst, (0 => Ow - Iw));
               if Iw > 1 then
                  Disp_Template ("[\n0]", Inst, (0 => Iw - 1));
               end if;
               Disp_Template ("}}, \i0}; // sext" & NL, Inst);
            end;
         when Id_Red_Or =>
            Disp_Template ("  assign \o0 = |\a0(\i0);" & NL, Inst);
         when Id_Red_And =>
            Disp_Template ("  assign \o0 = &\a0(\i0);" & NL, Inst);
         when Id_Red_Xor =>
            Disp_Template ("  assign \o0 = ^\a0(\i0);" & NL, Inst);

         when Id_Posedge =>
            Disp_Template ("  assign \o0 = 1'b0; // posedge" & NL, Inst);
         when Id_Negedge =>
            Disp_Template ("  assign \o0 = 1'b0; // negedge" & NL, Inst);
         when Id_Tri =>
            Disp_Template ("  assign \o0 = \i0 ? \a0\i1 : \n0'bz;" & NL,
                           Inst, (0 => Get_Width (Get_Output (Inst, 0))));
         when Id_Assert =>
            Disp_Check_Always (Inst);
            Disp_Template
              ("    if (!\i0)" & NL &
               "      $fatal(1, ""assertion failure \l0"");" & NL, Inst);
         when Id_Assume =>
            Disp_Check_Always (Inst);
            Disp_Template
              ("    if (!\i0)" & NL &
               "      $warning(""assumption failure \l0"");" & NL, Inst);
         when Id_Cover =>
            Disp_Check_Always (Inst);
            Disp_Template
              ("    if (\i0)" & NL &
               "      $info(""cover \l0"");" & NL, Inst);
         when Id_Assert_Cover =>
            --  The assertion was activated, which is not a failure.
            Disp_Check_Always (Inst);
            Disp_Template
              ("    if (\i0)" & NL &
               "      $info(""assertion(cover) \l0"");" & NL, Inst);
         when Id_Resolver =>
            Disp_Template
              ("  assign \o0 = \i0; // resolver" & NL, Inst);
            Disp_Template
              ("  assign \o0 = \i1; // resolver" & NL, Inst);
         when others =>
            Disp_Instance_Gate (Inst);
      end case;
   end Disp_Instance_Inline;

   --  Display declaration of output O of instance INST.
   --  Can be a 'wire' or a 'reg' or nothing.
   procedure Disp_Module_Output (Inst : Instance; Id : Module_Id; O : Net)
   is
      W : constant Width := Get_Width (O);
      type Output_Kind is (K_Reg, K_Wire, K_Localparam);
      K : Output_Kind;
   begin
      if W = 0 and not Flag_Null_Wires then
         return;
      end if;
      case Id is
         when Id_Dff
           | Id_Idff
           | Id_Adff
           | Id_Iadff
           | Id_Mdff
           | Id_Midff
           | Id_Dlatch
           | Id_Isignal =>
            --  As expected
            K := K_Reg;
         when Id_Mux4
           | Id_Pmux
           | Id_Dyn_Insert
           | Id_Dyn_Insert_En =>
            --  Implemented by a process
            K := K_Reg;
         when Constant_Module_Id =>
            K := K_Localparam;
         when Id_User_None .. Module_Id'Last =>
            if Is_Nop_Drv (O) /= No_Net then
               return;
            end if;
            K := K_Wire;
         when others =>
            K := K_Wire;
      end case;
      Wr ("  ");
      case K is
         when K_Reg =>
            Disp_Instance_Attributes (Inst);
            Wr ("reg ");
         when K_Wire =>
            Disp_Instance_Attributes (Inst);
            Wr ("wire ");
         when K_Localparam =>
            --  Not a net, so the location is not displayed.
            if Has_Instance_Attribute (Inst) then
               Disp_Attributes (Get_Instance_First_Attribute (Inst));
            end if;
            Wr ("localparam ");
      end case;
      Put_Type (W);
      Disp_Net_Name (O);
      if Id in Constant_Module_Id then
         Wr (" = ");
         Disp_Constant_Inline (Inst);
      end if;
      Wr_Line (";");
   end Disp_Module_Output;

   procedure Disp_Module_Declarations (M : Module)
   is
      Id : Module_Id;
   begin
      for Inst of Instances (M) loop
         Id := Get_Id (Inst);
         case Id is
            when Id_Memory
              | Id_Memory_Init =>
               --  For memories: skip the chain.
               null;
            when Id_Mem_Wr_Sync =>
               --  For memories: skip the chain.
               null;
            when Id_Mem_Rd
              | Id_Mem_Rd_Sync =>
               --  For memories: skip the chain.
               declare
                  N : constant Net := Get_Output (Inst, 1);
               begin
                  Wr ("  ");
                  Disp_Src_Attribute (Inst);
                  if Id = Id_Mem_Rd_Sync then
                     Wr ("reg ");
                  else
                     Wr ("wire ");
                  end if;
                  Put_Type (Get_Width (N));
                  Disp_Net_Name (N);
                  Wr_Line ("; // mem_rd");
               end;
            when others =>
               if Is_Self_Instance (Inst)
                 or else (Flag_Merge_Lit
                            and then Id in Constant_Module_Id
                            and then Id < Id_User_None
                            and then not Need_Signal (Inst))
                 or else (Flag_Merge_Edge
                            and then Id in Edge_Module_Id
                            and then not Need_Edge (Inst))
               then
                  --  Not displayed.
                  null;
               else
                  --  Check location is present.
                  if Locations.Get_Location (Inst) = No_Location then
                     case Id is
                        when Id_Const_UB32
                           | Id_Const_SB32
                           | Id_Const_UL32
                           | Id_Const_Bit
                           | Id_Const_Log
                           | Id_Const_Z
                           | Id_Const_X
                           | Id_Const_0
                           | Id_Concat2
                           | Id_Concat3
                           | Id_Concat4
                           | Id_Concatn
                           | Id_Extract =>
                           null;
                        when Id_Nop =>
                           --  Used for renaming
                           null;
                        when others => raise Internal_Error;
                     end case;
                  end if;

                  --  Display reg/wire for each output.
                  for N of Outputs_Iterate (Inst) loop
                     if Id < Id_User_None
                       or else not Direct_Conn_Output (Inst, N)
                     then
                        Disp_Module_Output (Inst, Id, N);
                     end if;
                  end loop;
               end if;
         end case;
      end loop;
   end Disp_Module_Declarations;

   procedure Disp_Module_Statements (M : Module)
   is
      Self_Inst : constant Instance := Get_Self_Instance (M);
   begin
      --  Output assignments.
      declare
         Idx : Port_Idx;
         Desc : Port_Desc;
         Drv : Net;
      begin
         Idx := 0;
         for I of Inputs (Self_Inst) loop
            if not Direct_Conn_Input (I) then
               Desc := Get_Output_Desc (M, Idx);
               if Desc.W /= 0 or Flag_Null_Wires then
                  Drv := Get_Driver (I);
                  Wr ("  assign ");
                  Put_Name (Desc.Name);
                  Wr (" = ");
                  Disp_Net_Name (Drv);
                  Wr_Line ("; //(module output)");
               end if;
            end if;
            Idx := Idx + 1;
         end loop;
      end;

      for Inst of Instances (M) loop
         case Get_Id (Inst) is
            when Constant_Module_Id =>
               if not Flag_Merge_Lit then
                  Disp_Instance_Inline (Inst);
               end if;
            when Edge_Module_Id =>
               if (not Flag_Merge_Edge) or else Need_Edge (Inst) then
                  Disp_Instance_Inline (Inst);
               end if;
            when Id_Nop =>
               --  Inserted by netlists.rename to avoid escaping.
               null;
            when Id_Signal =>
               if not Has_Single_User_Driver (Get_Input (Inst, 0)) then
                  Disp_Instance_Inline (Inst);
               end if;
            when others =>
               Disp_Instance_Inline (Inst);
         end case;
      end loop;
   end Disp_Module_Statements;

   procedure Disp_Module_Port (Desc : Port_Desc;
                               Attrs : Attribute;
                               First : in out Boolean) is
   begin
      if not (Desc.W /= 0 or Flag_Null_Wires) then
         return;
      end if;

      if First then
         Wr ("  (");
         First := False;
      else
         Wr_Line (",");
         Wr ("   ");
      end if;

      if Attrs /= No_Attribute then
         Disp_Attributes (Attrs);
      end if;

      case Desc.Dir is
         when Port_In =>
            Wr ("input  ");
         when Port_Out =>
            Wr ("output ");
         when Port_Inout =>
            Wr ("inout  ");
      end case;
      Put_Type (Desc.W);
      Put_Name (Desc.Name);
   end Disp_Module_Port;

   procedure Disp_Module_Ports (M : Module)
   is
      Nbr_Inputs : constant Port_Nbr := Get_Nbr_Inputs (M);
      Nbr_Outputs : constant Port_Nbr := Get_Nbr_Outputs (M);
      Inp_Idx, Out_Idx : Port_Idx;
      First : Boolean;
      Desc_In, Desc_Out : Port_Desc;
      Attr : Attribute;
      Is_Out : Boolean;
   begin
      First := True;
      Inp_Idx := 0;
      Out_Idx := 0;
      loop
         exit when Inp_Idx = Nbr_Inputs and Out_Idx = Nbr_Outputs;
         if Inp_Idx = Nbr_Inputs then
            --  No more inputs
            Is_Out := True;
         elsif Out_Idx = Nbr_Outputs then
            --  No more outputs
            Is_Out := False;
         else
            --  Both inputs and outputs.
            Desc_In := Get_Input_Desc (M, Inp_Idx);
            Desc_Out := Get_Output_Desc (M, Out_Idx);
            Is_Out := Desc_Out.Order < Desc_In.Order;
         end if;

         if Is_Out then
            Desc_Out := Get_Output_Desc (M, Out_Idx);
            Attr := Get_Output_Port_First_Attribute (M, Out_Idx);
            Disp_Module_Port (Desc_Out, Attr, First);
            Out_Idx := Out_Idx + 1;
         else
            Desc_In := Get_Input_Desc (M, Inp_Idx);
            Attr := Get_Input_Port_First_Attribute (M, Inp_Idx);
            Disp_Module_Port (Desc_In, Attr, First);
            Inp_Idx := Inp_Idx + 1;
         end if;
      end loop;
      if not First then
         Wr (")");
      end if;
      Wr_Line (";");
   end Disp_Module_Ports;

   procedure Disp_Module_Parameters (M : Module)
   is
      Nbr : constant Param_Nbr := Get_Nbr_Params (M);
      Desc : Param_Desc;
   begin
      if Nbr = 0 then
         return;
      end if;
      for I in 1 .. Nbr loop
         if I = 1 then
            Wr_Line ("  #(parameter");
         else
            Wr_Line (",");
         end if;
         Desc := Get_Param_Desc (M, I - 1);
         Wr ("    ");
         Put_Name (Desc.Name);
      end loop;
      Wr_Line (")");
   end Disp_Module_Parameters;

   procedure Disp_Verilog_Module (M : Module)
   is
      Self_Inst : constant Instance := Get_Self_Instance (M);
   begin
      if Self_Inst = No_Instance then
         --  Blackbox
         return;
      end if;

      if Has_Instance_Attribute (Self_Inst) then
         Disp_Attributes (Get_Instance_First_Attribute (Self_Inst));
      end if;

      --  Module id and name.
      Wr ("module ");
      Put_Module_Name (Get_Module_Name (M));
      Wr_Line;

      Disp_Module_Parameters (M);

      Disp_Module_Ports (M);

      if Self_Inst /= No_Instance then
         Disp_Module_Declarations (M);
         Disp_Module_Statements (M);
      end if;
      Wr_Line ("endmodule");
      Wr_Line;
   end Disp_Verilog_Module;

   procedure Disp_Verilog (M : Module; Is_Top : Boolean) is
   begin
      --  Disp in reverse order.
      declare
         Num : Natural;
      begin
         Num := 0;
         for S of Sub_Modules (M) loop
            if Get_Id (S) >= Id_User_None then
               Num := Num + 1;
            end if;
         end loop;

         declare
            type Module_Array is array (1 .. Num) of Module;
            Modules : Module_Array;
         begin
            Num := 0;
            for S of Sub_Modules (M) loop
               if Get_Id (S) >= Id_User_None then
                  Num := Num + 1;
                  Modules (Num) := S;
               end if;
            end loop;

            for I in reverse Modules'Range loop
               Disp_Verilog (Modules (I), False);
            end loop;
         end;
      end;

      if not Is_Top then
         Disp_Verilog_Module (M);
      end if;
   end Disp_Verilog;

   procedure Disp_Verilog (M : Module) is
   begin
      Disp_Verilog (M, True);
   end Disp_Verilog;
end Netlists.Disp_Verilog;
