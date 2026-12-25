--  Disp a netlist in vhdl using the original entity.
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

with Outputs; use Outputs;
with Types; use Types;
with Std_Names;
with Name_Table;

with Vhdl.Prints;
with Vhdl.Std_Package;
with Vhdl.Ieee.Std_Logic_1164;
with Vhdl.Errors; use Vhdl.Errors;
with Vhdl.Utils; use Vhdl.Utils;

with Elab.Vhdl_Objtypes; use Elab.Vhdl_Objtypes;

with Netlists.Utils;
with Netlists.Iterators; use Netlists.Iterators;
with Netlists.Disp_Vhdl; use Netlists.Disp_Vhdl;
with Netlists.Disp_Common; use Netlists.Disp_Common;

package body Synth.Disp_Vhdl is
   --  Display the name of a subtype created for NAME: "typ_NAME", but
   --  deals with extended identifiers.
   procedure Disp_Signal_Subtype (Name : Sname)
   is
      Is_Extended : constant Boolean := Is_Extended_Sname (Name);
   begin
      if Is_Extended then
         Wr ("\");
      end if;
      Wr ("typ_");
      Put_Name_Inner (Name, Language_Vhdl, Is_Extended);
      if Is_Extended then
         Wr ("\");
      end if;
   end Disp_Signal_Subtype;

   procedure Disp_Signal (Desc : Port_Desc)
   is
   begin
      if Desc.W /= 1 then
         Wr ("  subtype ");
         Disp_Signal_Subtype (Desc.Name);
         Wr (" is ");
         Put_Type (Desc.W);
         Wr_Line (";");
      end if;
      Wr ("  signal ");
      Put_Name (Desc.Name, Language_Vhdl);
      Wr (": ");
      if Desc.W /= 1 then
         Disp_Signal_Subtype (Desc.Name);
      else
         Put_Type (Desc.W);
      end if;
      Wr_Line (";");
   end Disp_Signal;

   procedure Disp_Record_Name (Name : Sname) is
   begin
      case Get_Sname_Kind (Name) is
         when Sname_User =>
            --  Not the prefix, as the net could have been renamed.
            Put_Id (Get_Sname_Suffix (Name));
         when Sname_Field =>
            Disp_Record_Name (Get_Sname_Prefix (Name));
            Wr (".");
            Put_Id (Get_Sname_Suffix (Name));
         when others =>
            raise Internal_Error;
      end case;
   end Disp_Record_Name;

   --  The main entity and its instance, to get the type of the inout ports.
   Main_Entity : Node := Null_Node;
   Main_Inst : Synth_Instance_Acc := null;

   --  Return True if all the scalar elements of ATYPE are std_ulogic.
   function Is_Std_Logic_Composite (Atype : Node) return Boolean
   is
      Btype : constant Node := Get_Base_Type (Atype);
   begin
      case Get_Kind (Btype) is
         when Iir_Kind_Array_Type_Definition =>
            return Is_One_Dimensional_Array_Type (Btype)
              and then Is_Std_Logic_Composite (Get_Element_Subtype (Btype));
         when Iir_Kind_Record_Type_Definition =>
            declare
               Els : constant Node_Flist :=
                 Get_Elements_Declaration_List (Btype);
            begin
               for I in Flist_First .. Flist_Last (Els) loop
                  if not Is_Std_Logic_Composite
                    (Get_Type (Get_Nth_Element (Els, I)))
                  then
                     return False;
                  end if;
               end loop;
               return True;
            end;
         when others =>
            return Btype = Vhdl.Ieee.Std_Logic_1164.Std_Ulogic_Type;
      end case;
   end Is_Std_Logic_Composite;

   --  Get the type of port NAME, which can be a field of a port.
   --  PTYPE is set to Null_Node if not found.
   procedure Get_Port_Type (Name : Sname; Ptype : out Node; Typ : out Type_Acc)
   is
      Port : Node;
      Pfx_Type : Node;
      Pfx_Typ : Type_Acc;
   begin
      Ptype := Null_Node;
      Typ := null;

      case Get_Sname_Kind (Name) is
         when Sname_User =>
            Port := Get_Port_Chain (Main_Entity);
            while Port /= Null_Node loop
               if Get_Identifier (Port) = Get_Sname_Suffix (Name) then
                  if Get_Kind (Port) = Iir_Kind_Interface_Signal_Declaration
                  then
                     Ptype := Get_Type (Port);
                     Typ := Get_Value (Main_Inst, Port).Typ;
                  end if;
                  return;
               end if;
               Port := Get_Chain (Port);
            end loop;
         when Sname_Field =>
            Get_Port_Type (Get_Sname_Prefix (Name), Pfx_Type, Pfx_Typ);
            if Pfx_Type = Null_Node or else Pfx_Typ.Kind /= Type_Record then
               return;
            end if;
            declare
               Els : constant Node_Flist :=
                 Get_Elements_Declaration_List (Get_Base_Type (Pfx_Type));
               El : Node;
            begin
               for I in Flist_First .. Flist_Last (Els) loop
                  El := Get_Nth_Element (Els, I);
                  if Get_Identifier (El) = Get_Sname_Suffix (Name) then
                     Ptype := Get_Type (El);
                     Typ := Pfx_Typ.Rec.E (Iir_Index32 (I + 1)).Typ;
                     return;
                  end if;
               end loop;
            end;
         when others =>
            null;
      end case;
   end Get_Port_Type;

   --  Display the name of bit OFF of an object, whose prefix was already
   --  displayed.
   procedure Disp_Bit_Suffix (Ptype : Node; Typ : Type_Acc; Off : Uns32) is
   begin
      case Typ.Kind is
         when Type_Vector
           | Type_Array =>
            declare
               Pos : constant Int32 := Int32 (Off / Typ.Arr_El.W);
            begin
               Wr (" (");
               case Typ.Abound.Dir is
                  when Dir_To =>
                     Wr_Int32 (Typ.Abound.Right - Pos);
                  when Dir_Downto =>
                     Wr_Int32 (Typ.Abound.Right + Pos);
               end case;
               Wr (")");
               Disp_Bit_Suffix (Get_Element_Subtype (Get_Base_Type (Ptype)),
                                Typ.Arr_El, Off mod Typ.Arr_El.W);
            end;
         when Type_Record =>
            declare
               Els : constant Node_Flist :=
                 Get_Elements_Declaration_List (Get_Base_Type (Ptype));
               El : Node;
            begin
               for I in Typ.Rec.E'Range loop
                  if Off >= Typ.Rec.E (I).Offs.Net_Off
                    and then Off - Typ.Rec.E (I).Offs.Net_Off
                    < Typ.Rec.E (I).Typ.W
                  then
                     El := Get_Nth_Element (Els, Natural (I - 1));
                     Wr (".");
                     Put_Id (Get_Identifier (El));
                     Disp_Bit_Suffix (Get_Type (El), Typ.Rec.E (I).Typ,
                                      Off - Typ.Rec.E (I).Offs.Net_Off);
                     return;
                  end if;
               end loop;
               raise Internal_Error;
            end;
         when others =>
            pragma Assert (Off = 0);
            null;
      end case;
   end Disp_Bit_Suffix;

   --  See Netlists.Disp_Vhdl.Inout_Port_Bit_Hook.
   function Inout_Port_Bit (Name : Sname; Off : Uns32; Disp : Boolean)
                           return Boolean
   is
      Ptype, Btype : Node;
      Typ : Type_Acc;
   begin
      Get_Port_Type (Name, Ptype, Typ);
      if Ptype = Null_Node then
         return False;
      end if;
      Btype := Get_Base_Type (Ptype);
      if Btype = Vhdl.Ieee.Std_Logic_1164.Std_Ulogic_Type
        or else (Typ.W /= 1
                   and then
                   (Btype = Vhdl.Ieee.Std_Logic_1164.Std_Logic_Vector_Type
                      or else
                      Btype = Vhdl.Ieee.Std_Logic_1164.Std_Ulogic_Vector_Type))
        or else Typ.W = 0
        or else not Is_Std_Logic_Composite (Ptype)
      then
         return False;
      end if;
      if Disp then
         Disp_Record_Name (Name);
         Disp_Bit_Suffix (Ptype, Typ, Off);
      end if;
      return True;
   end Inout_Port_Bit;

   procedure Disp_Inout_Port (Desc : Port_Desc) is
   begin
      if Inout_Port_Bit (Desc.Name, 0, False) then
         --  The port is assigned bit by bit, but is read through a signal.
         Disp_Signal (Desc);
         return;
      end if;
      if Get_Sname_Kind (Desc.Name) = Sname_User then
         --  A simple name, not a record.
         return;
      end if;
      Wr ("  alias ");
      Put_Name (Desc.Name, Language_Vhdl);
      Wr (": ");
      Put_Type (Desc.W);
      Wr (" is ");
      Disp_Record_Name (Desc.Name);
      Wr_Line (";");
   end Disp_Inout_Port;

   --  Assign the signals used to read the inout ports.
   procedure Disp_Inout_Reads (M : Module)
   is
      Desc : Port_Desc;
      Res : Boolean;
   begin
      for I in 1 .. Get_Nbr_Inputs (M) loop
         Desc := Get_Input_Desc (M, I - 1);
         if Desc.Dir = Port_Inout
           and then Inout_Port_Bit (Desc.Name, 0, False)
         then
            Wr ("  ");
            Put_Name (Desc.Name, Language_Vhdl);
            Wr (" <= ");
            for J in reverse 0 .. Desc.W - 1 loop
               Res := Inout_Port_Bit (Desc.Name, J, True);
               pragma Assert (Res);
               if J /= 0 then
                  Wr_Line;
                  Wr ("    & ");
               end if;
            end loop;
            Wr_Line (";");
         end if;
      end loop;
   end Disp_Inout_Reads;

   procedure Disp_Ports_As_Signals (M : Module)
   is
      Desc : Port_Desc;
   begin
      for I in 1 .. Get_Nbr_Inputs (M) loop
         Desc := Get_Input_Desc (M, I - 1);
         if Desc.Dir = Port_Inout then
            Disp_Inout_Port (Desc);
         else
            Disp_Signal (Desc);
         end if;
      end loop;
      for I in 1 .. Get_Nbr_Outputs (M) loop
         Desc := Get_Output_Desc (M, I - 1);
         pragma Assert (Desc.Dir /= Port_Inout);
         Disp_Signal (Desc);
      end loop;
   end Disp_Ports_As_Signals;

   procedure Disp_Suffix (Off : Uns32; W : Width; Full : Boolean) is
   begin
      if Full then
         return;
      end if;
      Wr (" (");
      if W > 1 then
         Wr_Uns32 (Off + W - 1);
         Wr (" downto ");
      end if;
      Wr_Uns32 (Off);
      Wr (')');
   end Disp_Suffix;

   procedure Disp_In_Lhs
     (Wname : Sname; Off : Uns32; W : Width; Full : Boolean) is
   begin
      Wr ("  ");
      Put_Name (Wname, Language_Vhdl);
      Disp_Suffix (Off, W, Full);
      Wr (" <= ");
   end Disp_In_Lhs;

   procedure Disp_Out_Rhs
     (Wname : Sname; Off : Uns32; W : Width; Full : Boolean) is
   begin
      Put_Name (Wname, Language_Vhdl);
      Disp_Suffix (Off, W, Full);
   end Disp_Out_Rhs;

   --  True if the architecture uses packages that also declare types signed
   --  and unsigned, so that the declarations of numeric_std are not directly
   --  visible.
   Has_Numeric_Conflict : Boolean := False;

   function Is_Conflicting_Package (Pkg : Node) return Boolean is
   begin
      return Get_Kind (Pkg) = Iir_Kind_Package_Declaration
        and then (Get_Identifier (Pkg) = Std_Names.Name_Std_Logic_Arith
                    or else Get_Identifier (Pkg) = Std_Names.Name_Numeric_Bit);
   end Is_Conflicting_Package;

   --  Return True if one of the context items of UNIT is a use clause for a
   --  package that conflicts with numeric_std.
   function Use_Conflicting_Package (Unit : Node) return Boolean
   is
      Item : Node;
      Clause : Node;
      Name : Node;
   begin
      Item := Get_Context_Items (Unit);
      while Item /= Null_Node loop
         if Get_Kind (Item) = Iir_Kind_Use_Clause then
            Clause := Item;
            while Clause /= Null_Node loop
               Name := Get_Selected_Name (Clause);
               if Name /= Null_Node
                 and then Get_Kind (Name) in Iir_Kinds_Denoting_Name
                 | Iir_Kind_Selected_By_All_Name
               then
                  Name := Get_Prefix (Name);
                  if Get_Kind (Name) in Iir_Kinds_Denoting_Name
                    and then Is_Conflicting_Package (Get_Named_Entity (Name))
                  then
                     return True;
                  end if;
               end if;
               Clause := Get_Use_Clause_Chain (Clause);
            end loop;
         end if;
         Item := Get_Chain (Item);
      end loop;
      return False;
   end Use_Conflicting_Package;

   --  Prefix for functions of numeric_std that cannot be overloaded.
   procedure Wr_Numeric_Std_Prefix is
   begin
      if Has_Numeric_Conflict then
         Wr ("ieee.numeric_std.");
      end if;
   end Wr_Numeric_Std_Prefix;

   --  Name of the first non-anonymous type or subtype of ATYPE.
   --  We could directly use the base type, but:
   --  * it is less intuitive
   --  * vhdl2008 base type of 'unsigned' is 'unresolved_unsigned', which is
   --    barely used and not defined in vhdl93
   function Type_Name_Image (Atype : Node) return String
   is
      N : Node;
      Decl : Node;
   begin
      N := Atype;
      loop
         Decl := Get_Type_Declarator (N);
         exit when Decl /= Null_Node;
         N := Get_Parent_Type (N);
      end loop;
      if Has_Numeric_Conflict
        and then Is_Conflicting_Package (Get_Parent (Decl))
      then
         return "ieee." & Name_Table.Image (Get_Identifier (Get_Parent (Decl)))
           & '.' & Name_Table.Image (Get_Identifier (Decl));
      end if;
      return Name_Table.Image (Get_Identifier (Decl));
   end Type_Name_Image;

   --  The nets are 'U' at the start of the simulation, and they are converted
   --  to 0.  If this is not a value of the type TYP, use the lowest value.
   function Is_Zero_In_Range (Typ : Type_Acc) return Boolean is
   begin
      return In_Range (Typ.Drange, 0);
   end Is_Zero_In_Range;

   function Image_Low (Typ : Type_Acc) return String is
   begin
      return Int64'Image (Int64'Min (Typ.Drange.Left, Typ.Drange.Right));
   end Image_Low;

   function Is_Std_Logic_Array (Btype : Node) return Boolean is
   begin
      return Is_One_Dimensional_Array_Type (Btype)
        and then (Get_Base_Type (Get_Element_Subtype (Btype))
                    = Vhdl.Ieee.Std_Logic_1164.Std_Ulogic_Type);
   end Is_Std_Logic_Array;

   procedure Disp_Converter (Wname : Sname;
                             Pfx : String;
                             Off : Uns32;
                             Ptype : Node;
                             Typ : Type_Acc;
                             Full : Boolean;
                             Expand_Rec : Boolean;
                             Is_Out : Boolean);

   --  PTYPE is the type of the original port, while TYP is the type of
   --  the netlist port.
   procedure Disp_Converter_Enumeration (Wname : Sname;
                                         Pfx : String;
                                         Off : Uns32;
                                         Ptype : Node;
                                         Typ : Type_Acc;
                                         Full : Boolean;
                                         Is_Out : Boolean)
   is
      Btype : constant Node := Get_Base_Type (Ptype);
      W : Width;
   begin
      if Is_Out then
         Wr ("  " & Pfx & " <= ");
         if Btype = Vhdl.Ieee.Std_Logic_1164.Std_Ulogic_Type then
            --  Nothing to do.
            Disp_Out_Rhs (Wname, Off, 1, Full);
            Wr_Line (";");
         elsif Btype = Vhdl.Std_Package.Boolean_Type_Definition then
            Disp_Out_Rhs (Wname, Off, 1, Full);
            Wr_Line (" = '1';");
         elsif Btype = Vhdl.Std_Package.Bit_Type_Definition then
            Wr ("to_bit (");
            Disp_Out_Rhs (Wname, Off, 1, Full);
            Wr_Line (");");
         else
            --  Any other enum.
            W := Typ.W;
            Wr (Type_Name_Image (Ptype));
            Wr ("'val (to_integer(unsigned");
            if W = 1 then
               Wr ("'(0 => ");
            else
               Wr ('(');
            end if;
            Disp_Out_Rhs (Wname, Off, W, Full);
            Wr (")))");
            if not Is_Zero_In_Range (Typ) then
               Wr (" when not is_x (");
               Disp_Out_Rhs (Wname, Off, W, Full);
               Wr (") else " & Type_Name_Image (Ptype)
                     & "'val (" & Image_Low (Typ) & ")");
            end if;
            Wr_Line (";");
         end if;
      else
         if Btype = Vhdl.Ieee.Std_Logic_1164.Std_Ulogic_Type then
            --  Nothing to do.
            Disp_In_Lhs (Wname, Off, 1, Full);
            Wr_Line (Pfx & ";");
         else
            --  Any other enum.
            W := Typ.W;
            Disp_In_Lhs (Wname, Off, W, Full);
            if W = 1 then
               Wr ("'0' when ");
            else
               Wr ("std_logic_vector(");
               Wr_Numeric_Std_Prefix;
               Wr ("to_unsigned(");
            end if;
            Wr (Type_Name_Image (Ptype));
            Wr ("'pos (" & Pfx & ")");
            if W = 1 then
               Wr (" = 0 else '1';");
            else
               Wr ("," & Width'Image (W) & "));");
            end if;
            Wr_Line;
         end if;
      end if;
   end Disp_Converter_Enumeration;

   --  PTYPE is the type of the original port, while TYP is the type of
   --  the netlist port.
   procedure Disp_Converter_Integer (Wname : Sname;
                                     Pfx : String;
                                     Off : Uns32;
                                     Ptype : Node;
                                     Typ : Type_Acc;
                                     Full : Boolean;
                                     Is_Out : Boolean)
   is
      W : constant Width := Typ.W;
      --  to_integer, to_signed and to_unsigned work on INTEGER.  A port
      --  whose type is not a subtype of INTEGER (like 'type t is range
      --  0 to 200') needs an explicit type conversion.
      Is_Std_Integer : constant Boolean :=
        Get_Base_Type (Ptype) = Vhdl.Std_Package.Integer_Type_Definition;
   begin
      if Is_Out then
         Wr ("  " & Pfx & " <= ");
         if not Is_Std_Integer then
            Wr (Type_Name_Image (Ptype) & " (");
         end if;
         Wr ("to_integer (");
         if Typ.Drange.Is_Signed then
            Wr ("signed");
         else
            Wr ("unsigned");
         end if;
         if W = 1 then
            Wr ("'(0 => ");
         else
            Wr (" (");
         end if;
         Disp_Out_Rhs (Wname, Off, W, Full);
         Wr ("))");
         if not Is_Std_Integer then
            Wr (')');
         end if;
         if not Is_Zero_In_Range (Typ) then
            Wr (" when not is_x (");
            Disp_Out_Rhs (Wname, Off, W, Full);
            Wr (") else" & Image_Low (Typ));
         end if;
         Wr_Line (";");
      else
         Disp_In_Lhs (Wname, Off, W, Full);
         if W > 1 then
            Wr ("std_logic_vector(");
         end if;
         Wr_Numeric_Std_Prefix;
         if Typ.Drange.Is_Signed then
            Wr ("to_signed(");
         else
            Wr ("to_unsigned(");
         end if;
         if Is_Std_Integer then
            Wr (Pfx);
         else
            Wr ("integer (" & Pfx & ")");
         end if;
         Wr ("," & Width'Image (W) & ")");
         if W > 1 then
            Wr (")");
         elsif W = 1 then
            Wr ("(0)");
         end if;
         Wr_Line (";");
      end if;
   end Disp_Converter_Integer;

   function Is_Enumeration_Index (Ptype : Node) return Boolean is
   begin
      return Get_Kind (Get_Base_Type (Get_Index_Type (Ptype, 0)))
        = Iir_Kind_Enumeration_Type_Definition;
   end Is_Enumeration_Index;

   --  Image of the index at position POS, for the dimension DIM of PTYPE.
   function Index_Image (Ptype : Node; Dim : Natural; Pos : Int32)
                        return String
   is
      Indexes : constant Node_Flist := Get_Index_Subtype_List (Ptype);
      Index : constant Node :=
        Get_Base_Type (Get_Index_Type (Get_Nth_Element (Indexes, Dim - 1)));
   begin
      if Get_Kind (Index) = Iir_Kind_Enumeration_Type_Definition then
         return Name_Table.Image
           (Get_Identifier
              (Get_Nth_Element (Get_Enumeration_Literal_List (Index),
                                Natural (Pos))));
      else
         return Int32'Image (Pos);
      end if;
   end Index_Image;

   --  Convert each element of an array.
   --  PTYPE is the type of the array, and DIM the current dimension.
   --  PFX is the prefix, including the parenthesis and the indexes of the
   --  previous dimensions.
   procedure Disp_Converter_Elements (Wname : Sname;
                                      Pfx : String;
                                      Off : Uns32;
                                      Ptype : Node;
                                      Dim : Positive;
                                      Typ : Type_Acc;
                                      Full : Boolean;
                                      Is_Out : Boolean)
   is
      Bnd : Bound_Type renames Typ.Abound;
      El_W : constant Width := Get_Type_Width (Typ.Arr_El);
      Idx : Int32;
   begin
      for I in 1 .. Bnd.Len loop
         case Bnd.Dir is
            when Dir_To =>
               Idx := Bnd.Right - Int32 (I - 1);
            when Dir_Downto =>
               Idx := Bnd.Right + Int32 (I - 1);
         end case;
         declare
            Name : constant String := Pfx & Index_Image (Ptype, Dim, Idx);
         begin
            if Typ.Alast then
               Disp_Converter
                 (Wname, Name & ")", Off + (I - 1) * El_W,
                  Get_Element_Subtype (Ptype), Typ.Arr_El,
                  Full, False, Is_Out);
            else
               Disp_Converter_Elements
                 (Wname, Name & ",", Off + (I - 1) * El_W,
                  Ptype, Dim + 1, Typ.Arr_El, Full, Is_Out);
            end if;
         end;
      end loop;
   end Disp_Converter_Elements;

   procedure Disp_Converter_Array (Wname : Sname;
                                   Pfx : String;
                                   Off : Uns32;
                                   Ptype : Node;
                                   Typ : Type_Acc;
                                   Full : Boolean;
                                   Is_Out : Boolean)
   is
      Btype : constant Node := Get_Base_Type (Ptype);
      W : constant Width := Typ.Abound.Len;
   begin
      if Btype = Vhdl.Ieee.Std_Logic_1164.Std_Logic_Vector_Type then
         --  Nothing to do.
         if Is_Out then
            Wr ("  " & Pfx);
            if W = 1 then
               Wr (" (" & Pfx & "'left)");
            end if;
            Wr (" <= ");
            Disp_Out_Rhs (Wname, Off, W, Full);
         else
            Disp_In_Lhs (Wname, Off, W, Full);
            Wr (Pfx);
            if W = 1 then
               --  This is an array of length 1.  A scalar is used in the
               --  netlist.
               Wr (" (" & Pfx & "'left)");
            end if;
         end if;
         Wr_Line (";");
      elsif Btype = Vhdl.Std_Package.Bit_Vector_Type_Definition then
         --  Nothing to do.
         if Is_Out then
            Wr ("  " & Pfx);
            if W = 1 then
               --  This is an array of length 1.  A scalar is used in the
               --  netlist.
               Wr (" (" & Pfx & "'left) <= to_bit (");
            else
               Wr (" <= to_bitvector (");
            end if;
            Disp_Out_Rhs (Wname, Off, W, Full);
            Wr_Line (");");
         else
            Disp_In_Lhs (Wname, Off, W, Full);
            if W = 1 then
               Wr ("to_stdulogic (" & Pfx & " (" & Pfx & "'left))");
            else
               Wr ("to_stdlogicvector (" & Pfx & ")");
            end if;
            Wr_Line (";");
         end if;
      elsif Is_Std_Logic_Array (Btype)
        and then not Is_Enumeration_Index (Btype)
        and then (Full or else Is_Out
                    or else (Typ.Abound.Left >= 0
                               and then Typ.Abound.Right >= 0))
      then
         --  Note: an array with negative bounds (like sfixed) cannot be
         --  converted to std_logic_vector.
         if Is_Out then
            --  unsigned, signed or a compatible array.
            Wr ("  " & Pfx);
            if W = 1 then
               Wr ("(" & Pfx & "'left) <= ");
               Disp_Out_Rhs (Wname, Off, W, Full);
               Wr_Line (";");
            else
               Wr (" <= ");
               Wr (Type_Name_Image (Ptype));
               Wr ("(");
               Disp_Out_Rhs (Wname, Off, W, Full);
               Wr_Line (");");
            end if;
         else
            Disp_In_Lhs (Wname, Off, W, Full);
            if W /= 1 then
               if Full then
                  Disp_Signal_Subtype (Wname);
               else
                  Wr ("std_logic_vector");
               end if;
               Wr ("(");
            end if;
            Wr (Pfx);
            if W = 1 then
               --  This is an array of length 1.  A scalar is used in the
               --  netlist.
               Wr (" (" & Pfx & "'left)");
            end if;
            if W /= 1 then
               Wr (')');
            end if;
            Wr_Line (";");
         end if;
      else
         --  Other arrays: convert for each sub-element.
         --  The net is a scalar if there is only one bit.
         Disp_Converter_Elements
           (Wname, Pfx & " (", Off, Ptype, 1, Typ,
            Full and Typ.W = 1, Is_Out);
      end if;
   end Disp_Converter_Array;

   --  PTYPE is the type of the original port, while TYP is the type of
   --  the netlist port.
   --  EXPAND_REC is set to true to expand records.  Records within arrays are
   --   not expanded.
   --  FULL means the whole net should be converted (not a slice).
   procedure Disp_Converter (Wname : Sname;
                             Pfx : String;
                             Off : Uns32;
                             Ptype : Node;
                             Typ : Type_Acc;
                             Full : Boolean;
                             Expand_Rec : Boolean;
                             Is_Out : Boolean)
   is
      Btype : constant Node := Get_Base_Type (Ptype);
   begin
      if Typ.W = 0 then
         --  Null array, or type with only one value (which is therefore also
         --  the default value).
         return;
      end if;

      case Get_Kind (Btype) is
         when Iir_Kind_Enumeration_Type_Definition =>
            Disp_Converter_Enumeration
              (Wname, Pfx, Off, Ptype, Typ, Full, Is_Out);
         when Iir_Kind_Integer_Type_Definition =>
            Disp_Converter_Integer
              (Wname, Pfx, Off, Ptype, Typ, Full, Is_Out);
         when Iir_Kind_Array_Type_Definition =>
            Disp_Converter_Array
              (Wname, Pfx, Off, Ptype, Typ, Full, Is_Out);
         when Iir_Kind_Record_Type_Definition =>
            declare
               Els : constant Node_Flist :=
                 Get_Elements_Declaration_List (Ptype);
            begin
               for I in Flist_First .. Flist_Last (Els) loop
                  declare
                     El : constant Node := Get_Nth_Element (Els, I);
                     El_Id : constant Name_Id := Get_Identifier (El);
                     Et : Rec_El_Type renames
                       Typ.Rec.E (Iir_Index32 (I + 1));
                     Rec_Full : constant Boolean :=
                       Expand_Rec or (Full and Typ.W = 1);
                  begin
                     if Expand_Rec then
                        --  Each field is now its own leaf port; extend the
                        --  signal name and reset the bit offset to 0.
                        Disp_Converter
                          (New_Sname_Field (El_Id, Wname),
                           Pfx & '.' & Name_Table.Image (El_Id),
                           0,
                           Get_Type (El), Et.Typ, Rec_Full, True, Is_Out);
                     else
                        Disp_Converter
                          (Wname,
                           Pfx & '.' & Name_Table.Image (Get_Identifier (El)),
                           Off + Et.Offs.Net_Off,
                           Get_Type (El), Et.Typ, Rec_Full, False, Is_Out);
                     end if;
                  end;
               end loop;
            end;
         when others =>
            Error_Kind ("disp_converter", Ptype);
      end case;
   end Disp_Converter;

   --  Disp conversion for output port (so in the form o <= wrap_o).
   --  Disp conversion for output port (so in the form wrap_i <= i).
   procedure Disp_Port_Converter (Inst : Synth_Instance_Acc;
                                  Port : Node;
                                  Is_Out : Boolean)
   is
      Port_Id : constant Name_Id := Get_Identifier (Port);
      Port_Name : constant String := Name_Table.Image (Port_Id);
      Port_Type : constant Node := Get_Type (Port);
      Typ : constant Type_Acc := Get_Subtype_Object (Inst, Port_Type);
      Wname : Sname;
   begin
      Wname := New_Sname_User (Std_Names.Name_Wrap, No_Sname);
      Wname := New_Sname_User (Port_Id, Wname);

      if Get_Kind (Get_Base_Type (Port_Type)) = Iir_Kind_Record_Type_Definition
      then
         --  Expand
         declare
            Els : constant Node_Flist :=
              Get_Elements_Declaration_List (Port_Type);
         begin
            for I in Flist_First .. Flist_Last (Els) loop
               declare
                  El : constant Node := Get_Nth_Element (Els, I);
                  El_Id : constant Name_Id := Get_Identifier (El);
                  Et : Rec_El_Type renames
                    Typ.Rec.E (Iir_Index32 (I + 1));
               begin
                  Disp_Converter
                    (New_Sname_Field (El_Id, Wname),
                     Port_Name & '.' & Name_Table.Image (El_Id),
                     0, Get_Type (El), Et.Typ, True, True, Is_Out);
               end;
            end loop;
         end;
      else
         Disp_Converter
           (Wname, Port_Name, 0, Port_Type, Typ, True, False, Is_Out);
      end if;
   end Disp_Port_Converter;

   procedure Disp_Array_View_Converter (Wname : Sname;
                                        View_Name : String;
                                        View : Node;
                                        Reversed : Boolean;
                                        View_Type : Node;
                                        Typ : Type_Acc);

   procedure Disp_Record_View_Converter (Wname : Sname;
                                         View_Name : String;
                                         View : Node;
                                         Reversed : Boolean;
                                         View_Type : Node;
                                         Typ : Type_Acc)
   is
      Def_List : constant Iir_Flist := Get_Elements_Definition_List (View);
      Rec_List : constant Node_Flist :=
        Get_Elements_Declaration_List (View_Type);
      View_El : Node;
      El_Typ : Type_Acc;
      El : Node;
      El_Type : Node;
      El_Id : Name_Id;
   begin
      for I in Flist_First .. Flist_Last (Def_List) loop
         View_El := Get_Nth_Element (Def_List, I);
         El := Get_Nth_Element (Rec_List, I);
         El_Id := Get_Identifier (El);
         El_Typ := Typ.Rec.E (Iir_Index32 (I + 1)).Typ;
         El_Type := Get_Type (El);
         case Get_Kind (View_El) is
            when Iir_Kind_Simple_Mode_View_Element =>
               Disp_Converter
                 (New_Sname_Field (El_Id, Wname),
                  View_Name & '.' & Name_Table.Image (El_Id),
                  0, El_Type, El_Typ, True, True,
                  (Get_Mode (View_El) /= Iir_In_Mode) xor Reversed);
            when Iir_Kind_Record_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Disp_Record_View_Converter
                    (New_Sname_Field (El_Id, Wname),
                     View_Name & '.' & Name_Table.Image (El_Id),
                     Sub_Ind, Reversed xor Sub_Reversed, El_Type, El_Typ);
               end;
            when Iir_Kind_Array_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Disp_Array_View_Converter
                    (New_Sname_Field (El_Id, Wname),
                     View_Name & '.' & Name_Table.Image (El_Id),
                     Sub_Ind, Reversed xor Sub_Reversed, El_Type, El_Typ);
               end;
            when others =>
               raise Internal_Error;
         end case;
      end loop;
   end Disp_Record_View_Converter;

   procedure Disp_Array_View_Converter (Wname : Sname;
                                        View_Name : String;
                                        View : Node;
                                        Reversed : Boolean;
                                        View_Type : Node;
                                        Typ : Type_Acc)
   is
      Bnd : constant Bound_Type := Get_Array_Bound (Typ);
      Last_Dim : constant Boolean := Is_Last_Dimension (Typ);
      El_Typ : constant Type_Acc := Get_Array_Element (Typ);
      Idx : Int32;
      El_Type : Node;
   begin
      if Last_Dim then
         El_Type := Get_Element_Subtype (View_Type);
      else
         El_Type := View_Type;
      end if;
      Idx := Bnd.Left;
      for I in 1 .. Bnd.Len loop
         declare
            Sub_Name : constant String :=
              View_Name & "(" & Int32'Image (Idx) & ")";
            Sub_Wname : constant Sname := New_Sname_Index (Idx, Wname);
         begin
            if Last_Dim then
               Disp_Record_View_Converter
                 (Sub_Wname, Sub_Name, View, Reversed, El_Type, El_Typ);
            else
               Disp_Array_View_Converter
                 (Sub_Wname, Sub_Name, View, Reversed, El_Type, El_Typ);
            end if;
         end;
         case Bnd.Dir is
            when Dir_To =>
               Idx := Idx + 1;
            when Dir_Downto =>
               Idx := Idx - 1;
         end case;
      end loop;
   end Disp_Array_View_Converter;

   procedure Disp_View_Converter (Inst : Synth_Instance_Acc;
                                  Port : Node)
   is
      Ind : constant Node := Get_Mode_View_Indication (Port);
      Port_Id : constant Name_Id := Get_Identifier (Port);
      Port_Name : constant String := Name_Table.Image (Port_Id);
      Port_Type : constant Node := Get_Type (Port);
      Typ : constant Type_Acc := Get_Subtype_Object (Inst, Port_Type);
      Wname : Sname;
      View : Node;
      Reversed : Boolean;
   begin
      Extract_Mode_View_Decl (Get_Name (Ind), View, Reversed);

      Wname := New_Sname_User (Std_Names.Name_Wrap, No_Sname);
      Wname := New_Sname_User (Port_Id, Wname);

      case Iir_Kinds_Mode_View_Indication (Get_Kind (Ind)) is
         when Iir_Kind_Record_Mode_View_Indication =>
            Disp_Record_View_Converter
              (Wname, Port_Name, View, Reversed, Port_Type, Typ);
         when Iir_Kind_Array_Mode_View_Indication =>
            Disp_Array_View_Converter
              (Wname, Port_Name, View, Reversed, Port_Type, Typ);
      end case;
   end Disp_View_Converter;

   function Has_Floating_Type (Atype : Node) return Boolean is
   begin
      case Get_Kind (Atype) is
         when Iir_Kind_Floating_Subtype_Definition =>
            return True;
         when others =>
            return False;
      end case;
   end Has_Floating_Type;

   --  Return the names of the attributes declared in entity ENT.
   function Get_Entity_Attributes (Ent : Node) return Name_Id_Array
   is
      Decl : Node;
      Nbr : Natural;
   begin
      Nbr := 0;
      Decl := Get_Declaration_Chain (Ent);
      while Decl /= Null_Node loop
         if Get_Kind (Decl) = Iir_Kind_Attribute_Declaration then
            Nbr := Nbr + 1;
         end if;
         Decl := Get_Chain (Decl);
      end loop;

      declare
         Res : Name_Id_Array (1 .. Nbr);
      begin
         Nbr := 0;
         Decl := Get_Declaration_Chain (Ent);
         while Decl /= Null_Node loop
            if Get_Kind (Decl) = Iir_Kind_Attribute_Declaration then
               Nbr := Nbr + 1;
               --  Same as in Synth_Attribute_Value.
               Res (Nbr) := Get_Source_Identifier (Decl);
            end if;
            Decl := Get_Chain (Decl);
         end loop;
         return Res;
      end;
   end Get_Entity_Attributes;

   procedure Disp_Vhdl_Wrapper
     (Ent : Node; Top : Module; Inst : Synth_Instance_Acc)
   is
      Unit : constant Node := Get_Design_Unit (Ent);
      Main : constant Module := Netlists.Utils.Extract_Main_User_Module (Top);
      Port : Node;
   begin
      --  Ports with a floating point type are not supported.
      Port := Get_Port_Chain (Ent);
      while Port /= Null_Node loop
         if Has_Floating_Type (Get_Type (Port)) then
            Error_Msg_Elab
              (Port, "cannot output vhdl: %n has a floating point type",
               (1 => +Port));
            return;
         end if;

         Port := Get_Chain (Port);
      end loop;

      --  Disp the original design unit.
      Vhdl.Prints.Disp_Vhdl (Unit);

      --  Disp sub-units.
      Disp_Vhdl_Submodules (Main);
      Wr_Line;

      if Inst /= null then
         Main_Entity := Ent;
         Main_Inst := Inst;
         Inout_Port_Bit_Hook := Inout_Port_Bit'Access;
      end if;

      --  Rename ports.
      declare
         Name_Wrap : Name_Id;
         Pfx_Wrap : Sname;
         Pfx, N_Pfx : Sname;
      begin
         Name_Wrap := Name_Table.Get_Identifier ("wrap");
         Pfx_Wrap := New_Sname_User (Name_Wrap, No_Sname);
         for P of Ports_Desc (Main) loop
            --  INOUT ports are handled specially.
            if P.Dir /= Port_Inout
              or else (Inst /= null and then Inout_Port_Bit (P.Name, 0, False))
            then
               Pfx := P.Name;
               loop
                  N_Pfx := Get_Sname_Prefix (Pfx);
                  exit when N_Pfx = No_Sname;
                  Pfx := N_Pfx;
               end loop;
               --  Prefixes are shared for records/views.
               --  Only add the "wrap" prefix if not already added.
               if Get_Sname_Suffix (Pfx) /= Name_Wrap then
                  Set_Sname_Prefix (Pfx, Pfx_Wrap);
               end if;
            end if;
         end loop;
      end;

      Wr_Line ("library ieee;");
      Wr_Line ("use ieee.std_logic_1164.all;");
      Wr_Line ("use ieee.numeric_std.all;");
      Wr_Line;
      Wr ("architecture rtl of ");
      Wr (Name_Table.Image (Get_Identifier (Ent)));
      Wr_Line (" is");

      Has_Numeric_Conflict := Use_Conflicting_Package (Unit);
      if Has_Numeric_Conflict then
         --  Make the types of numeric_std directly visible.
         Wr_Line ("  subtype unsigned is ieee.numeric_std.unsigned;");
         Wr_Line ("  subtype signed is ieee.numeric_std.signed;");
      end if;

      --  Declare nets for the ports.
      Disp_Ports_As_Signals (Main);

      Disp_Architecture_Declarations (Main, Get_Entity_Attributes (Ent));

      Wr_Line ("begin");
      if Inst /= null then
         --  TODO: add assert for the value of the generics.
         null;
      end if;

      --  Add statements to convert between nets and ports.
      Port := Get_Port_Chain (Ent);
      while Port /= Null_Node loop
         if Get_Kind (Port) = Iir_Kind_Interface_View_Declaration then
            Disp_View_Converter (Inst, Port);
         else
            case Get_Mode (Port) is
               when Iir_In_Mode =>
                  Disp_Port_Converter (Inst, Port, False);
               when Iir_Out_Mode
                 | Iir_Buffer_Mode =>
                  Disp_Port_Converter (Inst, Port, True);
               when others =>
                  --  Inout ports are handled by Disp_Inout_Port.
                  null;
            end case;
         end if;
         Port := Get_Chain (Port);
      end loop;

      Disp_Inout_Reads (Main);

      Disp_Architecture_Statements (Main);
      Wr_Line ("end rtl;");

      Inout_Port_Bit_Hook := null;
   end Disp_Vhdl_Wrapper;
end Synth.Disp_Vhdl;
