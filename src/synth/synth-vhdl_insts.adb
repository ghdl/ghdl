--  Instantiation synthesis.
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

with GNAT.SHA1;

with Types_Utils; use Types_Utils;
with Name_Table;
with Std_Names;
with Hash; use Hash;
with Dyn_Tables;
with Interning;
with Areapools;
with Synthesis; use Synthesis;

with Grt.Algos;

with Netlists; use Netlists;
with Netlists.Builders; use Netlists.Builders;
with Netlists.Concats;
with Netlists.Folds; use Netlists.Folds;
with Netlists.Locations; use Netlists.Locations;


with Vhdl.Utils; use Vhdl.Utils;
with Vhdl.Errors;
with Vhdl.Evaluation;
with Vhdl.Ieee.Math_Real;
with Vhdl.Sem_Inst;
with Vhdl.Std_Package;

with Elab.Memtype; use Elab.Memtype;
with Elab.Vhdl_Objtypes; use Elab.Vhdl_Objtypes;
with Elab.Vhdl_Values; use Elab.Vhdl_Values;
with Elab.Vhdl_Files;
with Elab.Debugger;
with Elab.Vhdl_Errors;

with Synth.Vhdl_Environment; use Synth.Vhdl_Environment.Env;
with Synth.Vhdl_Stmts; use Synth.Vhdl_Stmts;
with Synth.Vhdl_Decls; use Synth.Vhdl_Decls;
with Synth.Vhdl_Expr; use Synth.Vhdl_Expr;
with Synth.Vhdl_Oper;
with Synth.Source; use Synth.Source;
with Synth.Errors;
with Synth.Vhdl_Context; use Synth.Vhdl_Context;

package body Synth.Vhdl_Insts is
   Global_Base_Instance : Base_Instance_Acc;

   package Instance_Tables is new Dyn_Tables
     (Table_Component_Type => Synth_Instance_Acc,
      Table_Index_Type => Integer,
      Table_Low_Bound => 0);

   procedure Synth_Instance_Design (Syn_Inst : Synth_Instance_Acc;
                                    Entity : Node;
                                    Arch : Node);

   function Last_Inst_Index return Uns32;

   --  Return True if entity or architecture UNIT was expanded for an instance.
   --  In that case, its parent is not a design unit.
   function Is_Expanded_Unit (Unit : Node) return Boolean
   is
      Parent : constant Node := Get_Parent (Unit);
   begin
      return Parent = Null_Node
        or else Get_Kind (Parent) /= Iir_Kind_Design_Unit;
   end Is_Expanded_Unit;

   --  Return the design unit of entity or architecture UNIT.
   function Get_Orig_Design_Unit (Unit : Node) return Node is
   begin
      if Is_Expanded_Unit (Unit) then
         return Get_Design_Unit (Vhdl.Sem_Inst.Get_Origin (Unit));
      else
         return Get_Design_Unit (Unit);
      end if;
   end Get_Orig_Design_Unit;

   --  Return the library of entity or architecture UNIT.
   function Get_Unit_Library (Unit : Node) return Node is
   begin
      return Get_Library (Get_Design_File (Get_Orig_Design_Unit (Unit)));
   end Get_Unit_Library;

   --  Parameters that define an instance.
   type Inst_Params is record
      --  Declaration: either the entity or the component.
      Decl : Node;
      --  Implementation: the architecture or Null_Node for black boxes.
      Arch : Node;
      --  Configuration (Null_Node for black boxes).
      Config : Node;
      --  Values of generics.
      Syn_Inst : Synth_Instance_Acc;
      --  Encoding if the instance name.
      Encoding : Name_Encoding;
   end record;

   type Inst_Object is record
      Decl : Node;
      Arch : Node;
      Config : Node;
      Syn_Inst : Synth_Instance_Acc;
      M : Module;
      --  Encoding if the instance name.
      Encoding : Name_Encoding;
   end record;

   function Hash (Params : Inst_Params) return Hash_Value_Type
   is
      Res : Hash_Value_Type;
   begin
      Res := Hash_Value_Type (Params.Decl);
      Res := Res xor Hash_Value_Type (Params.Arch);
      Res := Res xor Hash_Value_Type (Params.Config);
      --  TODO: hash generics
      return Res;
   end Hash;

   function Equal (Obj : Inst_Object; Params : Inst_Params) return Boolean
   is
      Inter : Node;
   begin
      if Obj.Decl /= Params.Decl
        or else Obj.Arch /= Params.Arch
        or else Obj.Config /= Params.Config
      then
         return False;
      end if;
      Inter := Get_Generic_Chain (Params.Decl);
      while Inter /= Null_Node loop
         case Get_Kind (Inter) is
            when Iir_Kind_Interface_Constant_Declaration =>
               if not Is_Equal (Get_Value (Obj.Syn_Inst, Inter),
                               Get_Value (Params.Syn_Inst, Inter))
               then
                  return False;
               end if;
            when Iir_Kind_Interface_Type_Declaration =>
               declare
                  Type_Def : constant Node :=
                    Get_Interface_Type_Definition (Inter);
               begin
                  if not Are_Types_Equal
                    (Get_Subtype_Object (Obj.Syn_Inst, Type_Def),
                     Get_Subtype_Object (Params.Syn_Inst, Type_Def))
                  then
                     return False;
                  end if;
               end;
            when Iir_Kinds_Interface_Subprogram_Declaration =>
               --  The entity is expanded for each instance, so this is the
               --  same instance.
               null;
            when Iir_Kind_Interface_Package_Declaration =>
               if Get_Package_Object (Obj.Syn_Inst, Inter)
                 /= Get_Package_Object (Params.Syn_Inst, Inter)
               then
                  return False;
               end if;
            -- Other kinds of generics not supported yet.
            when others => Vhdl.Errors.Error_Kind ("inst_object.equal", Inter);
         end case;
         Inter := Get_Chain (Inter);
      end loop;

      --  For ports: if the type is not constrained, it is set by the
      --  association.
      Inter := Get_Port_Chain (Params.Decl);
      while Inter /= Null_Node loop
         case Get_Kind (Inter) is
            when Iir_Kind_Interface_Signal_Declaration
               | Iir_Kind_Interface_View_Declaration =>
               if not Is_Fully_Constrained_Type (Get_Type (Inter)) then
                  if not Are_Types_Equal
                    (Get_Value (Obj.Syn_Inst, Inter).Typ,
                     Get_Value (Params.Syn_Inst, Inter).Typ)
                  then
                     return False;
                  end if;
               end if;
            when others => raise Internal_Error;
         end case;
         Inter := Get_Chain (Inter);
      end loop;

      return True;
   end Equal;

   procedure Hash_Uns64 (C : in out GNAT.SHA1.Context; Val : Uns64)
   is
      V : Uns64;
      S : String (1 .. 8);
   begin
      --  Store to S using little endianness.
      V := Val;
      for I in S'Range loop
         S (I) := Character'Val (V and 16#ff#);
         V := Shift_Right (V, 8);
      end loop;

      GNAT.SHA1.Update (C, S);
   end Hash_Uns64;

   procedure Hash_Memory (C : in out GNAT.SHA1.Context;
                          M : Memory_Ptr;
                          Typ : Type_Acc)
   is
      S : String (1 .. Natural (Typ.Sz));
      for S'Address use M (0)'Address;
      pragma Import (Ada, S);
   begin
      GNAT.SHA1.Update (C, S);
   end Hash_Memory;

   procedure Hash_Bound (C : in out GNAT.SHA1.Context; B : Bound_Type) is
   begin
      Hash_Uns64 (C, Direction_Type'Pos (B.Dir));
      Hash_Uns64 (C, To_Uns64 (Int64 (B.Left)));
      Hash_Uns64 (C, To_Uns64 (Int64 (B.Right)));
   end Hash_Bound;

   procedure Hash_Bounds (C : in out GNAT.SHA1.Context; Typ : Type_Acc) is
   begin
      case Typ.Kind is
         when Type_Vector =>
            Hash_Bound (C, Typ.Abound);
         when Type_Array =>
            declare
               T : Type_Acc;
            begin
               T := Typ;
               loop
                  Hash_Bound (C, T.Abound);
                  exit when T.Alast;
                  T := T.Arr_El;
               end loop;
            end;
         when Type_Record =>
            for I in Typ.Rec.E'Range loop
               Hash_Bounds (C, Typ.Rec.E (I).Typ);
            end loop;
         when Type_Bit
           | Type_Logic =>
            null;
         when Type_Discrete =>
            Hash_Uns64 (C, Direction_Type'Pos (Typ.Drange.Dir));
            Hash_Uns64 (C, To_Uns64 (Typ.Drange.Left));
            Hash_Uns64 (C, To_Uns64 (Typ.Drange.Right));
         when others => raise Internal_Error;
      end case;
   end Hash_Bounds;

   procedure Hash_Const (C : in out GNAT.SHA1.Context;
                         Val : Value_Acc;
                         Typ : Type_Acc) is
   begin
      pragma Assert (Val.Kind = Value_Memory);
      Hash_Memory (C, Val.Mem, Typ);
   end Hash_Const;

   function Create_Module_Name_Hash (Params : Inst_Params;
                                     Arch_Id : Name_Id) return Sname
   is
      use GNAT.SHA1;
      Decl : constant Node := Params.Decl;
      Id : constant Name_Id := Get_Identifier (Decl);
      Generics : constant Node := Get_Generic_Chain (Decl);
      Ports : constant Node := Get_Port_Chain (Decl);
      Ctxt : GNAT.SHA1.Context;
      Has_Hash : Boolean;

      --  Create a buffer, store the entity name.
      --  For each generic:
      --  * write the value for integers.
      --  * write the identifier for enumerated type with only non-extended
      --    identifiers.
      --  * hash all other values
      --  Append the hash if any.
      use Name_Table;
      Id_Len : constant Natural := Get_Name_Length (Id);
      Arch_Id_Len : constant Natural := Get_Name_Length (Arch_Id);
      Lib_Id : constant Name_Id := Get_Identifier
        (Get_Unit_Library (Decl));
      Lib_Id_Len : constant Natural := Get_Name_Length (Lib_Id);
      Str_Len : constant Natural :=
        Id_Len + 2 + Arch_Id_Len + 2 + Lib_Id_Len + 512;

      --  True in practice (and used to set the length of STR, but doesn't work
      --  anymore with gcc/gnat 11.
      --  pragma Assert (GNAT.SHA1.Hash_Length = 20);
      Str : String (1 .. Str_Len + 41);
      Len : Natural;

      --  If true, add a uniq number because of non-(easily-)hashable generic
      Add_Uniq : Boolean;

      Gen_Decl : Node;
      Gen : Valtyp;
   begin
      Add_Uniq := False;

      --  Put entity name.
      Len := Id_Len;
      Str (1 .. Len) := Get_Name_Ptr (Id) (1 .. Len);

      --  Append architecture name.
      Str (Len + 1 .. Len + 2) := "_B";
      Len := Len + 2;
      Str (Len + 1 .. Len + Arch_Id_Len) :=
        Get_Name_Ptr (Arch_Id)(1 .. Arch_Id_Len);
      Len := Len + Arch_Id_Len;

      --  Append library name.
      if Lib_Id /= Std_Names.Name_Work then
         Str (Len + 1 .. Len + 2) := "_L";
         Len := Len + 2;
         Str (Len + 1 .. Len + Lib_Id_Len) :=
           Get_Name_Ptr (Lib_Id)(1 .. Lib_Id_Len);
         Len := Len + Lib_Id_Len;
      end if;

      Has_Hash := False;

      Ctxt := GNAT.SHA1.Initial_Context;

      Gen_Decl := Generics;
      while Gen_Decl /= Null_Node loop
         if Get_Kind (Gen_Decl) = Iir_Kind_Interface_Constant_Declaration then
            Gen := Get_Value (Params.Syn_Inst, Gen_Decl);
            Strip_Const (Gen);
            case Gen.Typ.Kind is
               when Type_Discrete =>
                  declare
                     S : constant String :=
                       Uns64'Image (To_Uns64 (Read_Discrete (Gen)));
                  begin
                     if Len + S'Length > Str_Len then
                        Has_Hash := True;
                        Hash_Const (Ctxt, Gen.Val, Gen.Typ);
                     else
                        Str (Len + 1 .. Len + S'Length) := S;
                        pragma Assert (Str (Len + 1) = ' ');
                        Str (Len + 1) := '_';  --  Overwrite the space.
                        Len := Len + S'Length;
                     end if;
                  end;
               when others =>
                  Has_Hash := True;
                  Hash_Const (Ctxt, Gen.Val, Gen.Typ);
            end case;
         else
            --  For non-constant generic, simply add a uniq id.
            Add_Uniq := True;
         end if;
         Gen_Decl := Get_Chain (Gen_Decl);
      end loop;

      declare
         Port_Decl : Node;
         Port_Typ : Type_Acc;
      begin
         Port_Decl := Ports;
         while Port_Decl /= Null_Node loop
            if not Is_Fully_Constrained_Type (Get_Type (Port_Decl)) then
               Port_Typ := Get_Value (Params.Syn_Inst, Port_Decl).Typ;
               Has_Hash := True;
               Hash_Bounds (Ctxt, Port_Typ);
            end if;
            Port_Decl := Get_Chain (Port_Decl);
         end loop;
      end;

      if Add_Uniq then
         declare
            Img : constant String := Uns32'Image (Last_Inst_Index + 1);
         begin
            Str (Len + 1) := '_';
            Len := Len + 1;
            Str (Len + 1 .. Len + Img'Length - 1) := Img (2 .. Img'Last);
            Len := Len + Img'Last - 1;
         end;
      elsif Has_Hash then
         Str (Len + 1) := '_';
         Len := Len + 1;
         Str (Len + 1 .. Len + 40) := GNAT.SHA1.Digest (Ctxt);
         Len := Len + 40;
      end if;

      return New_Sname_User (Get_Identifier (Str (1 .. Len)), No_Sname);
   end Create_Module_Name_Hash;

   function Create_Module_Name (Params : Inst_Params) return Sname
   is
      Arch_Id : Name_Id;
   begin
      case Params.Encoding is
         when Name_Hash =>
            if Params.Arch = Null_Node then
               Arch_Id := Null_Identifier;
            else
               Arch_Id := Get_Identifier (Params.Arch);
            end if;
            return Create_Module_Name_Hash (Params, Arch_Id);

         when Name_Asis
           | Name_Parameters =>
            return New_Sname_User
              (Get_Source_Identifier (Params.Decl), No_Sname);

         when Name_Index => raise Internal_Error; --  TODO.
      end case;
   end Create_Module_Name;

   --  Create the name of an interface.
   function Get_Encoded_Name_Id (Decl : Node; Enc : Name_Encoding)
                                return Name_Id is
   begin
      case Enc is
         when Name_Asis
           | Name_Parameters =>
            return Get_Source_Identifier (Decl);
         when others =>
            return Get_Identifier (Decl);
      end case;
   end Get_Encoded_Name_Id;

   --  Create the name of an interface.
   function Create_Inter_Name (Decl : Node; Enc : Name_Encoding)
                              return Sname is
   begin
      return New_Sname_User (Get_Encoded_Name_Id (Decl, Enc), No_Sname);
   end Create_Inter_Name;

   --  Return the number of leaf-level ports for a type.  A record type
   --  expands each field recursively; sub-records are expanded to leaf level.
   function Count_Nbr_Ports (Typ : Type_Acc) return Port_Nbr is
      Count : Port_Nbr;
   begin
      if Typ.Kind in Type_Records then
         Count := 0;
         for I in Typ.Rec.E'Range loop
            Count := Count + Count_Nbr_Ports (Typ.Rec.E (I).Typ);
         end loop;
         return Count;
      else
         return 1;
      end if;
   end Count_Nbr_Ports;

   procedure Count_Ports (Typ : Type_Acc;
                          Mode : Port_Kind;
                          Val : out Value_Acc;
                          Nbr_Inputs : in out Port_Nbr;
                          Nbr_Outputs : in out Port_Nbr) is
   begin
      case Mode is
         when Port_In =>
            Val := Create_Value_Net (No_Net, Current_Pool);
         when Port_Inout
           | Port_Out =>
            --  Need a wire as the port can be assigned.
            Val := Create_Value_Wire (No_Wire_Id, Current_Pool);
      end case;
      case Mode is
         when Port_In
           | Port_Inout =>
            --  Inout ports are considered as inputs.
            Nbr_Inputs := Nbr_Inputs + Count_Nbr_Ports (Typ);
         when Port_Out =>
            Nbr_Outputs := Nbr_Outputs + Count_Nbr_Ports (Typ);
      end case;
   end Count_Ports;

   procedure Count_Array_View_Ports (Name : Node;
                                     Typ : Type_Acc;
                                     Reversed : Boolean;
                                     Val : out Value_Acc;
                                     Nbr_Inputs : in out Port_Nbr;
                                     Nbr_Outputs : in out Port_Nbr);

   procedure Count_Record_View_Ports (View : Node;
                                      Typ : Type_Acc;
                                      Reversed : Boolean;
                                      Val : out Value_Acc;
                                      Nbr_Inputs : in out Port_Nbr;
                                      Nbr_Outputs : in out Port_Nbr)
   is
      Def_List : constant Iir_Flist := Get_Elements_Definition_List (View);
      View_El : Node;
      El_Typ : Type_Acc;
      Idx : Iir_Index32;
      El_Val : Value_Acc;
   begin
      Val := Create_Value_Record (Typ, Current_Pool);
      for I in Flist_First .. Flist_Last (Def_List) loop
         View_El := Get_Nth_Element (Def_List, I);
         Idx := Iir_Index32 (I + 1);
         El_Typ := Typ.Rec.E (Idx).Typ;
         case Iir_Kinds_Mode_View_Element_Definition (Get_Kind (View_El)) is
            when Iir_Kind_Simple_Mode_View_Element =>
               Count_Ports
                 (El_Typ, Mode_To_Port_Kind (Get_Mode (View_El), Reversed),
                  El_Val, Nbr_Inputs, Nbr_Outputs);
            when Iir_Kind_Record_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Count_Record_View_Ports
                    (Sub_Ind, El_Typ, Reversed xor Sub_Reversed,
                     El_Val, Nbr_Inputs, Nbr_Outputs);
               end;
            when Iir_Kind_Array_Mode_View_Element =>
               Count_Array_View_Ports
                 (Get_Mode_View_Name (View_El), El_Typ, Reversed,
                  El_Val, Nbr_Inputs, Nbr_Outputs);
         end case;
         Val.Arr.E (Idx) := El_Val;
      end loop;
   end Count_Record_View_Ports;

   procedure Count_Array_View_Ports (Name : Node;
                                     Typ : Type_Acc;
                                     Reversed : Boolean;
                                     Val : out Value_Acc;
                                     Nbr_Inputs : in out Port_Nbr;
                                     Nbr_Outputs : in out Port_Nbr)
   is
      El_Typ : constant Type_Acc := Get_Array_Element_Multidim (Typ);
      Sub_View : Node;
      Sub_Reversed : Boolean;
      El_Val : Value_Acc;
   begin
      Extract_Mode_View_Decl (Name, Sub_View, Sub_Reversed);
      Sub_Reversed := Sub_Reversed xor Reversed;

      Val := Create_Value_Array (Typ, Current_Pool);
      for I in Val.Arr.E'Range loop
         Count_Record_View_Ports
           (Sub_View, El_Typ, Sub_Reversed, El_Val, Nbr_Inputs, Nbr_Outputs);
         Val.Arr.E (I) := El_Val;
      end loop;
   end Count_Array_View_Ports;

   procedure Count_View_Ports (Ind : Node;
                               Typ : Type_Acc;
                               Val : out Value_Acc;
                               Nbr_Inputs : in out Port_Nbr;
                               Nbr_Outputs : in out Port_Nbr)
   is
      View : Node;
      Reversed : Boolean;
   begin
      case Iir_Kinds_Mode_View_Indication (Get_Kind (Ind)) is
         when Iir_Kind_Record_Mode_View_Indication =>
            Extract_Mode_View_Decl (Get_Name (Ind), View, Reversed);
            Count_Record_View_Ports
              (View, Typ, Reversed, Val, Nbr_Inputs, Nbr_Outputs);
         when Iir_Kind_Array_Mode_View_Indication =>
            Count_Array_View_Ports
              (Get_Name (Ind), Typ, False, Val, Nbr_Inputs, Nbr_Outputs);
      end case;
   end Count_View_Ports;

   procedure Build_Ports_Desc (Descs : in out Port_Desc_Array;
                               Idx : in out Port_Nbr;
                               Port_Sname : Sname;
                               Pkind : Port_Kind;
                               Order : Uns32;
                               Encoding : Name_Encoding;
                               Typ : Type_Acc;
                               Inter_Type : Node) is
   begin
      if Typ.Kind in Type_Records then
         declare
            Els : constant Node_Flist :=
              Get_Elements_Declaration_List (Inter_Type);
            El : Node;
            El_Sname : Sname;
         begin
            for I in Typ.Rec.E'Range loop
               El := Get_Nth_Element (Els, Natural (I - 1));
               El_Sname := New_Sname_Field
                 (Get_Encoded_Name_Id (El, Encoding), Port_Sname);
               if Typ.Rec.E (I).Typ.Kind in Type_Records then
                  --  Nested record: recurse to expand leaf fields.
                  Build_Ports_Desc (Descs, Idx, El_Sname, Pkind, Order,
                                    Encoding, Typ.Rec.E (I).Typ,
                                    Get_Type (El));
               else
                  Idx := Idx + 1;
                  Descs (Idx) :=
                    (Name => El_Sname,
                     Dir => Pkind,
                     Order => Order,
                     W => Get_Type_Width (Typ.Rec.E (I).Typ));
               end if;
            end loop;
         end;
      else
         Idx := Idx + 1;
         Descs (Idx) := (Name => Port_Sname,
                         Dir => Pkind,
                         Order => Order,
                         W => Get_Type_Width (Typ));
      end if;
   end Build_Ports_Desc;

   procedure Build_Port_Desc (Inports : in out Port_Desc_Array;
                              Outports : in out Port_Desc_Array;
                              Input_Idx : in out Port_Nbr;
                              Output_Idx : in out Port_Nbr;
                              Port_Sname : Sname;
                              Pkind : Port_Kind;
                              Order : Uns32;
                              Encoding : Name_Encoding;
                              Typ : Type_Acc;
                              Inter_Type : Node) is
   begin
      case Pkind is
         when Port_In
           | Port_Inout =>
            Build_Ports_Desc (Inports, Input_Idx, Port_Sname,
                              Pkind, Order, Encoding, Typ, Inter_Type);
         when Port_Out =>
            Build_Ports_Desc (Outports, Output_Idx, Port_Sname,
                              Pkind, Order, Encoding, Typ, Inter_Type);
      end case;
   end Build_Port_Desc;

   procedure Build_Array_View_Ports_Desc (Sub_View : Node;
                                          Typ : Type_Acc;
                                          Reversed : Boolean;
                                          Port_Sname : Sname;
                                          Order : Uns32;
                                          Encoding : Name_Encoding;
                                          Inports : in out Port_Desc_Array;
                                          Outports : in out Port_Desc_Array;
                                          Nbr_Inputs : in out Port_Nbr;
                                          Nbr_Outputs : in out Port_Nbr);

   procedure Build_Record_View_Ports_Desc (View : Node;
                                           Typ : Type_Acc;
                                           Reversed : Boolean;
                                           Port_Sname : Sname;
                                           Order : Uns32;
                                           Encoding : Name_Encoding;
                                           Inports : in out Port_Desc_Array;
                                           Outports : in out Port_Desc_Array;
                                           Nbr_Inputs : in out Port_Nbr;
                                           Nbr_Outputs : in out Port_Nbr)
   is
      View_Type : constant Node := Get_Type_Of_Subtype_Indication
        (Get_Subtype_Indication (View));
      Rec_List : constant Iir_Flist :=
        Get_Elements_Declaration_List (View_Type);
      Def_List : constant Iir_Flist := Get_Elements_Definition_List (View);
      View_El : Node;
      El_Typ : Type_Acc;
      El : Node;
      El_Type : Node;
      Pkind : Port_Kind;
      Sub_Sname : Sname;
   begin
      for I in Flist_First .. Flist_Last (Def_List) loop
         View_El := Get_Nth_Element (Def_List, I);
         El_Typ := Typ.Rec.E (Iir_Index32 (I + 1)).Typ;
         El := Get_Nth_Element (Rec_List, I);
         Sub_Sname := New_Sname_Field
           (Get_Encoded_Name_Id (El, Encoding), Port_Sname);
         El_Type := Get_Type (El);
         case Get_Kind (View_El) is
            when Iir_Kind_Simple_Mode_View_Element =>
               Pkind := Mode_To_Port_Kind (Get_Mode (View_El), Reversed);
               Build_Port_Desc
                 (Inports, Outports, Nbr_Inputs, Nbr_Outputs,
                  Sub_Sname, Pkind, Order, Encoding, El_Typ, El_Type);
            when Iir_Kind_Record_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Build_Record_View_Ports_Desc
                    (Sub_Ind, El_Typ, Reversed xor Sub_Reversed,
                     Sub_Sname, Order, Encoding,
                     Inports, Outports, Nbr_Inputs, Nbr_Outputs);
               end;
            when Iir_Kind_Array_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Build_Array_View_Ports_Desc
                    (Sub_Ind, El_Typ, Reversed xor Sub_Reversed,
                     Sub_Sname, Order, Encoding,
                     Inports, Outports, Nbr_Inputs, Nbr_Outputs);
               end;

            when others => Vhdl.Errors.Error_Kind
               ("build_record_view_ports_desc", View_El);
         end case;
      end loop;
   end Build_Record_View_Ports_Desc;

   procedure Build_Array_View_Ports_Desc (Sub_View : Node;
                                          Typ : Type_Acc;
                                          Reversed : Boolean;
                                          Port_Sname : Sname;
                                          Order : Uns32;
                                          Encoding : Name_Encoding;
                                          Inports : in out Port_Desc_Array;
                                          Outports : in out Port_Desc_Array;
                                          Nbr_Inputs : in out Port_Nbr;
                                          Nbr_Outputs : in out Port_Nbr)
   is
      Bnd : constant Bound_Type := Get_Array_Bound (Typ);
      Last_Dim : constant Boolean := Is_Last_Dimension (Typ);
      El_Typ : constant Type_Acc := Get_Array_Element (Typ);
      Idx : Int32;
      Sub_Sname : Sname;
   begin
      Idx := Bnd.Left;
      for I in 1 .. Bnd.Len loop
         Sub_Sname := New_Sname_Index (Idx, Port_Sname);
         if Last_Dim then
            Build_Record_View_Ports_Desc
              (Sub_View, El_Typ, Reversed, Sub_Sname, Order, Encoding,
               Inports, Outports, Nbr_Inputs, Nbr_Outputs);
         else
            Build_Array_View_Ports_Desc
              (Sub_View, El_Typ, Reversed, Sub_Sname, Order, Encoding,
              Inports, Outports, Nbr_Inputs, Nbr_Outputs);
         end if;
         case Bnd.Dir is
            when Dir_To =>
               Idx := Idx + 1;
            when Dir_Downto =>
               Idx := Idx - 1;
         end case;
      end loop;
   end Build_Array_View_Ports_Desc;

   procedure Build_View_Ports_Desc (Ind : Node;
                                    Typ : Type_Acc;
                                    Port_Sname : Sname;
                                    Order : Uns32;
                                    Encoding : Name_Encoding;
                                    Inports : in out Port_Desc_Array;
                                    Outports : in out Port_Desc_Array;
                                    Nbr_Inputs : in out Port_Nbr;
                                    Nbr_Outputs : in out Port_Nbr)
   is
      View : Node;
      Reversed : Boolean;
   begin
      Extract_Mode_View_Decl (Get_Name (Ind), View, Reversed);

      case Iir_Kinds_Mode_View_Indication (Get_Kind (Ind)) is
         when Iir_Kind_Record_Mode_View_Indication =>
            Build_Record_View_Ports_Desc (View, Typ, Reversed,
              Port_Sname, Order, Encoding, Inports, Outports,
              Nbr_Inputs, Nbr_Outputs);
         when Iir_Kind_Array_Mode_View_Indication =>
            Build_Array_View_Ports_Desc (View, Typ, Reversed,
              Port_Sname, Order, Encoding, Inports, Outports,
              Nbr_Inputs, Nbr_Outputs);
      end case;
   end Build_View_Ports_Desc;

   function Build (Params : Inst_Params) return Inst_Object
   is
      Decl : constant Node := Params.Decl;
      Arch : constant Node := Params.Arch;
      Inter : Node;
      Inter_Typ : Type_Acc;
      Nbr_Inputs : Port_Nbr;
      Nbr_Outputs : Port_Nbr;
      Nbr_Params : Param_Nbr;
      Cur_Module : Module;
      Val : Valtyp;
      Id : Module_Id;
   begin
      --  Copy values for generics.
      Inter := Get_Generic_Chain (Decl);
      Nbr_Params := 0;
      while Inter /= Null_Node loop
         if Get_Kind (Inter) = Iir_Kind_Interface_Constant_Declaration then
            Nbr_Params := Nbr_Params + 1;
         end if;
         Inter := Get_Chain (Inter);
      end loop;

      --  There are already valtyp for ports (created during elab), but they
      --  are signals.  Convert ports valtyp to nets/wires.
      --  Count inputs and outputs.
      Inter := Get_Port_Chain (Decl);
      Nbr_Inputs := 0;
      Nbr_Outputs := 0;
      Current_Pool := Global_Pool'Access;
      while Is_Valid (Inter) loop
         Inter_Typ := Get_Value (Params.Syn_Inst, Inter).Typ;

         if Get_Kind (Inter) = Iir_Kind_Interface_View_Declaration then
            Count_View_Ports (Get_Mode_View_Indication (Inter), Inter_Typ,
                              Val.Val, Nbr_Inputs, Nbr_Outputs);
         else
            Count_Ports (Inter_Typ, Mode_To_Port_Kind (Get_Mode (Inter)),
                         Val.Val, Nbr_Inputs, Nbr_Outputs);
         end if;
         Val.Typ := Inter_Typ;
         Replace_Signal (Params.Syn_Inst, Inter, Val);
         Inter := Get_Chain (Inter);
      end loop;
      Current_Pool := Expr_Pool'Access;

      --  Declare module.
      --  Build it now because it may be referenced for instantiations before
      --  being synthetized.
      if Params.Encoding = Name_Parameters
        and then Nbr_Params > 0
      then
         Id := Id_User_Parameters;
      else
         Id := Id_User_None;
         Nbr_Params := 0;
      end if;
      Cur_Module := New_User_Module (Get_Top_Module (Root_Instance),
                                     Create_Module_Name (Params), Id,
                                     Nbr_Inputs, Nbr_Outputs, Nbr_Params);

      if Id = Id_User_Parameters then
         declare
            Descs : Param_Desc_Array (1 .. Nbr_Params);
            Ptype : Param_Type;
         begin
            Inter := Get_Generic_Chain (Decl);
            Nbr_Params := 0;
            while Inter /= Null_Node loop
               --  Types, subprograms and packages are not parameters.
               if Get_Kind (Inter) = Iir_Kind_Interface_Constant_Declaration
               then
                  --  Bounds or range of the type.
                  Inter_Typ := Get_Value (Params.Syn_Inst, Inter).Typ;
                  Ptype := Type_To_Param_Type
                    (Get_Concrete_Type (Params.Syn_Inst, Get_Type (Inter)),
                     Inter_Typ);
                  Nbr_Params := Nbr_Params + 1;
                  Descs (Nbr_Params) :=
                    (Name => Create_Inter_Name (Inter, Params.Encoding),
                     Typ => Ptype);
               end if;
               Inter := Get_Chain (Inter);
            end loop;
            Set_Params_Desc (Cur_Module, Descs);
         end;
      end if;

      --  Add ports to module.
      declare
         Inports : Port_Desc_Array (1 .. Nbr_Inputs);
         Outports : Port_Desc_Array (1 .. Nbr_Outputs);
         Pkind : Port_Kind;
         Vt : Valtyp;
         Order : Uns32;
         Port_Sname : Sname;
         Inter_Type : Node;
      begin
         Inter := Get_Port_Chain (Decl);
         Nbr_Inputs := 0;
         Nbr_Outputs := 0;
         Order := 0;
         while Is_Valid (Inter) loop
            Vt := Get_Value (Params.Syn_Inst, Inter);
            Port_Sname := Create_Inter_Name (Inter, Params.Encoding);

            if Get_Kind (Inter) = Iir_Kind_Interface_View_Declaration then
               Build_View_Ports_Desc
                 (Get_Mode_View_Indication (Inter), Vt.Typ,
                  Port_Sname, Order, Params.Encoding,
                  Inports, Outports, Nbr_Inputs, Nbr_Outputs);
            else
               Inter_Type := Get_Concrete_Type
                 (Params.Syn_Inst, Get_Type (Inter));
               Pkind := Mode_To_Port_Kind (Get_Mode (Inter));

               Build_Port_Desc
                 (Inports, Outports, Nbr_Inputs, Nbr_Outputs, Port_Sname,
                  Pkind, Order, Params.Encoding, Vt.Typ, Inter_Type);
            end if;
            Inter := Get_Chain (Inter);
            Order := Order + 1;
         end loop;
         pragma Assert (Nbr_Inputs = Inports'Last);
         pragma Assert (Nbr_Outputs = Outports'Last);
         Set_Ports_Desc (Cur_Module, Inports, Outports);
      end;

      Set_Extra (Params.Syn_Inst, Global_Base_Instance, No_Sname);

      return Inst_Object'(Decl => Decl,
                          Arch => Arch,
                          Config => Params.Config,
                          Syn_Inst => Params.Syn_Inst,
                          M => Cur_Module,
                          Encoding => Params.Encoding);
   end Build;

   package Insts_Interning is new Interning
     (Key_Type => Inst_Params,
      Object_Type => Inst_Object,
      Hash => Hash,
      Build => Build,
      Equal => Equal);

   Next_Synth_Instance : Insts_Interning.Index_Type;

   function Last_Inst_Index return Uns32 is
   begin
      return Uns32 (Insts_Interning.Last_Index);
   end Last_Inst_Index;

   function Is_Arch_Black_Box (Inst : Synth_Instance_Acc; Arch : Node)
                              return Boolean
   is
      use Vhdl.Std_Package;
      use Elab.Vhdl_Errors;
      Value : Node;
      Spec : Node;
      Attr_Decl : Node;
      Lib : Node;
      Val : Node;
   begin
      if Arch = Null_Node then
         return True;
      end if;

      Lib := Get_Unit_Library (Arch);
      if Get_Vendor_Library_Flag (Lib) then
         return True;
      end if;

      --  A little bit like Find_Attribute_Value, but recoded to handle
      --  many attributes.
      Value := Get_Attribute_Value_Chain (Arch);
      while Value /= Null_Node loop
         if Get_Designated_Entity (Value) = Arch then
            Spec := Get_Attribute_Specification (Value);
            Attr_Decl := Get_Named_Entity (Get_Attribute_Designator (Spec));
            case Get_Identifier (Attr_Decl) is
               when Std_Names.Name_Syn_Black_Box =>
                  if Get_Type (Attr_Decl) /= Boolean_Type_Definition then
                     Error_Msg_Elab
                       (Inst, Attr_Decl,
                        "type of syn_black_box attribute must be boolean");
                     return True;
                  end if;
                  Val := Get_Expression (Spec);
                  if Get_Expr_Staticness (Val) /= Locally then
                     --  Do we really require the value to be static if the
                     --  architecture has been elaborated ?
                     Error_Msg_Elab
                       (Inst, Spec, "value of syn_black_box must be static");
                     return True;
                  end if;
                  if Vhdl.Evaluation.Eval_Pos (Val) /= 0 then
                     return True;
                  end if;
               when others =>
                  null;
            end case;
         end if;
         Value := Get_Value_Chain (Value);
      end loop;
      return False;
   end Is_Arch_Black_Box;

   function Interning_Get (Param : Inst_Params) return Inst_Object is
   begin
      if Is_Arch_Black_Box (Param.Syn_Inst, Param.Arch) then
         return Insts_Interning.Get ((Decl => Param.Decl,
                                      Arch => Null_Node,
                                      Config => Null_Node,
                                      Syn_Inst => Param.Syn_Inst,
                                      Encoding => Name_Parameters));
      else
         return Insts_Interning.Get (Param);
      end if;
   end Interning_Get;

   function Synth_Function_Conversion (Syn_Inst : Synth_Instance_Acc;
                                       Actual : Node;
                                       Conv : Node) return Valtyp
   is
      Imp : constant Node := Get_Implementation (Conv);
   begin
      if Get_Implicit_Definition (Imp) = Iir_Predefined_None then
         --  This is an abuse, but it works like a user operator.
         return Synth_User_Operator (Syn_Inst, Actual, Null_Node, Conv);
      else
         --  An implicit definition.
         return Synth.Vhdl_Oper.Synth_Monadic_Operation
           (Syn_Inst, Imp, Actual, Conv);
      end if;
   end Synth_Function_Conversion;

   --  Synthesize the actual of an input association.
   --  Handle conversions.
   function Synth_Single_Input_Assoc (Syn_Inst : Synth_Instance_Acc;
                                      Inter_Typ : Type_Acc;
                                      Act_Inst : Synth_Instance_Acc;
                                      Actual : Node;
                                      Assoc : Node) return Valtyp
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Conv : Node;
      Act : Valtyp;
   begin
      if Get_Kind (Assoc) = Iir_Kind_Association_Element_By_Name then
         Conv := Get_Actual_Conversion (Assoc);
      else
         Conv := Null_Node;
      end if;
      if Conv /= Null_Node then
         case Get_Kind (Conv) is
            when Iir_Kind_Function_Call =>
               pragma Assert (Act_Inst = Syn_Inst);
               --  This is an abuse, but it works like a user operator.
               Act := Synth_Function_Conversion (Syn_Inst, Actual, Conv);
            when Iir_Kind_Type_Conversion =>
               Act := Synth_Type_Conversion (Syn_Inst, Conv);
            when others => Vhdl.Errors.Error_Kind ("synth_single_input_assoc",
                                                   Conv);
         end case;
      elsif Actual = Null_Node then
         --  No actual, no default value.
         Act := Create_Value_Net
           (Build_Const_X (Ctxt, Inter_Typ.W), Inter_Typ);
      else
         Act := Synth_Expression_With_Type (Act_Inst, Actual, Inter_Typ);
      end if;

      Act := Synth_Subtype_Conversion (Act_Inst, Act, Inter_Typ, False, Assoc);
      return Act;
   end Synth_Single_Input_Assoc;

   type Value_Offset_Record is record
      Off : Uns32;
      Val : Valtyp;
   end record;

   package Value_Offset_Tables is new Dyn_Tables
     (Table_Component_Type => Value_Offset_Record,
      Table_Index_Type => Natural,
      Table_Low_Bound => 1);

   procedure Sort_Value_Offset (Els : Value_Offset_Tables.Instance)
   is
      function Lt (Op1, Op2 : Natural) return Boolean is
      begin
         return Els.Table (Op1).Off < Els.Table (Op2).Off;
      end Lt;

      procedure Swap (From : Natural; To : Natural)
      is
         T : constant Value_Offset_Record := Els.Table (From);
      begin
         Els.Table (From) := Els.Table (To);
         Els.Table (To) := T;
      end Swap;

      procedure Heap_Sort is new Grt.Algos.Heap_Sort (Lt => Lt, Swap => Swap);
   begin
      Heap_Sort (Value_Offset_Tables.Last (Els));
   end Sort_Value_Offset;

   --  Concatenate all individual nets for an inputs and return the
   --  resulting net.
   function Synth_Individual_Input_Assoc (Syn_Inst : Synth_Instance_Acc;
                                          Inter_Inst : Synth_Instance_Acc;
                                          Inter_Typ : Type_Acc;
                                          Assoc : Node) return Net
   is
      pragma Unreferenced (Inter_Inst);
      use Netlists.Concats;
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Iassoc : Node;
      V : Valtyp;
      Typ : Type_Acc;
      Els : Value_Offset_Tables.Instance;
      Concat : Concat_Type;
      N_Off : Uns32;
      N : Net;
      Offs : Value_Offsets;
   begin
      Value_Offset_Tables.Init (Els, 16);

      Iassoc := Get_Chain (Assoc);
      while Iassoc /= Null_Node
        and then not Get_Whole_Association_Flag (Iassoc)
      loop
         --  For each individual assoc:
         --   1. compute type and offset
         Synth_Individual_Formal
           (Syn_Inst, Inter_Typ, Get_Formal (Iassoc), Typ, Offs);

         if Typ = null then
            --  The formal is in error (eg: a slice whose direction doesn't
            --  match the one of the port).
            Value_Offset_Tables.Free (Els);
            return No_Net;
         end if;

         --   2. synth expression
         V := Synth_Single_Input_Assoc
           (Syn_Inst, Typ, Syn_Inst, Get_Actual (Iassoc), Iassoc);

         --   3. save in a table
         Value_Offset_Tables.Append (Els, (Offs.Net_Off, V));

         Iassoc := Get_Chain (Iassoc);
      end loop;

      --  Then:
      --   1. sort table by offset
      Sort_Value_Offset (Els);

      --   2. concat
      N_Off := 0;
      for I in Value_Offset_Tables.First .. Value_Offset_Tables.Last (Els)
      loop
         pragma Assert (N_Off = Els.Table (I).Off);
         V := Els.Table (I).Val;
         N_Off := N_Off + V.Typ.W;
         Append (Concat, Get_Net (Ctxt, V));
      end loop;

      Build (Ctxt, Concat, Get_Location (Assoc), N);

      Value_Offset_Tables.Free (Els);
      return N;
   end Synth_Individual_Input_Assoc;

   --  Synthesize an input association.  Deals with open/individual/name.
   function Synth_Input_Assoc (Syn_Inst : Synth_Instance_Acc;
                               Assoc : Node;
                               Inter_Inst : Synth_Instance_Acc;
                               Inter : Node;
                               Inter_Typ : Type_Acc) return Net
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Marker : Mark_Type;
      Res : Valtyp;
      Res_Net : Net;
   begin
      Mark_Expr_Pool (Marker);
      case Iir_Kinds_Association_Element_Parameters (Get_Kind (Assoc)) is
         when Iir_Kind_Association_Element_Open =>
            Res := Synth_Single_Input_Assoc
              (Syn_Inst, Inter_Typ, Inter_Inst,
               Get_Default_Value (Inter), Assoc);
         when Iir_Kind_Association_Element_By_Expression
            | Iir_Kind_Association_Element_By_Name =>
            Res := Synth_Single_Input_Assoc
              (Syn_Inst, Inter_Typ, Syn_Inst, Get_Actual (Assoc), Assoc);
         when Iir_Kind_Association_Element_By_Individual =>
            Res_Net := Synth_Individual_Input_Assoc
              (Syn_Inst, Inter_Inst, Inter_Typ, Assoc);
            Release_Expr_Pool (Marker);
            return Res_Net;
      end case;

      if Res = No_Valtyp then
         return No_Net;
      end if;
      Res_Net := Get_Net (Ctxt, Res);
      Release_Expr_Pool (Marker);

      return Res_Net;
   end Synth_Input_Assoc;

   procedure Synth_Individual_Output_Assoc (Outp : Net;
                                            Syn_Inst : Synth_Instance_Acc;
                                            Inter_Typ : Type_Acc;
                                            Assoc : Node;
                                            Add_Port : Boolean)
   is
      Marker : Mark_Type;
      Iassoc : Node;
      V : Valtyp;
      Typ : Type_Acc;
      O : Net;
      Port : Net;
      Offs : Value_Offsets;
   begin
      Mark_Expr_Pool (Marker);

      if Add_Port then
         Port := Builders.Build_Port (Get_Build (Syn_Inst), Outp);
         Set_Location (Port, Assoc);
      else
         Port := Outp;
      end if;

      Iassoc := Get_Chain (Assoc);
      while Iassoc /= Null_Node
        and then not Get_Whole_Association_Flag (Iassoc)
      loop
         --  For each individual assoc:
         --   1. compute type and offset
         Synth_Individual_Formal
           (Syn_Inst, Inter_Typ, Get_Formal (Iassoc), Typ, Offs);

         if Typ = null then
            --  The formal is in error (eg: a slice whose direction doesn't
            --  match the one of the port).
            Release_Expr_Pool (Marker);
            exit;
         end if;

         --   2. Extract the value.
         O := Build_Extract (Get_Build (Syn_Inst), Port, Offs.Net_Off, Typ.W);
         Set_Location (O, Get_Location (Iassoc));
         V := Create_Value_Net (O, Typ);

         --   3. Assign.
         if Get_Kind (Iassoc) /= Iir_Kind_Association_Element_Open then
            Synth_Assignment (Syn_Inst, Get_Actual (Iassoc), V, Iassoc);
         end if;

         Release_Expr_Pool (Marker);

         Iassoc := Get_Chain (Iassoc);
      end loop;
   end Synth_Individual_Output_Assoc;

   --  Associate output according to ASSOC.
   --  If ADD_PORT is true, a port gate is added.
   procedure Synth_Output_Assoc (Outp : Net;
                                 Syn_Inst : Synth_Instance_Acc;
                                 Assoc : Node;
                                 Inter_Inst : Synth_Instance_Acc;
                                 Inter : Node;
                                 Add_Port : Boolean)
   is
      Marker : Mark_Type;
      Formal_Typ : Type_Acc;
      Port : Net;
      O : Valtyp;
   begin
      Formal_Typ := Get_Value (Inter_Inst, Inter).Typ;

      case Get_Kind (Assoc) is
         when Iir_Kind_Association_Element_Open =>
            --  Not connected.
            null;
         when Iir_Kinds_Association_Element_By_Actual =>
            Mark_Expr_Pool (Marker);
            --  Create a port gate (so that is has a name).
            if Add_Port then
               Port := Builders.Build_Port (Get_Build (Syn_Inst), Outp);
               Set_Location (Port, Assoc);
            else
               Port := Outp;
            end if;
            O := Create_Value_Net (Port, Formal_Typ);
            --  Assign the port output to the actual (a net).
            Synth_Assignment (Syn_Inst, Get_Actual (Assoc), O, Assoc);
            Release_Expr_Pool (Marker);
         when others =>
            Synth_Individual_Output_Assoc
              (Outp, Syn_Inst, Formal_Typ, Assoc, Add_Port);
      end case;
   end Synth_Output_Assoc;

   --  Recursively connect input ports for a record type.
   --  Base_Off is the accumulated bit offset from the parent record.
   procedure Inst_Input_Connect_Rec (Syn_Inst : Synth_Instance_Acc;
                                     Inst : Instance;
                                     Port : in out Port_Idx;
                                     Typ : Type_Acc;
                                     N : Net;
                                     Base_Off : Uns32) is
   begin
      for I in Typ.Rec.E'Range loop
         declare
            El_Typ : Type_Acc renames Typ.Rec.E (I).Typ;
            El_Off : constant Uns32 :=
              Base_Off + Typ.Rec.E (I).Offs.Net_Off;
         begin
            if El_Typ.Kind in Type_Records then
               Inst_Input_Connect_Rec
                 (Syn_Inst, Inst, Port, El_Typ, N, El_Off);
            else
               if N /= No_Net then
                  --  Use Build3_Extract to fold extract of concat, in order
                  --  to directly connect to the port (for inout).
                  Connect (Get_Input (Inst, Port),
                           Build3_Extract (Get_Build (Syn_Inst), N,
                                           El_Off,
                                           El_Typ.W,
                                           Get_Location (Inst)));
               end if;
               Port := Port + 1;
            end if;
         end;
      end loop;
   end Inst_Input_Connect_Rec;

   --  Connect a net to an input.  If an input port is a record, the ports
   --  are scathered.
   procedure Inst_Input_Connect (Syn_Inst : Synth_Instance_Acc;
                                 Inst : Instance;
                                 Port : in out Port_Idx;
                                 Inter_Vt : Valtyp;
                                 N : Net;
                                 Is_Flat : Boolean)
   is
      Ainst : Instance;
   begin
      if not Is_Flat and then Inter_Vt.Typ.Kind in Type_Records then
         Inst_Input_Connect_Rec (Syn_Inst, Inst, Port, Inter_Vt.Typ, N, 0);
      else
         if N /= No_Net then
            if Is_Flat then
               --  Get the 'signal' gate.
               Ainst := Get_Net_Parent (Get_Value_Net (Inter_Vt.Val));
               --  And connect the input to it.
               Connect (Get_Input (Ainst, 0), N);
            else
               Connect (Get_Input (Inst, Port), N);
            end if;
         end if;
         Port := Port + 1;
      end if;
   end Inst_Input_Connect;

   --  Connect a net to an ioport (for flat hierarchy)
   procedure Inst_Inout_Connect (Syn_Inst : Synth_Instance_Acc;
                                 Inst : Instance;
                                 Port : in out Port_Idx;
                                 Inter_Vt : Valtyp;
                                 N : in out Net)
   is
      pragma Unreferenced (Syn_Inst, Inst);
      Ainst : Instance;
   begin
      if N /= No_Net then
         --  The input connect
         Ainst := Get_Net_Parent
           (Get_Wire_Gate (Get_Value_Wire (Inter_Vt.Val)));
         Connect (Get_Input (Ainst, 1), N);
         --  The output connect
         N := Get_Output (Ainst, 1);
      end if;
      Port := Port + 1;
   end Inst_Inout_Connect;

   --  Recursively collect output nets from leaf ports of a record type.
   procedure Inst_Output_Collect_Rec (Inst : Instance;
                                      Idx : in out Port_Idx;
                                      Typ : Type_Acc;
                                      Nets : in out Net_Array;
                                      Net_Idx : in out Nat32) is
   begin
      for I in Typ.Rec.E'Range loop
         declare
            El_Typ : Type_Acc renames Typ.Rec.E (I).Typ;
         begin
            if El_Typ.Kind in Type_Records then
               Inst_Output_Collect_Rec (Inst, Idx, El_Typ, Nets, Net_Idx);
            else
               Net_Idx := Net_Idx + 1;
               Nets (Net_Idx) := Get_Output (Inst, Idx);
               Idx := Idx + 1;
            end if;
         end;
      end loop;
   end Inst_Output_Collect_Rec;

   --  Gather all the nets for a module outputs.
   --  When a port is a record, the port is scathered.
   procedure Inst_Output_Connect (Syn_Inst : Synth_Instance_Acc;
                                  Inst : Instance;
                                  Idx : in out Port_Idx;
                                  Inter_Vt : Valtyp;
                                  N : out Net;
                                  Is_Flat : Boolean) is
   begin
      if Is_Flat then
         N := Get_Wire_Gate (Get_Value_Wire (Inter_Vt.Val));
      elsif Inter_Vt.Typ.Kind in Type_Records then
         declare
            Nbr : constant Port_Nbr := Count_Nbr_Ports (Inter_Vt.Typ);
            Nets : Net_Array (1 .. Nat32 (Nbr));
            Net_Idx : Nat32 := 0;
         begin
            Inst_Output_Collect_Rec (Inst, Idx, Inter_Vt.Typ, Nets, Net_Idx);
            N := Build2_Concat
              (Get_Build (Syn_Inst), Nets, Get_Location (Inst));
         end;
      else
         N := Get_Output (Inst, Idx);
         Idx := Idx + 1;
      end if;
   end Inst_Output_Connect;

   procedure Inst_View_Element_Connect (Syn_Inst : Synth_Instance_Acc;
                                        Inst : Instance;
                                        Act_Inst : Synth_Instance_Acc;
                                        Pkind : Port_Kind;
                                        Assoc : Node;
                                        Inter_Vt : Valtyp;
                                        Act_Base : Valtyp;
                                        Act_Typ : Type_Acc;
                                        Act_Off : Value_Offsets;
                                        Is_Flat : Boolean;
                                        Input_Idx : in out Port_Idx;
                                        Output_Idx : in out Port_Idx)
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Marker : Mark_Type;
      N : Net;
   begin
      Mark_Expr_Pool (Marker);

      case Pkind is
         when Port_In
           | Port_Inout =>
            --  Connect the net to the input.
            N := Get_Net (Ctxt, Synth_Read_Memory
              (Act_Inst, Act_Base, Act_Typ, Act_Off.Net_Off,
               No_Dyn_Name, Assoc));
            Inst_Input_Connect
              (Syn_Inst, Inst, Input_Idx, Inter_Vt, N, Is_Flat);

         when Port_Out =>
            Inst_Output_Connect
              (Syn_Inst, Inst, Output_Idx, Inter_Vt, N, Is_Flat);

            Phi_Assign_Net
              (Ctxt, Get_Value_Wire (Act_Base.Val), N, Act_Off.Net_Off);
      end case;
      Release_Expr_Pool (Marker);
   end Inst_View_Element_Connect;

   procedure Inst_Record_View_Connect (Syn_Inst : Synth_Instance_Acc;
                                       Inst : Instance;
                                       Act_Inst : Synth_Instance_Acc;
                                       View_Ind : Node;
                                       Reversed : Boolean;
                                       View_Vt : Valtyp;
                                       Act_Base : Valtyp;
                                       Act_Typ : Type_Acc;
                                       Act_Off : Value_Offsets;
                                       Assoc : Node;
                                       Is_Flat : Boolean;
                                       Input_Idx : in out Port_Idx;
                                       Output_Idx : in out Port_Idx)
   is
      Def_List : constant Iir_Flist := Get_Elements_Definition_List (View_Ind);
      Idx : Iir_Index32;
      View_El : Node;
      El_Vt : Valtyp;
      Pkind : Port_Kind;
      Sub_Act_Base : Valtyp;
      Sub_Act_Typ : Type_Acc;
      Sub_Act_Off : Value_Offsets;
   begin
      for I in Flist_First .. Flist_Last (Def_List) loop
         View_El := Get_Nth_Element (Def_List, I);
         Idx := Iir_Index32 (I + 1);

         --  The formal is a view, get the element.
         pragma Assert (View_Vt.Val.Kind = Value_Record);
         El_Vt := (Typ => View_Vt.Typ.Rec.E (Idx).Typ,
                   Val => View_Vt.Val.Arr.E (Idx));

         --  The actual can be a view or a signal.
         Sub_Act_Typ := Act_Typ.Rec.E (Idx).Typ;
         if Act_Base.Val.Kind = Value_Record then
            --  View to view assoc.
            pragma Assert (Act_Off = No_Value_Offsets);
            Sub_Act_Base := (Typ => Sub_Act_Typ,
                             Val => Act_Base.Val.Arr.E (Idx));
            Sub_Act_Off := No_Value_Offsets;
         else
            --  View to signal assoc.
            Sub_Act_Base := Act_Base;
            Sub_Act_Off := Act_Off + Act_Typ.Rec.E (Idx).Offs;
         end if;
         case Get_Kind (View_El) is
            when Iir_Kind_Simple_Mode_View_Element =>
               Pkind := Mode_To_Port_Kind (Get_Mode (View_El), Reversed);
               Inst_View_Element_Connect
                 (Syn_Inst, Inst, Act_Inst, Pkind, Assoc, El_Vt,
                  Sub_Act_Base, Sub_Act_Typ, Sub_Act_Off, Is_Flat,
                  Input_Idx, Output_Idx);
            when others => Vhdl.Errors.Error_Kind
               ("inst_record_view_connect", View_El);
         end case;
      end loop;
   end Inst_Record_View_Connect;

   procedure Inst_Array_View_Connect (Syn_Inst : Synth_Instance_Acc;
                                      Inst : Instance;
                                      Act_Inst : Synth_Instance_Acc;
                                      View_Ind : Node;
                                      Reversed : Boolean;
                                      View_Vt : Valtyp;
                                      Act_Base : Valtyp;
                                      Act_Typ : Type_Acc;
                                      Act_Off : Value_Offsets;
                                      Assoc : Node;
                                      Is_Flat : Boolean;
                                      Input_Idx : in out Port_Idx;
                                      Output_Idx : in out Port_Idx)
   is
      pragma Unreferenced (Act_Typ);
      Bnd : constant Bound_Type := Get_Array_Bound (View_Vt.Typ);
      El_Vt : Valtyp;
      Sub_Act_Base : Valtyp;
      Sub_Act_Typ : Type_Acc;
      Sub_Act_Off : Value_Offsets;
   begin
      pragma Assert (View_Vt.Val.Kind = Value_Array);
      El_Vt.Typ := Get_Array_Element (View_Vt.Typ);

      Sub_Act_Typ := Get_Array_Element (Act_Base.Typ);
      Sub_Act_Off := (Act_Base.Typ.W, Act_Base.Typ.Sz);

      --  TODO: multi-dim
      pragma Assert (Is_Last_Dimension (View_Vt.Typ));

      for I in 1 .. Iir_Index32 (Bnd.Len) loop
         --  Formal
         El_Vt.Val := View_Vt.Val.Arr.E (I);

         --  For view to signal assoc: next element.
         --  Views (as Value_Array) are ordered from left to right, while
         --  nets are ordered from right to left.
         Sub_Act_Off := (Sub_Act_Off.Net_Off - Sub_Act_Typ.W,
                         Sub_Act_Off.Mem_Off - Sub_Act_Typ.Sz);

         --  The actual can be a view or a signal.
         if Act_Base.Val.Kind = Value_Array then
            --  View to view assoc.
            pragma Assert (Act_Off = No_Value_Offsets);
            Sub_Act_Base := (Typ => Sub_Act_Typ,
                             Val => Act_Base.Val.Arr.E (I));
         else
            --  View to signal assoc.
            Sub_Act_Base := (Typ => Sub_Act_Typ, Val => Act_Base.Val);
         end if;

         Inst_Record_View_Connect
           (Syn_Inst, Inst, Act_Inst, View_Ind, Reversed, El_Vt,
           Sub_Act_Base, Sub_Act_Typ, Sub_Act_Off, Assoc, Is_Flat,
           Input_Idx, Output_Idx);
      end loop;
   end Inst_Array_View_Connect;

   procedure Inst_View_Connect (Syn_Inst : Synth_Instance_Acc;
                                Inst : Instance;
                                Ent_Inst : Synth_Instance_Acc;
                                Assoc : Node;
                                Inter : Node;
                                Inter_Vt : Valtyp;
                                Is_Flat : Boolean;
                                Input_Idx : in out Port_Idx;
                                Output_Idx : in out Port_Idx)
   is
      use Synth.Errors;
      Ind : constant Node := Get_Mode_View_Indication (Inter);
      Marker : Mark_Type;
      View : Node;
      Reversed : Boolean;
      Act_Base : Valtyp;
      Act_Typ : Type_Acc;
      Act_Off : Value_Offsets;
   begin
      if Get_Kind (Assoc) /= Iir_Kind_Association_Element_By_Name then
         Error_Msg_Synth (Syn_Inst, Assoc,
           "individual association not handled for views");
         return;
      end if;

      Mark_Expr_Pool (Marker);

      Extract_Mode_View_Decl (Get_Name (Ind), View, Reversed);
      Synth_Object_Name (Syn_Inst, Get_Actual (Assoc),
                         Act_Base, Act_Typ, Act_Off);

      case Iir_Kinds_Mode_View_Indication (Get_Kind (Ind)) is
         when Iir_Kind_Record_Mode_View_Indication =>
            Inst_Record_View_Connect
              (Syn_Inst, Inst, Ent_Inst, View, Reversed, Inter_Vt,
               Act_Base, Act_Typ, Act_Off, Assoc, Is_Flat,
               Input_Idx, Output_Idx);
         when Iir_Kind_Array_Mode_View_Indication =>
            Inst_Array_View_Connect
              (Syn_Inst, Inst, Ent_Inst, View, Reversed, Inter_Vt,
               Act_Base, Act_Typ, Act_Off, Assoc, Is_Flat,
               Input_Idx, Output_Idx);
      end case;
      Release_Expr_Pool (Marker);
   end Inst_View_Connect;

   --  Subprogram used for instantiation (direct or by component).
   --  PORTS_ASSOC belong to SYN_INST.
   --  IS_FLAT is true when hierarchy is not kept.
   procedure Synth_Instantiate_Module_Ports (Syn_Inst : Synth_Instance_Acc;
                                             Inst : Instance;
                                             Ent_Inst : Synth_Instance_Acc;
                                             Ent : Node;
                                             Ports_Assoc : Node;
                                             Is_Flat : Boolean)
   is
      --  Instantiate the module
      --  Elaborate ports + map aspect for the inputs (component then entity)
      --  Elaborate ports + map aspect for the outputs (entity then component)
      Marker : Mark_Type;

      Assoc : Node;
      Assoc_Inter : Node;
      Inter : Node;
      Inter_Vt : Valtyp;
      Inter_Typ : Type_Acc;
      Nbr_Inputs : Port_Nbr;
      Nbr_Outputs : Port_Nbr;
      N : Net;
      Pkind : Port_Kind;
   begin
      Mark_Expr_Pool (Marker);

      Assoc := Ports_Assoc;
      Assoc_Inter := Get_Port_Chain (Ent);
      Nbr_Inputs := 0;
      Nbr_Outputs := 0;
      while Is_Valid (Assoc) loop
         if Get_Whole_Association_Flag (Assoc) then
            Inter := Get_Association_Interface (Assoc, Assoc_Inter);

            --  Get the type of the interface as it has been built by
            --  elaboration.
            Inter_Vt := Get_Value (Ent_Inst, Inter);
            Inter_Typ := Inter_Vt.Typ;

            if Get_Kind (Inter) = Iir_Kind_Interface_View_Declaration then
               Inst_View_Connect
                 (Syn_Inst, Inst, Ent_Inst, Assoc, Inter, Inter_Vt, Is_Flat,
                  Nbr_Inputs, Nbr_Outputs);
            else
               Pkind := Mode_To_Port_Kind (Get_Mode (Inter));
               case Pkind is
                  when Port_In =>
                     --  Connect the net to the input.
                     N := Synth_Input_Assoc
                       (Syn_Inst, Assoc, Ent_Inst, Inter, Inter_Typ);
                     Inst_Input_Connect
                       (Syn_Inst, Inst, Nbr_Inputs, Inter_Vt, N, Is_Flat);

                  when Port_Inout =>
                     --  Connect the net to the input.
                     N := Synth_Input_Assoc
                       (Syn_Inst, Assoc, Ent_Inst, Inter, Inter_Typ);
                     if Is_Flat then
                        Inst_Inout_Connect
                          (Syn_Inst, Inst, Nbr_Inputs, Inter_Vt, N);
                        Synth_Output_Assoc
                          (N, Syn_Inst, Assoc, Ent_Inst, Inter, False);
                     else
                        Inst_Input_Connect
                          (Syn_Inst, Inst, Nbr_Inputs, Inter_Vt, N, False);
                     end if;

                  when Port_Out =>
                     Inst_Output_Connect
                       (Syn_Inst, Inst, Nbr_Outputs, Inter_Vt, N, Is_Flat);

                     Synth_Output_Assoc
                       (N, Syn_Inst, Assoc, Ent_Inst, Inter, True);
               end case;
            end if;
            pragma Assert (Areapools.Is_At_Mark (Expr_Pool, Marker));
         end if;
         Next_Association_Interface (Assoc, Assoc_Inter);
      end loop;
   end Synth_Instantiate_Module_Ports;

   procedure Synth_Instantiate_Module_Generics (Inst : Instance;
                                                Inst_Obj : Inst_Object) is
   begin
      if Inst_Obj.Encoding = Name_Parameters then
         --  Copy values of the generics to module parameters.
         declare
            Inter : Node;
            Vt : Valtyp;
            Pv : Pval;
            Idx : Param_Idx;
         begin
            Idx := 0;
            Inter := Get_Generic_Chain (Inst_Obj.Decl);
            while Inter /= Null_Node loop
               if Get_Kind (Inter) = Iir_Kind_Interface_Constant_Declaration
               then
                  Vt := Get_Value (Inst_Obj.Syn_Inst, Inter);
                  if Vt /= No_Valtyp then
                     --  Avoid errors
                     Pv := Memtyp_To_Pval (Get_Memtyp (Vt));
                     Set_Param_Pval (Inst, Idx, Pv);
                  end if;
                  Idx := Idx + 1;
               end if;
               Inter := Get_Chain (Inter);
            end loop;
         end;
      end if;
   end Synth_Instantiate_Module_Generics;

   procedure Synth_Direct_Instantiation_Statement
     (Syn_Inst : Synth_Instance_Acc;
      Stmt : Node;
      Sub_Inst : Synth_Instance_Acc;
      Ent : Node;
      Arch : Node;
      Config : Node)
   is
      Generic_Chain : constant Node := Get_Generic_Chain (Ent);
      --  Set when ENT was expanded for STMT.  In that case, its interfaces are
      --  already associated.
      Is_Expanded : constant Boolean :=
        Get_Kind (Ent) = Iir_Kind_Entity_Declaration
        and then Is_Expanded_Unit (Ent);
      Inst_Obj : Inst_Object;
      Inst : Instance;
      Enc : Name_Encoding;
   begin
      if Arch /= Null_Node then
         --  For whiteboxes: append parameters or/and hash.
         Enc := Name_Hash;
      else
         --  For blackboxes: define the parameters.
         Enc := Name_Parameters;
      end if;

      --  Interning needs access to the actual types of interface types.
      if not Is_Expanded then
         Set_Interface_Associated
           (Generic_Chain, Get_Generic_Map_Aspect_Chain (Stmt));
      end if;

      --  Search if corresponding module has already been used.
      --  If not create a new module
      --   * create a name from the generics and the library
      --   * create inputs/outputs
      --   * add it to the list of module to be synthesized.
      Inst_Obj := Interning_Get ((Decl => Ent,
                                  Arch => Arch,
                                  Config => Config,
                                  Syn_Inst => Sub_Inst,
                                  Encoding => Enc));

      pragma Assert (Is_Expr_Pool_Empty);

      if not Is_Expanded then
         Clear_Interface_Associated (Generic_Chain);
      end if;

      --  Do the instantiation.
      Inst := New_Instance
        (Get_Instance_Module (Syn_Inst), Inst_Obj.M,
         New_Sname_User (Get_Identifier (Stmt), Get_Sname (Syn_Inst)));
      Set_Location (Inst, Stmt);
      Set_Extra (Sub_Inst, Syn_Inst, No_Sname);
      Set_Gate (Sub_Inst, Inst);

      pragma Assert (Is_Expr_Pool_Empty);

      Push_Phi;

      Synth_Instantiate_Module_Ports
        (Syn_Inst, Inst, Inst_Obj.Syn_Inst, Inst_Obj.Decl,
         Get_Port_Map_Aspect_Chain (Stmt), False);
      pragma Assert (Is_Expr_Pool_Empty);

      Synth_Instantiate_Module_Generics (Inst, Inst_Obj);
      pragma Assert (Is_Expr_Pool_Empty);

      Pop_And_Merge_Phi (Get_Build (Syn_Inst), Get_Location (Stmt));

      pragma Assert (Is_Expr_Pool_Empty);
   end Synth_Direct_Instantiation_Statement;

   --  Create a net for the default value of an interface.
   function Create_Init_Wire (Syn_Inst : Synth_Instance_Acc;
                              Inter : Node) return Net
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Marker : Mark_Type;
      Inter_Typ : Type_Acc;
      Default : Node;
      Init      : Valtyp;
      Init_Net  : Net;
   begin
      if Get_Kind (Inter) /= Iir_Kind_Interface_View_Declaration then
         Default := Get_Default_Value (Inter);
         if Default /= Null_Node then
            Mark_Expr_Pool (Marker);
            Inter_Typ := Get_Subtype_Object (Syn_Inst, Get_Type (Inter));
            Init := Synth_Expression_With_Type (Syn_Inst, Default, Inter_Typ);
            Init := Synth_Subtype_Conversion
              (Syn_Inst, Init, Inter_Typ, False, Inter);
            Init_Net := Get_Net (Ctxt, Init);
            Release_Expr_Pool (Marker);
            return Init_Net;
         end if;
      end if;
      return No_Net;
   end Create_Init_Wire;

   procedure Replace_Single_Signal (Syn_Inst : Synth_Instance_Acc;
                                    Inter: Node;
                                    Pkind : Port_Kind;
                                    Typ : Type_Acc;
                                    Port_Sname : Sname;
                                    Val : out Value_Acc)
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      W : constant Width := Get_Type_Width (Typ);
      Sinst : Instance;
      N : Net;
      Wid : Wire_Id;
   begin
      case Pkind is
         when Port_In
           | Port_Out =>
            N := Build_Signal (Ctxt, New_Internal_Name (Ctxt, Port_Sname), W);
            Set_Location (N, Inter);
         when Port_Inout =>
            Sinst := Build_Ioport (Ctxt, W);
            Set_Location (Sinst, Inter);

            --  Default value.
            N := Create_Init_Wire (Syn_Inst, Inter);
            if N /= No_Net then
               Connect (Get_Input (Sinst, 2), N);
            end if;

            N := Get_Output (Sinst, 0);
      end case;

      case Pkind is
         when Port_In =>
            --  TODO: default value (isignal).
            Val := Create_Value_Net (N, Current_Pool);
         when Port_Out
           | Port_Inout =>
            Wid := Alloc_Wire (Wire_Output, (Inter, Typ));
            Set_Wire_Gate (Wid, N);
            Val := Create_Value_Wire (Wid, Current_Pool);
      end case;
   end Replace_Single_Signal;

   procedure Replace_Array_View_Signals (Syn_Inst : Synth_Instance_Acc;
                                         Vname : Node;
                                         Inter : Node;
                                         Typ : Type_Acc;
                                         Reversed : Boolean;
                                         Port_Sname : Sname;
                                         Val : out Value_Acc);

   procedure Replace_Record_View_Signals (Syn_Inst : Synth_Instance_Acc;
                                          View : Node;
                                          Inter : Node;
                                          Typ : Type_Acc;
                                          Reversed : Boolean;
                                          Port_Sname : Sname;
                                          Val : out Value_Acc)
   is
      View_Type : constant Node := Get_Type_Of_Subtype_Indication
        (Get_Subtype_Indication (View));
      Rec_List : constant Iir_Flist :=
        Get_Elements_Declaration_List (View_Type);
      Def_List : constant Iir_Flist := Get_Elements_Definition_List (View);
      View_El : Node;
      El_Typ : Type_Acc;
      El : Node;
      Pkind : Port_Kind;
      Sub_Sname : Sname;
      Idx : Iir_Index32;
   begin
      Val := Create_Value_Record (Typ, Current_Pool);

      Idx := 1;
      for I in Flist_First .. Flist_Last (Def_List) loop
         View_El := Get_Nth_Element (Def_List, I);
         El_Typ := Typ.Rec.E (Iir_Index32 (I + 1)).Typ;
         El := Get_Nth_Element (Rec_List, I);
         Sub_Sname := New_Sname_Field (Get_Identifier (El), Port_Sname);
         case Get_Kind (View_El) is
            when Iir_Kind_Simple_Mode_View_Element =>
               Pkind := Mode_To_Port_Kind (Get_Mode (View_El), Reversed);
               Replace_Single_Signal
                 (Syn_Inst, Inter, Pkind, El_Typ, Sub_Sname, Val.Arr.E (Idx));
            when Iir_Kind_Record_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Replace_Record_View_Signals
                    (Syn_Inst, Sub_Ind, Inter, El_Typ,
                     Reversed xor Sub_Reversed, Sub_Sname, Val.Arr.E (Idx));
               end;
            when Iir_Kind_Array_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Replace_Array_View_Signals
                    (Syn_Inst, Sub_Ind, Inter, El_Typ,
                     Reversed xor Sub_Reversed, Sub_Sname, Val.Arr.E (Idx));
               end;

            when others => Vhdl.Errors.Error_Kind
               ("replace_record_view_signals", View_El);
         end case;
         Idx := Idx + 1;
      end loop;
   end Replace_Record_View_Signals;

   procedure Replace_Array_View_Signals (Syn_Inst : Synth_Instance_Acc;
                                         Vname : Node;
                                         Inter : Node;
                                         Typ : Type_Acc;
                                         Reversed : Boolean;
                                         Port_Sname : Sname;
                                         Val : out Value_Acc)
   is
      Bnd : constant Bound_Type := Get_Array_Bound (Typ);
      Last_Dim : constant Boolean := Is_Last_Dimension (Typ);
      El_Typ : constant Type_Acc := Get_Array_Element (Typ);
      Sub_View : Node;
      Sub_Reversed : Boolean;
      Idx : Int32;
      Sub_Sname : Sname;
      El_Val : Value_Acc;
   begin
      Extract_Mode_View_Decl (Vname, Sub_View, Sub_Reversed);
      Sub_Reversed := Sub_Reversed xor Reversed;

      Val := Create_Value_Array (Typ, Current_Pool);

      Idx := Bnd.Left;
      for I in 1 .. Bnd.Len loop
         Sub_Sname := New_Sname_Index (Idx, Port_Sname);
         if Last_Dim then
            Replace_Record_View_Signals
              (Syn_Inst, Sub_View, Inter, El_Typ, Reversed, Sub_Sname, El_Val);
            Val.Arr.E (Iir_Index32 (I)) := El_Val;
         else
            raise Internal_Error; --  TODO
         end if;
         case Bnd.Dir is
            when Dir_To =>
               Idx := Idx + 1;
            when Dir_Downto =>
               Idx := Idx - 1;
         end case;
      end loop;
   end Replace_Array_View_Signals;

   procedure Replace_View_Signals (Syn_Inst : Synth_Instance_Acc;
                                   Ind : Node;
                                   Inter : Node;
                                   Typ : Type_Acc;
                                   Port_Sname : Sname;
                                   Val : out Value_Acc)
   is
      View : Node;
      Reversed : Boolean;
   begin

      case Iir_Kinds_Mode_View_Indication (Get_Kind (Ind)) is
         when Iir_Kind_Record_Mode_View_Indication =>
            Extract_Mode_View_Decl (Get_Name (Ind), View, Reversed);
            Replace_Record_View_Signals
              (Syn_Inst, View, Inter, Typ, Reversed, Port_Sname, Val);
         when Iir_Kind_Array_Mode_View_Indication =>
            Replace_Array_View_Signals
              (Syn_Inst, Get_Name (Ind), Inter, Typ,
               Reversed, Port_Sname, Val);
      end case;
   end Replace_View_Signals;

   --  When hierarchy is not kept.
   procedure Synth_Flat_Instantiation_Statement
     (Syn_Inst : Synth_Instance_Acc;
      Stmt : Node;
      Assocs : Node;
      Sub_Inst : Synth_Instance_Acc;
      Entity : Node;
      Arch : Node)
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Inter : Node;
      Inter_Typ : Type_Acc;
      Val : Value_Acc;
      Name : Sname;
   begin
      pragma Assert (Is_Expr_Pool_Empty);

      Name := New_Sname_User (Get_Identifier (Stmt), Get_Sname (Syn_Inst));
      Set_Extra (Sub_Inst, Syn_Inst, Name);

      --  There are already valtyp for ports (created during elab), but they
      --  are signals.  Convert ports valtyp to nets/wires.
      Inter := Get_Port_Chain (Entity);
      Current_Pool := Process_Pool'Access;
      while Is_Valid (Inter) loop
         Inter_Typ := Get_Value (Sub_Inst, Inter).Typ;
         Name := New_Sname_User
           (Get_Identifier (Inter), Get_Sname (Sub_Inst));

         if Get_Kind (Inter) = Iir_Kind_Interface_View_Declaration then
            Replace_View_Signals
              (Syn_Inst, Get_Mode_View_Indication (Inter), Inter,
               Inter_Typ, Name, Val);
         else
            Replace_Single_Signal
              (Syn_Inst, Inter, Mode_To_Port_Kind (Get_Mode (Inter)),
              Inter_Typ, Name, Val);
         end if;
         Replace_Signal (Sub_Inst, Inter, (Inter_Typ, Val));
         Inter := Get_Chain (Inter);
      end loop;
      Current_Pool := Expr_Pool'Access;

      --  Connections.
      Push_Phi;

      Synth_Instantiate_Module_Ports
        (Syn_Inst, No_Instance, Sub_Inst, Entity,
         Get_Port_Map_Aspect_Chain (Assocs), True);

      Pop_And_Merge_Phi (Ctxt, Get_Location (Stmt));

      Synth_Instance_Design (Sub_Inst, Entity, Arch);
   end Synth_Flat_Instantiation_Statement;

   procedure Synth_Design_Instantiation_Statement
     (Syn_Inst : Synth_Instance_Acc; Stmt : Node)
   is
      Sub_Inst : constant Synth_Instance_Acc :=
        Get_Sub_Instance (Syn_Inst, Stmt);
      Arch : constant Node := Get_Source_Scope (Sub_Inst);
      Ent : constant Node := Get_Entity (Arch);
      Config : constant Node := Get_Instance_Config (Sub_Inst);
   begin
      if Flag_Keep_Hierarchy then
         Synth_Direct_Instantiation_Statement
           (Syn_Inst, Stmt, Sub_Inst, Ent, Arch, Config);
      else
         --  TODO: Dependencies, Set files root dir
         pragma Assert (Is_Expr_Pool_Empty);

         Synth_Flat_Instantiation_Statement
           (Syn_Inst, Stmt, Stmt, Sub_Inst, Ent, Arch);
      end if;
   end Synth_Design_Instantiation_Statement;

   --  Apply attributes from COMPONENT to GATE.
   procedure Apply_Component_Attributes (Syn_Inst : Synth_Instance_Acc;
                                         Component : Node;
                                         Gate : Instance)
   is
      Attr_Val : Node;
      Attr_Decl : Node;
      Attr_Spec : Node;
      Val : Valtyp;
   begin
      Attr_Val := Get_Attribute_Value_Chain (Get_Parent (Component));
      while Attr_Val /= Null_Node loop
         if Get_Designated_Entity (Attr_Val) = Component then
            Attr_Spec := Get_Attribute_Specification (Attr_Val);
            Attr_Decl := Get_Named_Entity
              (Get_Attribute_Designator (Attr_Spec));
            Val := Get_Value (Syn_Inst, Attr_Val);
            Synth_Attribute_Inst (Gate, Attr_Decl, Val);
         end if;

         Attr_Val := Get_Value_Chain (Attr_Val);
      end loop;
   end Apply_Component_Attributes;

   procedure Synth_Blackbox_Instantiation_Statement
     (Syn_Inst : Synth_Instance_Acc; Stmt : Node)
   is
      Sub_Inst : constant Synth_Instance_Acc :=
        Get_Sub_Instance (Syn_Inst, Stmt);
      Comp : constant Node :=
        Get_Named_Entity (Get_Instantiated_Unit (Stmt));
   begin
      Synth_Direct_Instantiation_Statement
        (Syn_Inst, Stmt, Sub_Inst, Comp, Null_Node, Null_Node);

      Apply_Component_Attributes (Syn_Inst, Comp, Get_Gate (Sub_Inst));
   end Synth_Blackbox_Instantiation_Statement;

   procedure Create_Component_Wire (Ctxt : Context_Acc;
                                    Inter : Node;
                                    Val : Valtyp;
                                    Pfx_Name : Sname;
                                    Loc : Source.Syn_Src)
   is
      Value : Net;
      W : Width;
   begin
      case Val.Val.Kind is
         when Value_Wire =>
            --  Create a gate for the output, so that it could be read.
            Set_Value_Wire
              (Val.Val, Alloc_Wire (Wire_Output, (Inter, Bit_Type)));
            W := Get_Type_Width (Val.Typ);
            Value := Build_Signal
              (Ctxt, New_Internal_Name (Ctxt, Pfx_Name), W);
            Set_Location (Value, Loc);
            Set_Wire_Gate (Get_Value_Wire (Val.Val), Value);
         when others => raise Internal_Error;
      end case;
   end Create_Component_Wire;

   procedure Synth_Component_Instantiation_Statement
     (Syn_Inst : Synth_Instance_Acc; Stmt : Node)
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Comp_Inst : constant Synth_Instance_Acc :=
        Get_Sub_Instance (Syn_Inst, Stmt);
      Config : constant Node := Get_Instance_Config (Comp_Inst);
      Component : constant Node :=
        Get_Named_Entity (Get_Instantiated_Unit (Stmt));
      Bind : constant Node := Get_Binding_Indication (Config);

      Marker : Mark_Type;
      Ent : Node;
      Arch : Node;
      Sub_Config : Node;
      Sub_Inst : Synth_Instance_Acc;
      Inst_Obj : Inst_Object;
      Inst : Instance;
      Inst_Name : Sname;

      M : Module;
   begin
      Mark_Expr_Pool (Marker);
      pragma Assert (Is_Expr_Pool_Empty);

      Inst_Name := New_Sname_User (Get_Identifier (Stmt),
                                   Get_Sname (Syn_Inst));

      Set_Extra (Comp_Inst, Syn_Inst, Inst_Name);

      --  Create objects for the inputs and the outputs of the component,
      --  assign inputs (that's nets) and create wires for outputs.
      declare
         Assoc : Node;
         Assoc_Inter : Node;
         Inter : Node;
         Inter_Typ : Type_Acc;
         Val : Valtyp;
         N : Net;
      begin
         Assoc := Get_Port_Map_Aspect_Chain (Stmt);
         Assoc_Inter := Get_Port_Chain (Component);
         while Is_Valid (Assoc) loop
            if Get_Whole_Association_Flag (Assoc) then
               Inter := Get_Association_Interface (Assoc, Assoc_Inter);
               Val := Get_Value (Comp_Inst, Inter);
               Inter_Typ := Val.Typ;

               case Mode_To_Port_Kind (Get_Mode (Inter)) is
                  when Port_In
                    | Port_Inout =>
                     N := Synth_Input_Assoc
                       (Syn_Inst, Assoc, Comp_Inst, Inter, Inter_Typ);
                     Val := Create_Value_Net (N, Inter_Typ, Instance_Pool);
                  when Port_Out =>
                     Val := Create_Value_Wire
                       (No_Wire_Id, Inter_Typ, Instance_Pool);
                     Create_Component_Wire
                       (Get_Build (Syn_Inst), Assoc_Inter, Val, Inst_Name,
                        Assoc);
               end case;
               Replace_Signal (Comp_Inst, Assoc_Inter, Val);
            end if;
            Next_Association_Interface (Assoc, Assoc_Inter);
         end loop;
      end;

      Sub_Inst := Get_Component_Instance (Comp_Inst);
      Arch := Get_Source_Scope (Sub_Inst);
      Sub_Config := Get_Instance_Config (Sub_Inst);

      if Flag_Keep_Hierarchy then
         Push_Phi;

         if Get_Kind (Arch) = Iir_Kind_Foreign_Module then
            M := Synth_Foreign_Module
              (Global_Base_Instance, Get_Instance_Foreign (Sub_Inst),
               Sub_Inst, Arch);

            Inst := New_Instance
              (Get_Instance_Module (Syn_Inst), M, Inst_Name);
            Set_Location (Inst, Stmt);
            Set_Extra (Comp_Inst, Syn_Inst, No_Sname);
            Set_Gate (Comp_Inst, Inst);

            Synth_Instantiate_Module_Ports
              (Comp_Inst, Inst, Sub_Inst, Arch,
               Get_Port_Map_Aspect_Chain (Bind), False);
         else
            Ent := Get_Entity (Arch);

            --  Elaborate generic + map aspect for the entity instance.
            Set_Extra (Sub_Inst, Comp_Inst,
                       New_Sname_User (Get_Identifier (Ent), No_Sname));

            --  Search if corresponding module has already been used.
            --  If not create a new module
            --   * create a name from the generics and the library
            --   * create inputs/outputs
            --   * add it to the list of module to be synthesized.
            Inst_Obj := Interning_Get ((Decl => Ent,
                                        Arch => Arch,
                                        Config => Sub_Config,
                                        Syn_Inst => Sub_Inst,
                                        Encoding => Name_Hash));

            --  TODO: free sub_inst.

            Inst := New_Instance (Get_Instance_Module (Syn_Inst),
                                  Inst_Obj.M, Inst_Name);
            Set_Location (Inst, Stmt);
            Set_Extra (Comp_Inst, Syn_Inst, No_Sname);
            Set_Gate (Comp_Inst, Inst);

            Synth_Instantiate_Module_Ports
              (Comp_Inst, Inst, Inst_Obj.Syn_Inst, Inst_Obj.Decl,
               Get_Port_Map_Aspect_Chain (Bind), False);
            Synth_Instantiate_Module_Generics (Inst, Inst_Obj);
         end if;

         Apply_Component_Attributes (Syn_Inst, Component, Inst);

         pragma Unreferenced (M);

      else
         Synth_Flat_Instantiation_Statement
           (Comp_Inst, Component, Bind,
            Get_Component_Instance (Comp_Inst), Get_Entity (Arch), Arch);

         Push_Phi;
      end if;

      --  Connect out from component to instance.
      --  Instantiate the module
      --  Elaborate ports + map aspect for the inputs
      --    (component then entity)
      --  Elaborate ports + map aspect for the outputs
      --    (entity then component)
      declare
         Assoc : Node;
         Assoc_Inter : Node;
         Inter : Node;
         Port : Net;
         O : Valtyp;
         Nbr_Outputs : Port_Nbr;
      begin
         Assoc := Get_Port_Map_Aspect_Chain (Stmt);
         Assoc_Inter := Get_Port_Chain (Component);
         Nbr_Outputs := 0;
         while Is_Valid (Assoc) loop
            if Get_Whole_Association_Flag (Assoc) then
               Inter := Get_Association_Interface (Assoc, Assoc_Inter);

               if Mode_To_Port_Kind (Get_Mode (Inter)) = Port_Out then
                  O := Get_Value (Comp_Inst, Inter);
                  Port := Get_Net (Ctxt, O);
                  Synth_Output_Assoc
                    (Port, Syn_Inst, Assoc, Comp_Inst, Inter, True);
                  Nbr_Outputs := Nbr_Outputs + 1;
               end if;
            end if;
            Next_Association_Interface (Assoc, Assoc_Inter);
         end loop;
      end;

      Pop_And_Merge_Phi (Ctxt, Get_Location (Stmt));

      Finalize_Declarations (Comp_Inst, Get_Port_Chain (Component));

      Release_Expr_Pool (Marker);
   end Synth_Component_Instantiation_Statement;

   procedure Synth_Dependencies (Parent_Inst : Synth_Instance_Acc;
                                 Unit : Node;
                                 Pkgs : in out Instance_Tables.Instance);

   procedure Synth_Dependency (Parent_Inst : Synth_Instance_Acc;
                               Dep : Node;
                               Pkgs : in out Instance_Tables.Instance)
   is
      Unit : constant Node := Get_Library_Unit (Dep);
      Inst : Synth_Instance_Acc;
   begin
      case Iir_Kinds_Library_Unit (Get_Kind (Unit)) is
         when Iir_Kind_Entity_Declaration =>
            null;
         when Iir_Kind_Configuration_Declaration =>
            null;
         when Iir_Kind_Context_Declaration =>
            null;
         when Iir_Kind_Package_Declaration =>
            if Is_Uninstantiated_Package (Unit) then
               return;
            end if;

            Inst := Get_Package_Object (Parent_Inst, Unit);
            if Get_Package_Used_Flag (Inst) then
               --  Already handled.
               return;
            else
               Set_Package_Used_Flag (Inst, True);
            end if;

            declare
               Bod : constant Node := Get_Package_Body (Unit);
               Bod_Unit : Node;
            begin
               Instance_Tables.Append (Pkgs, Inst);

               Synth_Dependencies (Parent_Inst, Dep, Pkgs);

               if not Get_Package_Elab_Flag (Inst) then
                  Synth_Concurrent_Package_Declaration
                    (Parent_Inst, Unit, True);
               end if;

               --  Do not try to elaborate math_real body: there are
               --  functions with loop.  Currently, it tries to create
               --  signals, which is not possible during package
               --  elaboration.
               if Bod /= Null_Node
                 and then Unit /= Vhdl.Ieee.Math_Real.Math_Real_Pkg
               then
                  Bod_Unit := Get_Design_Unit (Bod);
                  Synth_Dependencies (Parent_Inst, Bod_Unit, Pkgs);
                  if not Get_Package_Elab_Flag (Inst) then
                     Synth_Concurrent_Package_Body
                       (Parent_Inst, Unit, Bod, True);
                  end if;
               end if;

               Set_Package_Elab_Flag (Inst);
            end;
         when Iir_Kind_Package_Instantiation_Declaration =>
            Inst := Get_Package_Object (Parent_Inst, Unit);
            if Get_Package_Used_Flag (Inst) then
               --  Already handled.
               return;
            else
               Set_Package_Used_Flag (Inst, True);
            end if;

            Instance_Tables.Append (Pkgs, Inst);

            Synth_Dependencies (Parent_Inst, Dep, Pkgs);

            if not Get_Package_Elab_Flag (Inst) then
               Synth_Concurrent_Package_Instantiation
                 (Parent_Inst, Unit, True);
            end if;

            Set_Package_Elab_Flag (Inst);
         when Iir_Kind_Package_Body =>
            null;
         when Iir_Kind_Architecture_Body =>
            null;
         when Iir_Kinds_Verification_Unit =>
            null;
         when Iir_Kind_Foreign_Module => raise Internal_Error;
      end case;
   end Synth_Dependency;

   procedure Synth_Dependencies (Parent_Inst : Synth_Instance_Acc;
                                 Unit : Node;
                                 Pkgs : in out Instance_Tables.Instance)
   is
      Dep_List : constant Node_List := Get_Dependence_List (Unit);
      Dep_It : List_Iterator;
      Dep : Node;
   begin
      Dep_It := List_Iterate (Dep_List);
      while Is_Valid (Dep_It) loop
         Dep := Get_Element (Dep_It);
         --  Do not care about aspects, handle only unit dependencies.
         if Get_Kind (Dep) = Iir_Kind_Design_Unit then
            Synth_Dependency (Parent_Inst, Dep, Pkgs);
         end if;
         Next (Dep_It);
      end loop;
   end Synth_Dependencies;

   procedure Set_Base_Instance (Base : Base_Instance_Acc)
   is
      use Insts_Interning;
   begin
      Vhdl_Context.Set_Base_Instance (Base);

      Global_Base_Instance := Base;

      Insts_Interning.Init;

      Next_Synth_Instance := First_Index;
   end Set_Base_Instance;

   procedure Free_Base_Instance is
   begin
      Vhdl_Context.Free_Extra;
      Global_Base_Instance := null;
      Elab.Vhdl_Context.Free_Base_Instance;
      Insts_Interning.Free;
   end Free_Base_Instance;

   function Synth_Top_Entity (Design_Unit : Node;
                              Encoding : Name_Encoding;
                              Syn_Inst : Synth_Instance_Acc)
                             return Synth_Instance_Acc
   is
      Config : constant Node := Get_Library_Unit (Design_Unit);
      Blk_Conf : constant Node := Get_Block_Configuration (Config);
      Arch : Node;
      Entity : Node;
      Inst_Obj : Inst_Object;
   begin
      if Flags.Flag_Debug_Init then
         Elab.Debugger.Debug_Elab (Syn_Inst);  -- GCOV_EXCL_LINE
      end if;

      pragma Assert (Is_Expr_Pool_Empty);

      --  Extract architecture from design.
      Arch := Get_Named_Entity (Get_Block_Specification (Blk_Conf));
      Entity := Get_Entity (Arch);

      Set_Extra (Syn_Inst, Global_Base_Instance,
                 New_Sname_User (Get_Identifier (Entity), No_Sname));

      --  Search if corresponding module has already been used.
      --  If not create a new module
      --   * create a name from the generics and the library
      --   * create inputs/outputs
      --   * add it to the list of module to be synthesized.
      Inst_Obj := Insts_Interning.Get
        ((Decl => Entity,
          Arch => Arch,
          Config => Blk_Conf,
          Syn_Inst => Syn_Inst,
          Encoding => Encoding));

      pragma Assert (Is_Expr_Pool_Empty);

      return Inst_Obj.Syn_Inst;
   end Synth_Top_Entity;

   procedure Synth_Verification_Units (Syn_Inst : Synth_Instance_Acc)
   is
      Extra : Synth_Instance_Acc;
      Unit : Node;
   begin
      Extra := Get_First_Extra_Instance (Syn_Inst);
      while Extra /= null loop
         Unit := Get_Source_Scope (Extra);
         Synth_Verification_Unit (Extra, Unit, Syn_Inst);
         Extra := Get_Next_Extra_Instance (Extra);
      end loop;
   end Synth_Verification_Units;

   procedure Synth_Instance_Design (Syn_Inst : Synth_Instance_Acc;
                                    Entity : Node;
                                    Arch : Node) is
   begin
      --  Entity
      Synth_Concurrent_Declarations
        (Syn_Inst, Get_Declaration_Chain (Entity), False);
      if not Is_Error (Syn_Inst) then
         Synth_Concurrent_Statements
           (Syn_Inst, Get_Concurrent_Statement_Chain (Entity));
      end if;

      pragma Assert (Is_Expr_Pool_Empty);

      if not Is_Error (Syn_Inst) then
         Synth_Attribute_Values (Syn_Inst, Entity);
      end if;

      pragma Assert (Is_Expr_Pool_Empty);

      --  Architecture
      Instance_Pool := Process_Pool'Access;
      if not Is_Error (Syn_Inst) then
         Synth_Concurrent_Declarations
           (Syn_Inst, Get_Declaration_Chain (Arch), False);
      end if;

      pragma Assert (Is_Expr_Pool_Empty);

      if not Is_Error (Syn_Inst) then
         Synth_Concurrent_Statements
           (Syn_Inst, Get_Concurrent_Statement_Chain (Arch));
      end if;

      pragma Assert (Is_Expr_Pool_Empty);

      if not Is_Error (Syn_Inst) then
         Synth_Attribute_Values (Syn_Inst, Arch);
      end if;

      pragma Assert (Is_Expr_Pool_Empty);

      --  Vunits
      if not Is_Error (Syn_Inst) then
         Synth_Verification_Units (Syn_Inst);
      end if;

      pragma Assert (Is_Expr_Pool_Empty);

      --  Finalize
      Finalize_Declarations (Syn_Inst, Get_Declaration_Chain (Arch));
      Finalize_Declarations (Syn_Inst, Get_Declaration_Chain (Entity));
      Finalize_Declarations (Syn_Inst, Get_Port_Chain (Entity));
   end Synth_Instance_Design;

   procedure Finalize_Package_Declarations
     (Inst : Synth_Instance_Acc; Decls : Node)
   is
      Decl : Node;
   begin
      Decl := Decls;
      while Decl /= Null_Node loop
         case Get_Kind (Decl) is
            when Iir_Kind_Constant_Declaration =>
               declare
                  Val : Valtyp;
               begin
                  if Get_Deferred_Declaration (Decl) = Null_Node
                    or else Get_Deferred_Declaration_Flag (Decl)
                  then
                     Val := Get_Value (Inst, Decl);
                     if Val.Val.Kind = Value_Const then
                        Val.Val.C_Net := 0;
                     end if;
                  end if;
               end;
            when others =>
               --  TODO: recurse on nested package, nested instantiation
               null;
         end case;
         Decl := Get_Chain (Decl);
      end loop;
   end Finalize_Package_Declarations;

   procedure Finalize_Package (Inst : Synth_Instance_Acc)
   is
      Pkg : constant Node := Get_Source_Scope (Inst);
   begin
      Set_Package_Used_Flag (Inst, False);

      case Get_Kind (Pkg) is
         when Iir_Kind_Package_Declaration =>
            declare
               Bod : constant Node := Get_Package_Body (Pkg);
            begin
               Finalize_Package_Declarations
                 (Inst, Get_Declaration_Chain (Pkg));
               if Bod /= Null_Node then
                  Finalize_Package_Declarations
                    (Inst, Get_Declaration_Chain (Bod));
               end if;
            end;
         when Iir_Kind_Package_Instantiation_Declaration =>
            --  TODO: generics ?
            Finalize_Package_Declarations
              (Inst, Get_Declaration_Chain (Pkg));
         when others => Vhdl.Errors.Error_Kind ("finalize_package", Pkg);
      end case;
   end Finalize_Package;

   --  At the begining of a module synthesis, create the net for an input.
   --  Would be super simple except that records are expanded into multiple
   --  inputs.
   procedure Create_Input_Wire (Syn_Inst : Synth_Instance_Acc;
                                Self_Inst : Instance;
                                Idx : in out Port_Idx;
                                Val : Valtyp)
   is
      N : Net;
   begin
      pragma Assert (Val.Val.Kind = Value_Net);
      --  Get the net from the port(s).
      Inst_Output_Connect (Syn_Inst, Self_Inst, Idx, Val, N, False);
      Set_Value_Net (Val.Val, N);
   end Create_Input_Wire;

   --  At the begining of a module synthesis, create the net for an inout port.
   --  An inout port is in fact an input, connected to an inout gate which has
   --  an extra input to drive the port.
   procedure Create_Inout_Wire (Syn_Inst : Synth_Instance_Acc;
                                Self_Inst : Instance;
                                Inter : Node;
                                Idx : in out Port_Idx;
                                Val : Valtyp)
   is
      Ctxt      : constant Context_Acc := Get_Build (Syn_Inst);
      Init_Net  : Net;
      N  : Net;
      Io_Inst : Instance;
   begin
      pragma Assert (Val.Val.Kind = Value_Wire);

      Inst_Output_Connect (Syn_Inst, Self_Inst, Idx, Val, N, False);

      --  Create a gate for the output, so that it could be read.
      Set_Value_Wire (Val.Val, Alloc_Wire (Wire_Inout, (Inter, Val.Typ)));
      --  pragma Assert (Desc.W = Get_Type_Width (Val.Typ));

      Init_Net := Create_Init_Wire (Syn_Inst, Inter);

      if Init_Net /= No_Net then
         Io_Inst := Builders.Build_Iinout (Ctxt, Val.Typ.W);
         Connect (Get_Input (Io_Inst, 2), Init_Net);
      else
         Io_Inst := Builders.Build_Inout (Ctxt, Val.Typ.W);
      end if;

      --  Connect port1 of the inout gate to the ports.
      Connect (Get_Input (Io_Inst, 1), N);

      Set_Location (Io_Inst, Inter);
      Set_Wire_Gate (Get_Value_Wire (Val.Val), Get_Output (Io_Inst, 0));
   end Create_Inout_Wire;

   procedure Create_Output_Wire (Syn_Inst : Synth_Instance_Acc;
                                 Self_Inst : Instance;
                                 Inter : Node;
                                 Idx : in out Port_Idx;
                                 Val : Valtyp)
   is
      Ctxt      : constant Context_Acc := Get_Build (Syn_Inst);
      Value     : Net;
      Init_Net  : Net;
   begin
      pragma Assert (Val.Val.Kind = Value_Wire);

      --  Create a gate for the output, so that it could be read.
      Set_Value_Wire (Val.Val, Alloc_Wire (Wire_Output, (Inter, Val.Typ)));
      --  pragma Assert (Desc.W = Get_Type_Width (Val.Typ));

      Init_Net := Create_Init_Wire (Syn_Inst, Inter);

      if Init_Net /= No_Net then
         Value := Builders.Build_Ioutput (Ctxt, Init_Net);
      else
         Value := Builders.Build_Output (Ctxt, Val.Typ.W);
      end if;

      Set_Location (Value, Inter);
      Set_Wire_Gate (Get_Value_Wire (Val.Val), Value);

      Inst_Input_Connect (Syn_Inst, Self_Inst, Idx, Val, Value, False);
   end Create_Output_Wire;

   procedure Create_Record_View_Wire (Syn_Inst : Synth_Instance_Acc;
                                      Self_Inst : Instance;
                                      View : Node;
                                      Reversed : Boolean;
                                      Input_Idx : in out Port_Idx;
                                      Output_Idx : in out Port_Idx;
                                      Val : Valtyp;
                                      Loc : Node);

   procedure Create_Array_View_Wire (Syn_Inst : Synth_Instance_Acc;
                                     Self_Inst : Instance;
                                     View : Node;
                                     Reversed : Boolean;
                                     Input_Idx : in out Port_Idx;
                                     Output_Idx : in out Port_Idx;
                                     Val : Valtyp;
                                     Loc : Node)
   is
      Sub_Val : Valtyp;
   begin
      Sub_Val.Typ := Get_Array_Element_Multidim (Val.Typ);
      for I in Val.Val.Arr.E'Range loop
         --  The ports are in the same order (left to right) than the
         --  Value_Array.
         Sub_Val.Val := Val.Val.Arr.E (I);
         Create_Record_View_Wire
           (Syn_Inst, Self_Inst, View, Reversed,
           Input_Idx, Output_Idx, Sub_Val, Loc);
      end loop;
   end Create_Array_View_Wire;

   procedure Create_Record_View_Wire (Syn_Inst : Synth_Instance_Acc;
                                      Self_Inst : Instance;
                                      View : Node;
                                      Reversed : Boolean;
                                      Input_Idx : in out Port_Idx;
                                      Output_Idx : in out Port_Idx;
                                      Val : Valtyp;
                                      Loc : Node)
   is
      Def_List : constant Iir_Flist := Get_Elements_Definition_List (View);
      View_El : Node;
      El_Val : Valtyp;
      Idx : Iir_Index32;
      Pkind : Port_Kind;
   begin
      for I in Flist_First .. Flist_Last (Def_List) loop
         View_El := Get_Nth_Element (Def_List, I);
         Idx := Iir_Index32 (I + 1);
         El_Val := (Typ => Val.Typ.Rec.E (Idx).Typ,
                    Val => Val.Val.Arr.E (Idx));
         case Iir_Kinds_Mode_View_Element_Definition (Get_Kind (View_El)) is
            when Iir_Kind_Simple_Mode_View_Element =>
               Pkind := Mode_To_Port_Kind (Get_Mode (View_El), Reversed);
               case Pkind is
                  when Port_In
                    | Port_Inout =>
                     Create_Input_Wire
                       (Syn_Inst, Self_Inst, Input_Idx, El_Val);
                  when Port_Out =>
                     Create_Output_Wire
                       (Syn_Inst, Self_Inst, Loc, Output_Idx, El_Val);
               end case;
            when Iir_Kind_Record_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Create_Record_View_Wire
                    (Syn_Inst, Self_Inst, Sub_Ind, Reversed xor Sub_Reversed,
                    Input_Idx, Output_Idx, El_Val, Loc);
               end;
            when Iir_Kind_Array_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Create_Array_View_Wire
                    (Syn_Inst, Self_Inst, Sub_Ind, Reversed xor Sub_Reversed,
                    Input_Idx, Output_Idx, El_Val, Loc);
               end;
         end case;
      end loop;
   end Create_Record_View_Wire;

   procedure Create_View_Wire (Syn_Inst : Synth_Instance_Acc;
                               Self_Inst : Instance;
                               Inter : Node;
                               Input_Idx : in out Port_Idx;
                               Output_Idx : in out Port_Idx;
                               Val : Valtyp)
   is
      Ind : constant Node := Get_Mode_View_Indication (Inter);
      View : Node;
      Reversed : Boolean;
   begin
      Extract_Mode_View_Decl (Get_Name (Ind), View, Reversed);

      case Iir_Kinds_Mode_View_Indication (Get_Kind (Ind)) is
         when Iir_Kind_Record_Mode_View_Indication =>
            Create_Record_View_Wire (Syn_Inst, Self_Inst, View, Reversed,
                                     Input_Idx, Output_Idx, Val, Inter);
         when Iir_Kind_Array_Mode_View_Indication =>
            Create_Array_View_Wire (Syn_Inst, Self_Inst, View, Reversed,
                                     Input_Idx, Output_Idx, Val, Inter);
      end case;
   end Create_View_Wire;

   procedure Synth_Instance (Inst : Inst_Object)
   is
      Entity : constant Node := Inst.Decl;
      Arch : constant Node := Inst.Arch;
      Syn_Inst : constant Synth_Instance_Acc := Inst.Syn_Inst;
      Pkgs : Instance_Tables.Instance;
      Marker : Mark_Type;
      Self_Inst : Instance;
      Inter : Node;
      Vt : Valtyp;
      Nbr_Inputs : Port_Nbr;
      Nbr_Outputs : Port_Nbr;
   begin
      if Arch = Null_Node then
         --  Black box.
         return;
      end if;

      if Flag_Verbose then
         Errors.Info_Msg_Synth (+Entity, "synthesizing %n", (1 => +Entity));
      end if;

      pragma Assert (Is_Expr_Pool_Empty);

      --  Save the current architecture, so that files can be open using a
      --  path relative to the architecture filename.
      Elab.Vhdl_Files.Set_Current_Design_Unit (Arch);

      Set_Instance_Module (Syn_Inst, Inst.M);
      Self_Inst := Get_Self_Instance (Inst.M);
      Set_Location (Self_Inst, Entity);

      pragma Assert (Is_Expr_Pool_Empty);

      Areapools.Mark (Marker, Process_Pool);
      Instance_Pool := Process_Pool'Access;

      --  Create wires for inputs and outputs.
      Inter := Get_Port_Chain (Entity);
      Nbr_Inputs := 0;
      Nbr_Outputs := 0;
      while Is_Valid (Inter) loop
         Vt := Get_Value (Syn_Inst, Inter);
         if Get_Kind (Inter) = Iir_Kind_Interface_View_Declaration then
            Create_View_Wire
              (Syn_Inst, Self_Inst, Inter, Nbr_Inputs, Nbr_Outputs, Vt);
         else
            case Mode_To_Port_Kind (Get_Mode (Inter)) is
               when Port_In =>
                  Create_Input_Wire
                    (Syn_Inst, Self_Inst, Nbr_Inputs, Vt);
               when Port_Inout =>
                  Create_Inout_Wire
                    (Syn_Inst, Self_Inst, Inter, Nbr_Inputs, Vt);
               when Port_Out =>
                  Create_Output_Wire
                    (Syn_Inst, Self_Inst, Inter, Nbr_Outputs, Vt);
            end case;
         end if;
         pragma Assert (Is_Expr_Pool_Empty);
         Inter := Get_Chain (Inter);
      end loop;

      Instance_Tables.Init (Pkgs, 16);

      Synth_Dependencies
        (Root_Instance, Get_Orig_Design_Unit (Entity), Pkgs);
      Synth_Dependencies
        (Root_Instance, Get_Orig_Design_Unit (Arch), Pkgs);

      Synth_Instance_Design (Syn_Inst, Entity, Arch);

      for I in Instance_Tables.First .. Instance_Tables.Last (Pkgs) loop
         Finalize_Package (Pkgs.Table (I));
      end loop;
      Instance_Tables.Free (Pkgs);

      Finalize_Wires;

      Areapools.Release (Marker, Process_Pool);

      Synthesis.Instance_Passes (Get_Build (Syn_Inst), Inst.M);

      pragma Assert (Is_Expr_Pool_Empty);
   end Synth_Instance;

   procedure Synth_All_Instances
   is
      use Insts_Interning;
      Idx : Index_Type;
   begin
      Idx := Next_Synth_Instance;
      while Idx <= Last_Index loop
         Synth_Instance (Get_By_Index (Idx));
         Idx := Idx + 1;
      end loop;
      Next_Synth_Instance := Last_Index + 1;
   end Synth_All_Instances;
end Synth.Vhdl_Insts;
