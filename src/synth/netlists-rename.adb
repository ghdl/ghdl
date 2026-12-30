--  Renaming to avoid use of keywords.
--  Copyright (C) 2022 Tristan Gingold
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

with Name_Table;
with Hash; use Hash;
with Dyn_Maps;
with Std_Names;

with Netlists.Gates; use Netlists.Gates;
with Netlists.Disp_Common;

package body Netlists.Rename is
   function Is_Simple_Sname (Name : Sname) return Boolean is
   begin
      --  Only user names can clash.
      return Get_Sname_Kind (Name) = Sname_User
        and then Get_Sname_Prefix (Name) = No_Sname;
   end Is_Simple_Sname;

   function Is_Escaped (Name : Sname; Lang : Language_Type) return Boolean
   is
      pragma Unreferenced (Lang);
      use Name_Table;
      Id : Name_Id;
   begin
      if not Is_Simple_Sname (Name) then
         return False;
      end if;

      Id := Get_Sname_Suffix (Name);
      return Get_Name_Ptr (Id)(1) = '\';
   end Is_Escaped;

   function Is_Verilog_Keyword (Id : Name_Id) return Boolean
   is
      use Std_Names;
   begin
      case Id is
         when Name_First_Verilog .. Name_Last_V2001 =>
            return True;
         when Name_Xnor
           | Name_Nor
           | Name_Nand
           | Name_Xor
           | Name_Or
           | Name_And
           | Name_Begin
           | Name_Case
           | Name_Else
           | Name_End
           | Name_For
           | Name_Function
           | Name_If
           | Name_Inout
           | Name_Not
           | Name_While
           | Name_Wait =>
            return True;
         when Name_Do =>
            --  SystemVerilog
            return True;
         when others =>
            --  Not a keyword
            return False;
      end case;
   end Is_Verilog_Keyword;

   function Escape_Verilog (Id : Name_Id) return Sname
   is
      use Name_Table;
      Len : constant Positive := Get_Name_Length (Id);
      Res : String (1 .. Len + 2);
      New_Id : Name_Id;
   begin
      Res (2 .. Len + 1) := Image (Id);
      Res (1) := '\';
      Res (Len + 2) := ' ';
      New_Id := Get_Identifier (Res);
      return New_Sname_User (New_Id, No_Sname);
   end Escape_Verilog;

   function Rename_Verilog (Name : Sname) return Sname
   is
      Id : Name_Id;
   begin
      Id := Get_Sname_Suffix (Name);

      if Is_Verilog_Keyword (Id) then
         return Escape_Verilog (Id);
      end if;

      --  TODO: for escaped identifiers, check there is no spaces

      return Name;
   end Rename_Verilog;

   function Escape_Vhdl (Id : Name_Id) return Sname
   is
      use Name_Table;
      Len : constant Positive := Get_Name_Length (Id);
      Res : String (1 .. Len + 2);
      New_Id : Name_Id;
   begin
      Res (2 .. Len + 1) := Image (Id);
      Res (1) := '\';
      Res (Len + 2) := '\';
      New_Id := Get_Identifier (Res);
      return New_Sname_User (New_Id, No_Sname);
   end Escape_Vhdl;

   --  Return True if ID can be a vhdl identifier.
   function Is_Vhdl_Identifier (Id : Name_Id) return Boolean
   is
      S : constant String := Name_Table.Image (Id);
      pragma Assert (S'First = 1);
   begin
      for I in 1 .. S'Last loop
         case S (I) is
            when 'a' .. 'z'
              | 'A' .. 'Z' =>
               null;
            when '0' .. '9' =>
               if I = 1 then
                  return False;
               end if;
            when '_' =>
               if I = 1 or else I = S'Last or else S (I - 1) = '_' then
                  return False;
               end if;
            when others =>
               return False;
         end case;
      end loop;
      return True;
   end Is_Vhdl_Identifier;

   --  Return True if ID is already a vhdl extended identifier.
   function Is_Vhdl_Extended_Identifier (Id : Name_Id) return Boolean
   is
      S : constant String := Name_Table.Image (Id);
   begin
      return S'Length > 2
        and then S (S'First) = '\'
        and then S (S'Last) = '\';
   end Is_Vhdl_Extended_Identifier;

   function Rename_Vhdl (Name : Sname) return Sname
   is
      Id : Name_Id;
   begin
      Id := Get_Sname_Suffix (Name);

      if Id in Std_Names.Name_First_Keyword .. Std_Names.Name_Last_Vhdl19 then
         return Escape_Vhdl (Id);
      end if;

      if Is_Vhdl_Extended_Identifier (Id) then
         return Name;
      end if;

      if not Is_Vhdl_Identifier (Id) then
         return Escape_Vhdl (Id);
      end if;

      return Name;
   end Rename_Vhdl;

   function Rename_Sname (Name : Sname; Lang : Language_Type) return Sname is
   begin
      if not Is_Simple_Sname (Name) then
         return Name;
      end if;

      case Lang is
         when Language_Verilog =>
            return Rename_Verilog (Name);
         when Language_Vhdl =>
            return Rename_Vhdl (Name);
         when others =>
            raise Internal_Error;
      end case;
   end Rename_Sname;

   procedure Rename_User_Module (M : Module; Lang : Language_Type)
   is
      Port : Port_Desc;
   begin
      --  Rename inputs and outputs.
      for I in 1 .. Get_Nbr_Inputs (M) loop
         Port := Get_Input_Desc (M, I - 1);
         Port.Name := Rename_Sname (Port.Name, Lang);
         Set_Input_Desc (M, I - 1, Port);
      end loop;
      for I in 1 .. Get_Nbr_Outputs (M) loop
         Port := Get_Output_Desc (M, I - 1);
         Port.Name := Rename_Sname (Port.Name, Lang);
         Set_Output_Desc (M, I - 1, Port);
      end loop;

      --  The module name is escaped when written (verilog).
      --  rename parameters ?
   end Rename_User_Module;

   procedure Rename_User_Instance
     (Ctxt : Context_Acc; M : Module; Lang : Language_Type)
   is
      Port : Port_Desc;
      Inst : Instance;
      Inst_Mod : Module;
   begin
      --  Rename some instances.
      Inst := Get_First_Instance (M);
      while Inst /= No_Instance loop
         Inst_Mod := Get_Module (Inst);
         case Get_Id (Inst_Mod) is
            when Id_Signal
              | Id_Isignal =>
               Set_Instance_Name
                 (Inst, Rename_Sname (Get_Instance_Name (Inst), Lang));
            when Id_User_None .. Module_Id'Last =>
               declare
                  So : Net;
                  Sm : Module;
               begin
                  Set_Parent (Ctxt, M);
                  --  The label of the instance.
                  Set_Instance_Name
                    (Inst, Rename_Sname (Get_Instance_Name (Inst), Lang));
                  Sm := Get_Module (Inst);
                  for I in 1 .. Get_Nbr_Outputs (Sm) loop
                     --  If an output is a keyword, it cannot be used to
                     --  declare a net.  Add a Nop to rename it.
                     Port := Get_Output_Desc (Sm, I - 1);
                     if Is_Escaped (Port.Name, Lang) then
                        So := Get_Output (Inst, I - 1);
                        Insert_Nop (Ctxt, So);
                     end if;
                  end loop;
               end;
            when others =>
               null;
         end case;
         Inst := Get_Next_Instance (Inst);
      end loop;
   end Rename_User_Instance;

   function Hash_Name_Id (V : Name_Id) return Hash_Value_Type is
   begin
      return Hash_Value_Type (V);
   end Hash_Name_Id;

   procedure Build_Name_Id (Key : Name_Id;
                            Obj : out Name_Id; Val : out Boolean) is
   begin
      Obj := Key;
      Val := False;
   end Build_Name_Id;

   --  Set of names.  The value is true if the name is used.
   package Name_Id_Set is new Dyn_Maps
     (Key_Type => Name_Id,
      Object_Type => Name_Id,
      Value_Type => Boolean,
      Hash => Hash_Name_Id,
      Build => Build_Name_Id,
      Equal => "=");

   --  Return the image of ID, without the extended identifier delimiters.
   function Image_Id (Id : Name_Id) return String
   is
      Img : constant String := Name_Table.Image (Id);
   begin
      if Img'Length > 2 and then Img (Img'First) = '\' then
         return Img (Img'First + 1 .. Img'Last - 1);
      else
         return Img;
      end if;
   end Image_Id;

   function Image_Num (V : Uns32) return String
   is
      Img : constant String := Uns32'Image (V);
   begin
      return Img (Img'First + 1 .. Img'Last);
   end Image_Num;

   --  Return the name as it will be displayed, without the extended identifier
   --  delimiters.
   --  Must be coherent with Netlists.Disp_Common.
   function Image_Sname (N : Sname) return String
   is
      function Image_Prefix (Sep : String) return String
      is
         Prefix : constant Sname := Get_Sname_Prefix (N);
      begin
         if Prefix = No_Sname then
            return "";
         else
            return Image_Sname (Prefix) & Sep;
         end if;
      end Image_Prefix;
   begin
      case Get_Sname_Kind (N) is
         when Sname_User =>
            return Image_Prefix ("_") & Image_Id (Get_Sname_Suffix (N));
         when Sname_System =>
            return Image_Id (Get_Sname_Suffix (N));
         when Sname_Field =>
            return Image_Prefix ("")
              & '[' & Image_Id (Get_Sname_Suffix (N)) & ']';
         when Sname_Index =>
            return Image_Prefix ("")
              & '[' & Int32'Image (Get_Sname_Index (N)) & ']';
         when Sname_Version =>
            return Image_Prefix ("_")
              & 'n' & Image_Num (Get_Sname_Version (N));
         when Sname_Unique =>
            return 'n' & Image_Num (Get_Sname_Version (N));
      end case;
   end Image_Sname;

   --  Return True if the name of a port of M contains STR.
   function Has_Port_Containing (M : Module; Str : String) return Boolean
   is
      function Contains (Name : Sname) return Boolean
      is
         Img : constant String := Image_Sname (Name);
      begin
         for I in Img'First .. Img'Last - Str'Length + 1 loop
            if Img (I .. I + Str'Length - 1) = Str then
               return True;
            end if;
         end loop;
         return False;
      end Contains;
   begin
      for I in 1 .. Get_Nbr_Inputs (M) loop
         if Contains (Get_Input_Desc (M, I - 1).Name) then
            return True;
         end if;
      end loop;
      for I in 1 .. Get_Nbr_Outputs (M) loop
         if Contains (Get_Output_Desc (M, I - 1).Name) then
            return True;
         end if;
      end loop;
      return False;
   end Has_Port_Containing;

   function Get_Wrap_Prefix (M : Module) return Name_Id
   is
      Num : Uns32;
   begin
      if not Has_Port_Containing (M, "wrap_") then
         return Std_Names.Name_Wrap;
      end if;
      Num := 1;
      while Has_Port_Containing (M, "wrap" & Image_Num (Num) & '_') loop
         Num := Num + 1;
      end loop;
      return Name_Table.Get_Identifier ("wrap" & Image_Num (Num));
   end Get_Wrap_Prefix;

   --  The same name can be created from different objects:
   --  * a user object can have a name like 'n1' or 'inst_1', which is also
   --    used for internal nets.
   --  * a signal 's' in a block 'b' and a signal 'b_s' have the same name.
   --  Modify the names of instances of M so that they are unique.  Names of
   --  ports are not modified.
   procedure Make_Names_Unique
     (Ctxt : Context_Acc; M : Module; Lang : Language_Type)
   is
      use Name_Id_Set;

      Names : Name_Id_Set.Instance;
      Wrap_Prefix : constant String := Name_Table.Image (Get_Wrap_Prefix (M));

      --  Return the identifier for name IMG.  Extended identifiers are
      --  different from normal ones in vhdl but not in verilog.
      function To_Id (Img : String; Extended : Boolean) return Name_Id is
      begin
         if Extended and then Lang = Language_Vhdl then
            return Name_Table.Get_Identifier ('\' & Img & '\');
         else
            return Name_Table.Get_Identifier (Img);
         end if;
      end To_Id;

      function To_Id (Name : Sname; Is_Label : Boolean) return Name_Id is
      begin
         if Is_Label and then Get_Sname_Kind (Name) = Sname_Unique then
            return To_Id ("inst_" & Image_Num (Get_Sname_Version (Name)),
                          False);
         else
            return To_Id (Image_Sname (Name),
                          Disp_Common.Is_Extended_Sname (Name));
         end if;
      end To_Id;

      procedure Reserve (Id : Name_Id)
      is
         Idx : Name_Id_Set.Index_Type;
      begin
         Get_Index (Names, Id, Idx);
         Set_Value (Names, Idx, True);
      end Reserve;

      procedure Reserve_Port (Name : Sname)
      is
         Base, Prefix : Sname;
      begin
         Reserve (To_Id (Name, False));

         --  For records: the name of the port.
         Base := Name;
         loop
            Prefix := Get_Sname_Prefix (Base);
            exit when Prefix = No_Sname;
            Base := Prefix;
         end loop;
         Reserve (To_Id (Base, False));

         if Lang = Language_Vhdl then
            --  Nets of the ports of the top module.
            Reserve (To_Id (Wrap_Prefix & '_' & Image_Sname (Name),
                            Disp_Common.Is_Extended_Sname (Name)));
         end if;
      end Reserve_Port;

      procedure Rename_Instance (Inst : Instance)
      is
         Is_Label : constant Boolean :=
           Get_Id (Get_Module (Inst)) >= Id_User_None;
         Orig : constant Sname := Get_Instance_Name (Inst);
         Name : Sname;
         Idx : Name_Id_Set.Index_Type;
      begin
         Name := Orig;
         loop
            Get_Index (Names, To_Id (Name, Is_Label), Idx);
            exit when not Get_Value (Names, Idx);

            if Get_Sname_Kind (Orig) = Sname_Unique then
               Name := New_Internal_Name (Ctxt);
            else
               Name := New_Internal_Name (Ctxt, Orig);
            end if;
         end loop;
         Set_Value (Names, Idx, True);
         if Name /= Orig then
            Set_Instance_Name (Inst, Name);
         end if;
      end Rename_Instance;

      --  Simple user names are handled first, so that they are kept.
      type Name_Class is (Class_Simple, Class_Prefixed, Class_Internal);

      function Get_Class (Name : Sname) return Name_Class is
      begin
         case Get_Sname_Kind (Name) is
            when Sname_Unique =>
               return Class_Internal;
            when Sname_User
              | Sname_System =>
               if Get_Sname_Prefix (Name) = No_Sname then
                  return Class_Simple;
               else
                  return Class_Prefixed;
               end if;
            when others =>
               return Class_Prefixed;
         end case;
      end Get_Class;

      Inst : Instance;
   begin
      Init (Names);

      for I in 1 .. Get_Nbr_Inputs (M) loop
         Reserve_Port (Get_Input_Desc (M, I - 1).Name);
      end loop;
      for I in 1 .. Get_Nbr_Outputs (M) loop
         Reserve_Port (Get_Output_Desc (M, I - 1).Name);
      end loop;

      for Class in Name_Class loop
         Inst := Get_First_Instance (M);
         while Inst /= No_Instance loop
            if Get_Class (Get_Instance_Name (Inst)) = Class then
               Rename_Instance (Inst);
            end if;
            Inst := Get_Next_Instance (Inst);
         end loop;
      end loop;

      Free (Names);
   end Make_Names_Unique;

   procedure Rename_Module
     (Ctxt : Context_Acc; M : Module; Lang : Language_Type)
   is
      Sm : Module;
   begin
      --  First the module declarations.
      Sm := Get_First_Sub_Module (M);
      while Sm /= No_Module loop
         if Get_Id (Sm) >= Id_User_None then
            Rename_User_Module (Sm, Lang);
         end if;
         Sm := Get_Next_Sub_Module (Sm);
      end loop;

      --  Then the body.
      Sm := Get_First_Sub_Module (M);
      while Sm /= No_Module loop
         if Get_Id (Sm) >= Id_User_None then
            Rename_User_Instance (Ctxt, Sm, Lang);
            Make_Names_Unique (Ctxt, Sm, Lang);
         end if;
         Sm := Get_Next_Sub_Module (Sm);
      end loop;
   end Rename_Module;
end Netlists.Rename;
