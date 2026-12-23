--  Canonicalization pass for PSL.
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

with PSL.Nodes; use PSL.Nodes;
with PSL.Errors; use PSL.Errors;
with Vhdl.Canon; use Vhdl.Canon;
with Vhdl.Utils; use Vhdl.Utils;
with Vhdl.Errors; use Vhdl.Errors;
with Vhdl.Nodes_Meta;
with Vhdl.Sem_Inst;
with Vhdl.Std_Package;
with Vhdl.Ieee.Std_Logic_1164;
with PSL.NFAs; use PSL.NFAs;
with Types; use Types;
with Name_Table;
with Std_Names;
with Tables;

package body Vhdl.Canon_PSL is
   --  Version of Canon.Canon_Extract_Sensitivity for PSL nodes.
   procedure Canon_Extract_Sensitivity
     (Expr: PSL_Node; Sensitivity_List: Iir_List)
   is
   begin
      case Get_Kind (Expr) is
         when N_HDL_Expr
            | N_HDL_Bool =>
            Canon_Extract_Sensitivity_Expression
              (Get_HDL_Node (Expr), Sensitivity_List);
         when N_And_Bool
            | N_Or_Bool
            | N_Imp_Bool =>
            Canon_Extract_Sensitivity (Get_Left (Expr), Sensitivity_List);
            Canon_Extract_Sensitivity (Get_Right (Expr), Sensitivity_List);
         when N_Not_Bool =>
            Canon_Extract_Sensitivity (Get_Boolean (Expr), Sensitivity_List);
         when others =>
            Error_Kind ("PSL.Canon_extract_Sensitivity", Expr);
      end case;
   end Canon_Extract_Sensitivity;

   --  A signal delayed by one or more cycles.
   type Delayed_Signal is record
      --  The original signal.
      Decl : Iir;
      --  Its clock.
      Clock : PSL_Node;
      Clock_Expr : Iir;
      --  Number of cycles.
      Depth : Positive;
      --  Where the delayed signal is declared.
      Parent : Iir;
      Res : Iir;
   end record;

   package Delayed_Signals is new Tables
     (Table_Component_Type => Delayed_Signal,
      Table_Index_Type => Natural,
      Table_Low_Bound => 1,
      Table_Initial => 32);

   --  A cycle count and its clock: the clock is meaningless if DEPTH is 0.
   type Delay_Type is record
      Depth : Natural;
      Clock : PSL_Node;
      Clock_Expr : Iir;
   end record;

   No_Delay : constant Delay_Type := (0, Null_PSL_Node, Null_Iir);

   --  Directive being handled.
   Cur_Stmt : Iir;

   --  Last statement added after the current directive.
   Last_Stmt : Iir;

   Has_Error : Boolean;

   procedure Error_Unsupported (N : Iir; Msg : String) is
   begin
      if not Has_Error then
         Error_Msg_Elab (N, Msg & " is not supported in simulation");
      end if;
      Has_Error := True;
   end Error_Unsupported;

   --  Build an analyzed name for DECL.
   function Build_Ref (Decl : Iir; Loc : Iir) return Iir
   is
      Res : constant Iir := Build_Simple_Name (Decl, Loc);
   begin
      Set_Type (Res, Get_Type (Decl));
      Set_Base_Name (Res, Decl);
      Set_Expr_Staticness (Res, Get_Expr_Staticness (Decl));
      Set_Name_Staticness (Res, Get_Name_Staticness (Decl));
      return Res;
   end Build_Ref;

   --  Return the predefined equality for the base type of ATYPE.
   function Get_Equality (Atype : Iir) return Iir
   is
      Decl : Iir;
   begin
      Decl := Get_Type_Declarator (Get_Base_Type (Atype));
      while Decl /= Null_Iir loop
         if Get_Kind (Decl) = Iir_Kind_Function_Declaration
           and then Get_Identifier (Decl) = Std_Names.Name_Op_Equality
           and then Get_Implicit_Definition (Decl) in
             Iir_Predefined_Enum_Equality
             | Iir_Predefined_Integer_Equality
             | Iir_Predefined_Floating_Equality
             | Iir_Predefined_Physical_Equality
             | Iir_Predefined_Access_Equality
             | Iir_Predefined_Record_Equality
             | Iir_Predefined_Array_Equality
         then
            return Decl;
         end if;
         Decl := Get_Chain (Decl);
      end loop;
      return Null_Iir;
   end Get_Equality;

   --  Build LEFT = RIGHT.
   function Build_Equality (Left, Right : Iir; Loc : Iir) return Iir
   is
      Imp : constant Iir := Get_Equality (Get_Type (Left));
      Res : Iir;
   begin
      if Imp = Null_Iir then
         Error_Unsupported (Loc, "PSL function on this type");
         return Left;
      end if;
      Res := Create_Iir (Iir_Kind_Equality_Operator);
      Location_Copy (Res, Loc);
      Set_Left (Res, Left);
      Set_Right (Res, Right);
      Set_Implementation (Res, Imp);
      Set_Type (Res, Vhdl.Std_Package.Boolean_Type_Definition);
      Set_Expr_Staticness (Res, None);
      return Res;
   end Build_Equality;

   --  Build N = LIT, where LIT is the literal number POS of the type of N.
   function Build_Literal_Equality (N : Iir; Pos : Natural; Loc : Iir)
                                   return Iir
   is
      Lits : constant Iir_Flist :=
        Get_Enumeration_Literal_List (Get_Base_Type (Get_Type (N)));
      Name : Iir;
   begin
      Name := Build_Ref (Get_Nth_Element (Lits, Pos), Loc);
      return Build_Equality (N, Name, Loc);
   end Build_Literal_Equality;

   function Build_Psl_Hdl (N : Iir; Loc : Iir) return PSL_Node
   is
      Res : PSL_Node;
   begin
      Res := Create_Node (N_HDL_Bool);
      Set_Location (Res, Get_Location (Loc));
      Set_HDL_Node (Res, N);
      return Res;
   end Build_Psl_Hdl;

   function Build_Psl_Binary (Kind : Nkind; Left, Right : PSL_Node; Loc : Iir)
                             return PSL_Node
   is
      Res : PSL_Node;
   begin
      Res := Create_Node (Kind);
      Set_Location (Res, Get_Location (Loc));
      Set_Left (Res, Left);
      Set_Right (Res, Right);
      return Res;
   end Build_Psl_Binary;

   --  Return DECL delayed by D.
   function Get_Delayed (Decl : Iir; D : Delay_Type; Loc : Iir) return Iir
   is
      Parent : constant Iir := Get_Parent (Cur_Stmt);
      Atype : constant Iir := Get_Type (Decl);
      Res : Iir;
      Attr : Iir;
      Last : Iir;
   begin
      for I in Delayed_Signals.First .. Delayed_Signals.Last loop
         declare
            E : Delayed_Signal renames Delayed_Signals.Table (I);
         begin
            if E.Decl = Decl and then E.Depth = D.Depth
              and then E.Clock = D.Clock and then E.Clock_Expr = D.Clock_Expr
              and then E.Parent = Parent
            then
               return E.Res;
            end if;
         end;
      end loop;

      --  The previous one is needed.
      if D.Depth > 1 then
         Res := Get_Delayed (Decl, (D.Depth - 1, D.Clock, D.Clock_Expr), Loc);
         if Has_Error then
            return Decl;
         end if;
      end if;

      Res := Create_Iir (Iir_Kind_Signal_Declaration);
      Location_Copy (Res, Loc);
      Set_Parent (Res, Parent);
      declare
         Num : constant String := Natural'Image (Delayed_Signals.Last + 1);
      begin
         Set_Identifier
           (Res, Name_Table.Get_Identifier
              ("psl_prev" & Num (Num'First + 1 .. Num'Last)
                 & "_" & Name_Table.Image (Get_Identifier (Decl))));
      end;
      Set_Type (Res, Atype);
      if Is_Fully_Constrained_Type (Atype) then
         Set_Is_Ref (Res, True);
      else
         --  The bounds are those of the signal: use DECL'subtype.
         Attr := Create_Iir (Iir_Kind_Subtype_Attribute);
         Location_Copy (Attr, Loc);
         Set_Prefix (Attr, Build_Ref (Decl, Loc));
         Set_Type (Attr, Atype);
         Set_Base_Name (Attr, Attr);
         Set_Name_Staticness (Attr, Get_Name_Staticness (Decl));
         Set_Type_Staticness (Attr, Get_Type_Staticness (Atype));
         Set_Subtype_Indication (Res, Attr);
      end if;
      Set_Expr_Staticness (Res, None);
      Set_Name_Staticness (Res, Locally);
      Set_Visible_Flag (Res, True);
      Set_Use_Flag (Res, True);

      --  Append.
      Last := Get_Declaration_Chain (Parent);
      if Last = Null_Iir then
         Set_Declaration_Chain (Parent, Res);
      else
         while Get_Chain (Last) /= Null_Iir loop
            Last := Get_Chain (Last);
         end loop;
         Set_Chain (Last, Res);
      end if;

      Delayed_Signals.Append ((Decl => Decl,
                               Clock => D.Clock,
                               Clock_Expr => D.Clock_Expr,
                               Depth => D.Depth,
                               Parent => Parent,
                               Res => Res));
      return Res;
   end Get_Delayed;

   --  Return the delay for PSL function CALL, evaluated at delay D.
   function Get_Call_Delay (Call : Iir; Count : Positive; D : Delay_Type)
                           return Delay_Type
   is
      Res : Delay_Type;
   begin
      Res := (Depth => D.Depth + Count,
              Clock => Null_PSL_Node,
              Clock_Expr => Get_Clock_Expression (Call));
      if Res.Clock_Expr = Null_Iir then
         Res.Clock := Get_Default_Clock (Call);
      end if;
      if D.Depth > 0
        and then (D.Clock /= Res.Clock or else D.Clock_Expr /= Res.Clock_Expr)
      then
         Error_Unsupported (Call, "nested PSL functions with several clocks");
      end if;
      return Res;
   end Get_Call_Delay;

   function Get_Prev_Delay (Call : Iir; D : Delay_Type) return Delay_Type
   is
      Count : constant Iir := Get_Count_Expression (Call);
      Num : Int64;
   begin
      if Count = Null_Iir then
         Num := 1;
      elsif Get_Kind (Count) = Iir_Kind_Integer_Literal then
         Num := Get_Value (Count);
      else
         Num := 0;
      end if;
      if Num not in 1 .. 65536 then
         Error_Unsupported (Call, "this number of cycles for prev");
         Num := 1;
      end if;
      return Get_Call_Delay (Call, Positive (Num), D);
   end Get_Prev_Delay;

   --  Delay by D the signals of N (which is modified), and expand the PSL
   --  functions within N.
   function Delay_Expr (N : Iir; D : Delay_Type) return Iir;

   function Copy_Expr (N : Iir; D : Delay_Type) return Iir is
   begin
      return Delay_Expr (Sem_Inst.Copy_Tree (N), D);
   end Copy_Expr;

   procedure Delay_Fields (N : Iir; D : Delay_Type)
   is
      use Vhdl.Nodes_Meta;
      Fields : constant Fields_Array := Get_Fields (Get_Kind (N));
      F : Fields_Enum;
   begin
      for I in Fields'Range loop
         F := Fields (I);
         case Get_Field_Type (F) is
            when Type_Iir =>
               declare
                  V : constant Iir := Get_Iir (N, F);
                  El, Next, Last, Res : Iir;
               begin
                  if V /= Null_Iir then
                     case Get_Field_Attribute (F) is
                        when Attr_None =>
                           Set_Iir (N, F, Delay_Expr (V, D));
                        when Attr_Maybe_Ref =>
                           if not Get_Is_Ref (N) then
                              Set_Iir (N, F, Delay_Expr (V, D));
                           end if;
                        when Attr_Chain =>
                           El := V;
                           Last := Null_Iir;
                           while El /= Null_Iir loop
                              Next := Get_Chain (El);
                              Res := Delay_Expr (El, D);
                              if Last = Null_Iir then
                                 Set_Iir (N, F, Res);
                              else
                                 Set_Chain (Last, Res);
                              end if;
                              Last := Res;
                              El := Next;
                           end loop;
                        when others =>
                           null;
                     end case;
                  end if;
               end;
            when Type_Iir_Flist =>
               declare
                  L : constant Iir_Flist := Get_Iir_Flist (N, F);
               begin
                  if L /= Null_Iir_Flist
                    and then (Get_Field_Attribute (F) = Attr_None
                                or else (Get_Field_Attribute (F)
                                           = Attr_Of_Maybe_Ref
                                           and then not Get_Is_Ref (N)))
                  then
                     for J in Flist_First .. Flist_Last (L) loop
                        if Get_Nth_Element (L, J) /= Null_Iir then
                           Set_Nth_Element
                             (L, J, Delay_Expr (Get_Nth_Element (L, J), D));
                        end if;
                     end loop;
                  end if;
               end;
            when others =>
               null;
         end case;
      end loop;
   end Delay_Fields;

   --  True iff DECL is a signal or an alias of a signal.
   function Is_Signal_Decl (Decl : Iir) return Boolean is
   begin
      case Get_Kind (Decl) is
         when Iir_Kind_Signal_Declaration
           | Iir_Kind_Interface_Signal_Declaration
           | Iir_Kind_Guard_Signal_Declaration =>
            return True;
         when Iir_Kind_Object_Alias_Declaration =>
            return Is_Signal_Object (Get_Name (Decl));
         when others =>
            return False;
      end case;
   end Is_Signal_Decl;

   function Delay_Expr (N : Iir; D : Delay_Type) return Iir
   is
      Decl : Iir;
      Expr : Iir;
   begin
      case Get_Kind (N) is
         when Iir_Kind_Psl_Prev =>
            return Delay_Expr (Get_Expression (N), Get_Prev_Delay (N, D));
         when Iir_Kind_Psl_Stable =>
            Expr := Get_Expression (N);
            return Build_Equality
              (Copy_Expr (Expr, D),
               Delay_Expr (Expr, Get_Call_Delay (N, 1, D)), N);
         when Iir_Kind_Psl_Rose
           | Iir_Kind_Psl_Fell =>
            --  Can only be done on PSL nodes.
            Error_Unsupported (N, "rose or fell within a VHDL expression");
            return N;
         when Iir_Kind_Simple_Name
           | Iir_Kind_Selected_Name =>
            if D.Depth = 0 then
               return N;
            end if;
            Decl := Get_Named_Entity (N);
            if Decl = Null_Iir then
               return N;
            end if;
            case Get_Kind (Decl) is
               when Iir_Kind_Psl_Endpoint_Declaration =>
                  Error_Unsupported (N, "PSL function on an endpoint");
               when Iir_Kind_Variable_Declaration =>
                  Error_Unsupported (N, "PSL function on a variable");
               when others =>
                  if Is_Signal_Decl (Decl) then
                     return Build_Ref (Get_Delayed (Decl, D, N), N);
                  elsif Get_Kind (Decl) = Iir_Kind_Object_Alias_Declaration
                    and then Get_Kind (Get_Object_Prefix (Get_Name (Decl)))
                    = Iir_Kind_Variable_Declaration
                  then
                     Error_Unsupported (N, "PSL function on a variable");
                  end if;
            end case;
            return N;
         when Iir_Kinds_Signal_Attribute
           | Iir_Kinds_Signal_Value_Attribute
           | Iir_Kinds_External_Name =>
            if D.Depth > 0 then
               Error_Unsupported
                 (N, "PSL function on a signal attribute or external name");
            end if;
            return N;
         when others =>
            Delay_Fields (N, D);

            --  The base name is a reference to the object.
            if Vhdl.Nodes_Meta.Has_Base_Name (Get_Kind (N)) then
               Decl := Get_Base_Name (N);
               if Decl /= Null_Iir
                 and then D.Depth > 0
                 and then Vhdl.Nodes_Meta.Has_Prefix (Get_Kind (N))
                 and then Get_Prefix (N) /= Null_Iir
               then
                  Set_Base_Name (N, Get_Object_Prefix (N, False));
               end if;
            end if;
            return N;
      end case;
   end Delay_Expr;

   --  True iff there is a clocked PSL function in N.
   function Has_Clocked_Function (N : Iir) return Boolean
   is
      use Vhdl.Nodes_Meta;
   begin
      if N = Null_Iir then
         return False;
      end if;
      if Get_Kind (N) in Iir_Kind_Psl_Prev | Iir_Kind_Psl_Stable
        | Iir_Kind_Psl_Rose | Iir_Kind_Psl_Fell
      then
         return True;
      end if;
      declare
         Fields : constant Fields_Array := Get_Fields (Get_Kind (N));
         F : Fields_Enum;
         El : Iir;
         L : Iir_Flist;
      begin
         for I in Fields'Range loop
            F := Fields (I);
            case Get_Field_Type (F) is
               when Type_Iir =>
                  case Get_Field_Attribute (F) is
                     when Attr_None =>
                        if Has_Clocked_Function (Get_Iir (N, F)) then
                           return True;
                        end if;
                     when Attr_Maybe_Ref =>
                        if not Get_Is_Ref (N)
                          and then Has_Clocked_Function (Get_Iir (N, F))
                        then
                           return True;
                        end if;
                     when Attr_Chain =>
                        El := Get_Iir (N, F);
                        while El /= Null_Iir loop
                           if Has_Clocked_Function (El) then
                              return True;
                           end if;
                           El := Get_Chain (El);
                        end loop;
                     when others =>
                        null;
                  end case;
               when Type_Iir_Flist =>
                  L := Get_Iir_Flist (N, F);
                  if L /= Null_Iir_Flist
                    and then (Get_Field_Attribute (F) = Attr_None
                                or else (Get_Field_Attribute (F)
                                           = Attr_Of_Maybe_Ref
                                           and then not Get_Is_Ref (N)))
                  then
                     for J in Flist_First .. Flist_Last (L) loop
                        if Has_Clocked_Function (Get_Nth_Element (L, J)) then
                           return True;
                        end if;
                     end loop;
                  end if;
               when others =>
                  null;
            end case;
         end loop;
      end;
      return False;
   end Has_Clocked_Function;

   --  Build the condition that boolean, bit or std_logic expression N delayed
   --  by D is '1' if VAL is true, '0' otherwise.
   function Build_Level (N : Iir; Val : Boolean; D : Delay_Type; Loc : Iir)
                        return PSL_Node
   is
      Btype : constant Iir := Get_Base_Type (Get_Type (N));
   begin
      if Btype = Vhdl.Ieee.Std_Logic_1164.Std_Ulogic_Type then
         --  '0' or 'L', '1' or 'H'.
         return Build_Psl_Binary
           (N_Or_Bool,
            Build_Psl_Hdl
              (Build_Literal_Equality
                 (Copy_Expr (N, D), 2 + Boolean'Pos (Val), Loc), Loc),
            Build_Psl_Hdl
              (Build_Literal_Equality
                 (Copy_Expr (N, D), 6 + Boolean'Pos (Val), Loc), Loc),
            Loc);
      else
         return Build_Psl_Hdl
           (Build_Literal_Equality
              (Copy_Expr (N, D), Boolean'Pos (Val), Loc), Loc);
      end if;
   end Build_Level;

   --  Expand the functions of N, which is a PSL boolean.
   function Expand_Hdl (N : Iir) return PSL_Node
   is
      Is_Rose : Boolean;
      Expr : Iir;
   begin
      case Get_Kind (N) is
         when Iir_Kind_Psl_Rose
           | Iir_Kind_Psl_Fell =>
            Is_Rose := Get_Kind (N) = Iir_Kind_Psl_Rose;
            Expr := Get_Expression (N);
            return Build_Psl_Binary
              (N_And_Bool,
               Build_Level (Expr, Is_Rose, No_Delay, N),
               Build_Level
                 (Expr, not Is_Rose, Get_Call_Delay (N, 1, No_Delay), N),
               N);
         when others =>
            return Build_Psl_Hdl (Copy_Expr (N, No_Delay), N);
      end case;
   end Expand_Hdl;

   --  Return EXPR without clocked functions.  EXPR is not modified as it may
   --  be shared with other directives.
   function Expand_Bool (Expr : PSL_Node) return PSL_Node
   is
      L, R : PSL_Node;
      Res : PSL_Node;
   begin
      case Get_Kind (Expr) is
         when N_HDL_Expr
           | N_HDL_Bool =>
            if Has_Clocked_Function (Get_HDL_Node (Expr)) then
               return Expand_Hdl (Get_HDL_Node (Expr));
            else
               return Expr;
            end if;
         when N_And_Bool
           | N_Or_Bool
           | N_Imp_Bool =>
            L := Expand_Bool (Get_Left (Expr));
            R := Expand_Bool (Get_Right (Expr));
            if L = Get_Left (Expr) and then R = Get_Right (Expr) then
               return Expr;
            end if;
            Res := Create_Node (Get_Kind (Expr));
            Set_Location (Res, Get_Location (Expr));
            Set_Left (Res, L);
            Set_Right (Res, R);
            return Res;
         when N_Not_Bool =>
            L := Expand_Bool (Get_Boolean (Expr));
            if L = Get_Boolean (Expr) then
               return Expr;
            end if;
            Res := Create_Node (N_Not_Bool);
            Set_Location (Res, Get_Location (Expr));
            Set_Boolean (Res, L);
            return Res;
         when others =>
            return Expr;
      end case;
   end Expand_Bool;

   --  Create an 'if' statement for condition COND, set it as the statement
   --  of PARENT.
   function Build_If (Parent : Iir; Cond : Iir) return Iir
   is
      Res : Iir;
      Expr : Iir;
   begin
      Expr := Sem_Inst.Copy_Tree (Cond);
      if Get_Base_Type (Get_Type (Cond))
        = Vhdl.Ieee.Std_Logic_1164.Std_Ulogic_Type
      then
         Expr := Build_Literal_Equality (Expr, 3, Cond);
      elsif Get_Base_Type (Get_Type (Cond))
        = Vhdl.Std_Package.Bit_Type_Definition
      then
         Expr := Build_Literal_Equality (Expr, 1, Cond);
      end if;
      Res := Create_Iir (Iir_Kind_If_Statement);
      Location_Copy (Res, Cur_Stmt);
      Set_Parent (Res, Parent);
      Set_Condition (Res, Expr);
      Set_Sequential_Statement_Chain (Parent, Res);
      return Res;
   end Build_If;

   --  Create nested 'if' for clock CLOCK.
   function Build_Clock_If (Parent : Iir; Clock : PSL_Node) return Iir is
   begin
      case Get_Kind (Clock) is
         when N_HDL_Expr
           | N_HDL_Bool =>
            return Build_If (Parent, Get_HDL_Node (Clock));
         when N_And_Bool =>
            return Build_Clock_If
              (Build_Clock_If (Parent, Get_Left (Clock)), Get_Right (Clock));
         when others =>
            Error_Unsupported (Cur_Stmt, "PSL function with this clock");
            return Parent;
      end case;
   end Build_Clock_If;

   --  Create the process that assigns delayed signals FIRST to LAST, which
   --  have the same clock.
   procedure Build_Delay_Process (First : Natural)
   is
      Ref : constant Delayed_Signal := Delayed_Signals.Table (First);
      Sens : constant Iir_List := Create_Iir_List;
      Proc : Iir;
      Parent : Iir;
      Prev : Iir;
      Stmt, Last : Iir;
      Wf : Iir;
   begin
      Proc := Create_Iir (Iir_Kind_Sensitized_Process_Statement);
      Location_Copy (Proc, Cur_Stmt);
      Set_Parent (Proc, Get_Parent (Cur_Stmt));
      Set_Sensitivity_List (Proc, Sens);
      Set_Process_Origin (Proc, Cur_Stmt);
      Set_Is_Ref (Proc, True);

      if Ref.Clock /= Null_PSL_Node then
         Canon_Extract_Sensitivity (Ref.Clock, Sens);
         Parent := Build_Clock_If (Proc, Ref.Clock);
      else
         Canon_Extract_Sensitivity_Expression (Ref.Clock_Expr, Sens);
         Parent := Build_If (Proc, Ref.Clock_Expr);
      end if;

      Last := Null_Iir;
      for I in First .. Delayed_Signals.Last loop
         declare
            E : Delayed_Signal renames Delayed_Signals.Table (I);
         begin
            if E.Clock = Ref.Clock and then E.Clock_Expr = Ref.Clock_Expr then
               --  RES <= previous one.
               if E.Depth = 1 then
                  Prev := E.Decl;
               else
                  Prev := Get_Delayed
                    (E.Decl, (E.Depth - 1, E.Clock, E.Clock_Expr), Cur_Stmt);
               end if;
               Stmt := Create_Iir
                 (Iir_Kind_Simple_Signal_Assignment_Statement);
               Location_Copy (Stmt, Cur_Stmt);
               Set_Parent (Stmt, Parent);
               Set_Target (Stmt, Build_Ref (E.Res, Cur_Stmt));
               Set_Delay_Mechanism (Stmt, Iir_Inertial_Delay);
               Set_Guarded_Target_State (Stmt, False);
               Wf := Create_Iir (Iir_Kind_Waveform_Element);
               Location_Copy (Wf, Cur_Stmt);
               Set_We_Value (Wf, Build_Ref (Prev, Cur_Stmt));
               Set_Waveform_Chain (Stmt, Wf);
               if Last = Null_Iir then
                  Set_Sequential_Statement_Chain (Parent, Stmt);
               else
                  Set_Chain (Last, Stmt);
               end if;
               Last := Stmt;
            end if;
         end;
      end loop;

      Set_Chain (Proc, Get_Chain (Last_Stmt));
      Set_Chain (Last_Stmt, Proc);
      Last_Stmt := Proc;
   end Build_Delay_Process;

   procedure Canon_Psl_Functions (Stmt : Iir)
   is
      Nfa : constant PSL_NFA := Get_PSL_NFA (Stmt);
      First_Signal : constant Natural := Delayed_Signals.Last + 1;
      S : NFA_State;
      E : NFA_Edge;
      Prop, N : PSL_Node;
   begin
      if Get_Kind (Stmt) = Iir_Kind_Psl_Restrict_Directive then
         --  Ignored by simulation.
         return;
      end if;

      case Get_Kind (Get_Parent (Stmt)) is
         when Iir_Kind_Architecture_Body
           | Iir_Kind_Block_Statement
           | Iir_Kind_Generate_Statement_Body
           | Iir_Kind_Entity_Declaration =>
            null;
         when others =>
            return;
      end case;

      Cur_Stmt := Stmt;
      Last_Stmt := Stmt;
      Has_Error := False;

      S := Get_First_State (Nfa);
      while S /= No_State loop
         E := Get_First_Src_Edge (S);
         while E /= No_Edge loop
            Set_Edge_Expr (E, Expand_Bool (Get_Edge_Expr (E)));
            E := Get_Next_Src_Edge (E);
         end loop;
         S := Get_Next_State (S);
      end loop;

      if Get_Kind (Stmt) in Iir_Kinds_Psl_Property_Directive then
         Prop := Get_PSL_Abort (Stmt);
         if Prop /= Null_PSL_Node then
            N := Expand_Bool (Get_Boolean (Prop));
            if N /= Get_Boolean (Prop) then
               --  The property may be shared.
               Prop := Create_Node (Get_Kind (Prop));
               Set_Location (Prop, Get_Location (Stmt));
               Set_Boolean (Prop, N);
               Set_Property (Prop, Get_Property (Get_PSL_Abort (Stmt)));
               Set_PSL_Abort (Stmt, Prop);
            end if;
         end if;
      end if;

      if Has_Error then
         return;
      end if;

      --  One process per clock.
      for I in First_Signal .. Delayed_Signals.Last loop
         declare
            El : constant Delayed_Signal := Delayed_Signals.Table (I);
            Done : Boolean := False;
         begin
            for J in First_Signal .. I - 1 loop
               if Delayed_Signals.Table (J).Clock = El.Clock
                 and then Delayed_Signals.Table (J).Clock_Expr = El.Clock_Expr
               then
                  Done := True;
                  exit;
               end if;
            end loop;
            if not Done then
               Build_Delay_Process (I);
            end if;
         end;
      end loop;
   end Canon_Psl_Functions;
begin
   Delayed_Signals.Init;
end Vhdl.Canon_PSL;
