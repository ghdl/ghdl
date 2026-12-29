--  Create declarations for synthesis.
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

with Types; use Types;
with Areapools;
with Errorout; use Errorout;

with Netlists.Builders; use Netlists.Builders;
with Netlists.Folds; use Netlists.Folds;
with Netlists.Utils; use Netlists.Utils;
with Netlists.Gates;

with Vhdl.Errors;
with Vhdl.Utils; use Vhdl.Utils;
with Vhdl.Sem_Inst;
with Vhdl.Std_Package;

with Elab.Memtype;
with Elab.Vhdl_Types; use Elab.Vhdl_Types;
with Elab.Vhdl_Decls; use Elab.Vhdl_Decls;
with Elab.Vhdl_Files;
with Elab.Vhdl_Prot;
with Elab.Vhdl_Expr;
with Elab.Vhdl_Insts;

with Synth.Flags;
with Synth.Vhdl_Environment; use Synth.Vhdl_Environment.Env;
with Synth.Vhdl_Expr; use Synth.Vhdl_Expr;
with Synth.Vhdl_Stmts;
with Synth.Source; use Synth.Source;
with Synth.Errors; use Synth.Errors;
with Synth.Vhdl_Context; use Synth.Vhdl_Context;

package body Synth.Vhdl_Decls is
   function Mode_To_Port_Kind (Mode : Iir_Mode; Converse : Boolean := False)
                              return Port_Kind is
   begin
      case Mode is
         when Iir_In_Mode =>
            if Converse then
               return Port_Out;
            else
               return Port_In;
            end if;
         when Iir_Buffer_Mode
           | Iir_Out_Mode =>
            if Converse then
               return Port_In;
            else
               return Port_Out;
            end if;
         when Iir_Inout_Mode =>
            return Port_Inout;
         when Iir_Linkage_Mode | Iir_Unknown_Mode => raise Internal_Error;
      end case;
   end Mode_To_Port_Kind;

   function Create_Var_Wire (Syn_Inst : Synth_Instance_Acc;
                             Decl : Node;
                             Kind : Wire_Kind;
                             Init : Valtyp) return Valtyp
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Value : Net;
      Ival : Net;
      W : Width;
      Name : Sname;
      Wid : Wire_Id;
   begin
      Wid := Alloc_Wire (Kind, (Decl, Init.Typ));

      --  FIXME: get the width directly from the wire ?
      W := Get_Type_Width (Init.Typ);
      Name := New_Sname_User (Get_Identifier (Decl),
                              Get_Sname (Syn_Inst));
      if Init.Val /= null then
         Ival := Get_Net (Ctxt, Init);
         pragma Assert (Get_Width (Ival) = W);
         Value := Build_Isignal (Ctxt, Name, Ival);
      else
         Value := Build_Signal (Ctxt, Name, W);
      end if;
      Set_Location (Value, Decl);

      Set_Wire_Gate (Wid, Value);
      return Create_Value_Wire (Wid, Init.Typ, Instance_Pool);
   end Create_Var_Wire;

   function Type_To_Param_Type (Atype : Node; Typ : Type_Acc) return Param_Type
   is
      use Vhdl.Std_Package;
      Btype : constant Node := Get_Base_Type (Atype);
   begin
      if Btype = String_Type_Definition then
         return Param_Pval_String;
      elsif Btype = Time_Type_Definition then
         return Param_Pval_Time_Ps;
      elsif Btype = Boolean_Type_Definition then
         return Param_Pval_Boolean;
      else
         case Get_Kind (Btype) is
            when Iir_Kind_Integer_Type_Definition =>
               if Typ.Drange.Is_Signed then
                  return Param_Pval_Signed;
               else
                  return Param_Pval_Unsigned;
               end if;
            when Iir_Kind_Floating_Type_Definition =>
               return Param_Pval_Real;
            when others =>
               return Param_Pval_Vector;
         end case;
      end if;
   end Type_To_Param_Type;

   function Memtyp_To_Pval (Mt : Memtyp) return Pval
   is
      Len    : constant Uns32 := (Mt.Typ.W + 31) / 32;
      Vec    : Logvec_Array_Acc;
      Off    : Uns32;
      Has_Zx : Boolean;
      Pv     : Pval;
   begin
      if Len = 0 then
         return Create_Pval2 (0);
      end if;

      Vec := new Logvec_Array'(0 .. Digit_Index (Len - 1) => (0, 0));
      Off := 0;
      Has_Zx := False;
      Value2logvec (Mt, 0, Mt.Typ.W, Vec.all, Off, Has_Zx);
      pragma Assert (Off = Mt.Typ.W);
      if Has_Zx then
         Pv := Create_Pval4 (Mt.Typ.W);
      else
         Pv := Create_Pval2 (Mt.Typ.W);
      end if;
      for I in 0 .. Len - 1 loop
         Write_Pval (Pv, I, Vec (Digit_Index (I)));
      end loop;
      Free_Logvec_Array (Vec);
      return Pv;
   end Memtyp_To_Pval;

   procedure Synth_Constant_Declaration (Syn_Inst : Synth_Instance_Acc;
                                         Decl : Node;
                                         Is_Subprg : Boolean;
                                         Last_Type : in out Node)
   is
      Deferred_Decl : constant Node := Get_Deferred_Declaration (Decl);
      Marker : Mark_Type;
      First_Decl : Node;
      Decl_Type : Node;
      Val : Valtyp;
      Cst : Valtyp;
      Obj_Type : Type_Acc;
   begin
      Mark_Expr_Pool (Marker);

      Obj_Type := Elab_Declaration_Type (Syn_Inst, Decl);
      if Deferred_Decl = Null_Node
        or else Get_Deferred_Declaration_Flag (Decl)
      then
         --  Create the object (except for full declaration of a
         --  deferred constant).
         Create_Object (Syn_Inst, Decl, No_Valtyp);
      end if;
      --  Initialize the value (except for a deferred declaration).
      if Get_Deferred_Declaration_Flag (Decl) then
         return;
      end if;
      if Deferred_Decl = Null_Node then
         --  A normal constant declaration
         First_Decl := Decl;
      else
         --  The full declaration of a deferred constant.
         First_Decl := Deferred_Decl;
      end if;
      pragma Assert (First_Decl /= Null_Node);

      --  Use the type of the declaration.  The type of the constant may
      --  be derived from the value.
      --  FIXME: what about multiple declarations ?
      Decl_Type := Get_Subtype_Indication (Decl);
      if Decl_Type = Null_Node then
         Decl_Type := Last_Type;
      else
         if Get_Kind (Decl_Type) in Iir_Kinds_Denoting_Name then
            --  Type mark.
            Decl_Type := Get_Type (Get_Named_Entity (Decl_Type));
         end if;
         Last_Type := Decl_Type;
      end if;
      Val := Synth_Expression_With_Type
        (Syn_Inst, Get_Default_Value (Decl), Obj_Type);
      if Val /= No_Valtyp then
         Val := Synth_Subtype_Conversion (Syn_Inst, Val, Obj_Type, True, Decl);
      end if;
      if Val = No_Valtyp then
         Set_Error (Syn_Inst);
         Release_Expr_Pool (Marker);
         return;
      end if;
      --  For constant functions, the value must be constant.
      pragma Assert (not Get_Instance_Const (Syn_Inst)
                       or else Is_Static (Val.Val));

      Val := Unshare (Val, Instance_Pool);
      Val.Typ := Unshare (Val.Typ, Instance_Pool);

      case Val.Val.Kind is
         when Value_Const
            | Value_Alias =>
            Cst := Val;
         when others =>
            if Is_Static (Val.Val) then
               if Synth.Flags.Flag_Simulation then
                  Cst := Val;
               else
                  --  For synthesis, add a Value_Const to try to reuse the
                  --  net.
                  Cst := Create_Value_Const (Val, Decl, Instance_Pool);
               end if;
            else
               if not Is_Subprg then
                  Error_Msg_Synth
                    (Syn_Inst, Decl, "signals cannot be used in default value "
                     & "of this constant");
               end if;
               Cst := Val;
            end if;
      end case;
      Create_Object_Force (Syn_Inst, First_Decl, Cst);
      Release_Expr_Pool (Marker);
   end Synth_Constant_Declaration;

   procedure Synth_Attribute_Specification
     (Syn_Inst : Synth_Instance_Acc; Spec : Node)
   is
      Attr_Decl : constant Node :=
        Get_Named_Entity (Get_Attribute_Designator (Spec));
      Marker : Mark_Type;
      Value : Node;
      Val : Valtyp;
      Val_Type : Type_Acc;
   begin
      Mark_Expr_Pool (Marker);
      Val_Type := Get_Subtype_Object (Syn_Inst, Get_Type (Attr_Decl));
      Value := Get_Attribute_Value_Spec_Chain (Spec);
      while Value /= Null_Iir loop
         --  2. The expression is evaluated to determine the value
         --     of the attribute.
         --     It is an error if the value of the expression does not
         --     belong to the subtype of the attribute; if the
         --     attribute is of an array type, then an implicit
         --     subtype conversion is first performed on the value,
         --     unless the attribute's subtype indication denotes an
         --     unconstrained array type.
         Val := Synth_Expression_With_Type
           (Syn_Inst, Get_Expression (Spec), Val_Type);
         --  Check_Constraints (Instance, Val, Attr_Type, Decl);

         --  3. A new instance of the designated attribute is created
         --     and associated with each of the affected items.
         --
         --  4. Each new attribute instance is assigned the value of
         --     the expression.
         Val := Unshare (Val, Instance_Pool);
         Val.Typ := Unshare (Val.Typ, Instance_Pool);
         Create_Object (Syn_Inst, Value, Val);

         Release_Expr_Pool (Marker);

         Value := Get_Spec_Chain (Value);
      end loop;
   end Synth_Attribute_Specification;

   procedure Synth_Concurrent_Package_Declaration
     (Parent_Inst : Synth_Instance_Acc; Pkg : Node; Top_Level : Boolean)
   is
      Syn_Inst : Synth_Instance_Acc;
   begin
      if Is_Uninstantiated_Package (Pkg) then
         --  Nothing to do (yet) for uninstantiated packages.
         return;
      end if;

      Syn_Inst := Get_Package_Object (Parent_Inst, Pkg);
      Set_Extra (Syn_Inst, Parent_Inst, No_Sname);

      Synth_Concurrent_Declarations
        (Syn_Inst, Get_Declaration_Chain (Pkg), Top_Level);
   end Synth_Concurrent_Package_Declaration;

   procedure Synth_Concurrent_Package_Body (Parent_Inst : Synth_Instance_Acc;
                                            Pkg : Node;
                                            Bod : Node;
                                            Top_Level : Boolean)
   is
      Pkg_Inst : Synth_Instance_Acc;
   begin
      if Is_Uninstantiated_Package (Pkg) then
         --  Nothing to do (yet) for uninstantiated packages.
         return;
      end if;

      Pkg_Inst := Get_Package_Object (Parent_Inst, Pkg);

      Synth_Concurrent_Declarations
        (Pkg_Inst, Get_Declaration_Chain (Bod), Top_Level);
   end Synth_Concurrent_Package_Body;

   procedure Synth_Concurrent_Package_Instantiation
     (Parent_Inst : Synth_Instance_Acc; Pkg : Node; Top_Level : Boolean)
   is
      Bod : constant Node := Get_Instance_Package_Body (Pkg);
      Sub_Inst : Synth_Instance_Acc;
   begin
      Sub_Inst := Get_Package_Object (Parent_Inst, Pkg);

      Synth_Concurrent_Declarations
        (Sub_Inst, Get_Declaration_Chain (Pkg), Top_Level);

      if Bod /= Null_Node then
         --  Macro expanded package instantiation.
         Synth_Concurrent_Declarations
           (Sub_Inst, Get_Declaration_Chain (Bod), Top_Level);
      else
         --  Shared body
         declare
            Uninst : constant Node := Get_Uninstantiated_Package_Decl (Pkg);
            Uninst_Bod : constant Node := Get_Package_Body (Uninst);
         begin
            Set_Uninstantiated_Scope (Sub_Inst, Uninst);
            --  Synth declarations of (optional) body.
            if Uninst_Bod /= Null_Node then
               Synth_Concurrent_Declarations
                 (Sub_Inst, Get_Declaration_Chain (Uninst_Bod), Top_Level);
            end if;
         end;
      end if;
   end Synth_Concurrent_Package_Instantiation;

   function Create_Protected_Object (Inst : Synth_Instance_Acc;
                                     Var : Node;
                                     Typ : Type_Acc) return Valtyp
   is
      use Elab.Memtype;
      Prev_Instance_Pool : constant Areapools.Areapool_Acc := Instance_Pool;
      Decl_Type : constant Node := Get_Type (Var);
      Bod : constant Node :=
        Vhdl.Sem_Inst.Get_Protected_Type_Body_Origin (Decl_Type);
      Obj_Inst : Synth_Instance_Acc;
      Obj_Hand : Protected_Index;
      Mem : Memory_Ptr;
      Parent : Synth_Instance_Acc;
      Decl : Node;
      Res : Valtyp;
      Last_Type : Node;
   begin
      --  Get instance scope.  Use the protected type definition as the
      --  instance for the body is the same, but the body can be shared in
      --  within an instantiated package.
      Parent := Get_Instance_By_Scope (Inst, Get_Parent_Scope (Decl_Type));

      Obj_Inst := Make_Elab_Instance (Parent, Var, Bod, Null_Node);
      Obj_Hand := Elab.Vhdl_Prot.Create (Obj_Inst);

      Instance_Pool := Global_Pool'Access;
      Decl := Get_Declaration_Chain (Bod);
      Last_Type := Null_Node;
      while Decl /= Null_Node loop
         case Get_Kind (Decl) is
            when Iir_Kind_Type_Declaration
              | Iir_Kind_Anonymous_Type_Declaration
              | Iir_Kind_Subtype_Declaration
              | Iir_Kind_Constant_Declaration
              | Iir_Kind_Variable_Declaration
              | Iir_Kind_File_Declaration
              | Iir_Kind_Package_Declaration
              | Iir_Kind_Package_Body
              | Iir_Kind_Function_Declaration
              | Iir_Kind_Procedure_Declaration =>
               Elab.Vhdl_Decls.Elab_Declaration (Obj_Inst, Decl, Last_Type);
            when Iir_Kind_Function_Body
              | Iir_Kind_Procedure_Body =>
               null;
            when others => Vhdl.Errors.Error_Kind ("create_protected_object",
                                                   Decl);
         end case;
         if Is_Error (Obj_Inst) then
            Set_Error (Inst);
            exit;
         end if;
         Decl := Get_Chain (Decl);
      end loop;

      Mem := Alloc_Memory (Typ, Instance_Pool);
      Write_Protected (Mem, Obj_Hand);

      Res := Create_Value_Memory ((Typ, Mem), Instance_Pool);
      Instance_Pool := Prev_Instance_Pool;

      return Res;
   end Create_Protected_Object;

   procedure Synth_Variable_Declaration (Syn_Inst : Synth_Instance_Acc;
                                         Decl : Node;
                                         Is_Subprg : Boolean)
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Def : constant Node := Get_Default_Value (Decl);
      Marker : Mark_Type;
      Init : Valtyp;
      Val : Valtyp;
      Obj_Typ : Type_Acc;
      Wid : Wire_Id;
   begin
      Obj_Typ := Elab_Declaration_Type (Syn_Inst, Decl);
      if Obj_Typ = null then
         return;
      end if;
      if Obj_Typ.Kind = Type_Protected then
         if not Synth.Flags.Flag_Simulation then
            Error_Msg_Synth
              (Syn_Inst, Decl, "protected type variable is not synthesizable");
            Set_Error (Syn_Inst);
            Init := No_Valtyp;
         else
            Init := Create_Protected_Object (Syn_Inst, Decl, Obj_Typ);
            Init := Unshare (Init, Instance_Pool);
         end if;
         Create_Object (Syn_Inst, Decl, Init);
         return;
      end if;

      Mark_Expr_Pool (Marker);
      if Obj_Typ.Wkind /= Wkind_Net
        and then not Get_Instance_Const (Syn_Inst)
      then
         Error_Msg_Synth
           (Syn_Inst, Decl, "variable with access type is not synthesizable");
         --  FIXME: use a poison value ?
         Init := Create_Value_Default (Obj_Typ);
         Init := Unshare (Init, Instance_Pool);
         Create_Object (Syn_Inst, Decl, Init);
      else
         if Is_Valid (Def) then
            Init := Synth_Expression_With_Type (Syn_Inst, Def, Obj_Typ);
            Init := Synth_Subtype_Conversion
              (Syn_Inst, Init, Obj_Typ, True, Decl);
            if Init = No_Valtyp then
               Set_Error (Syn_Inst);
               Release_Expr_Pool (Marker);
               return;
            end if;
            if not Is_Subprg
              and then not Is_Static (Init.Val)
            then
               Error_Msg_Synth
                 (Syn_Inst, Decl, "signals cannot be used in default value of "
                    & "this variable");
            end if;
         else
            Init := Create_Value_Default (Obj_Typ);
         end if;
         if Get_Instance_Const (Syn_Inst) then
            Init := Strip_Alias_Const (Init);
            Init := Unshare (Init, Instance_Pool);
            Create_Object (Syn_Inst, Decl, Init);
         else
            Val := Create_Var_Wire (Syn_Inst, Decl, Wire_Variable, Init);
            Create_Object (Syn_Inst, Decl, Val);
            Wid := Get_Value_Wire (Val.Val);
            if Is_Subprg then
               if Is_Static (Init.Val) then
                  --  FIXME: use global pool for shared variables ?
                  Phi_Assign_Static
                    (Wid, Unshare (Get_Memtyp (Init), Wireval_Pool'Access));
               else
                  Phi_Assign_Net (Ctxt, Wid, Get_Net (Ctxt, Init), 0);
               end if;
            end if;
         end if;
      end if;
      Release_Expr_Pool (Marker);
   end Synth_Variable_Declaration;

   procedure Synth_Shared_Variable_Declaration (Syn_Inst : Synth_Instance_Acc;
                                                Decl : Node;
                                                Top_Level : Boolean)
   is
      Marker : Mark_Type;
      Init : Valtyp;
      Val : Valtyp;
   begin
      Init := Get_Value (Syn_Inst, Decl);
      if Init.Typ.Kind = Type_Protected then
         Error_Msg_Synth (Syn_Inst, Decl, "protected type not supported");
         Set_Error (Syn_Inst);
         return;
      end if;
      if Top_Level then
         Error_Msg_Synth
           (Syn_Inst, Decl, "share variable not allows in top-level packages");
         Set_Error (Syn_Inst);
         return;
      end if;

      --  Variables are always initialized during elaboration.
      pragma Assert (Init.Val /= null);
      if False and then Init.Val = null then
         Mark_Expr_Pool (Marker);
         Init := Create_Value_Default (Init.Typ);
         Init := Unshare (Init, Instance_Pool);
         Release_Expr_Pool (Marker);
      end if;

      Val := Create_Var_Wire (Syn_Inst, Decl, Wire_Variable, Init);
      Mutate_Object (Syn_Inst, Decl, Val);
   end Synth_Shared_Variable_Declaration;

   procedure Synth_Signal_Declaration (Syn_Inst : Synth_Instance_Acc;
                                       Decl : Node)
   is
      Prev : Valtyp;
      Init : Valtyp;
      Val : Valtyp;
   begin
      if Get_Kind (Get_Parent (Decl)) = Iir_Kind_Package_Declaration then
         Error_Msg_Synth
           (Syn_Inst, Decl, "signals in packages are not supported");
         return;
      end if;

      Prev := Get_Value (Syn_Inst, Decl);
      if Prev.Val.Init = null then
         Init := (Prev.Typ, null);
      else
         Init := (Prev.Typ, Prev.Val.Init);
      end if;

      Val := Create_Var_Wire (Syn_Inst, Decl, Wire_Signal, Init);
      Replace_Signal (Syn_Inst, Decl, Val);
   end Synth_Signal_Declaration;

   procedure Synth_Object_Alias_Declaration
     (Syn_Inst : Synth_Instance_Acc; Decl : Node)
   is
      Ctxt : constant Context_Acc := Get_Build (Syn_Inst);
      Atype : Node;
      Name : constant Node := Get_Name (Decl);
      Marker : Mark_Type;
      Off : Value_Offsets;
      Res : Valtyp;
      Obj_Typ : Type_Acc;
      Base : Valtyp;
      Typ : Type_Acc;
   begin
      Mark_Expr_Pool (Marker);

      if Get_Kind (Name) in Iir_Kinds_External_Name then
         Atype := Get_Declaration_Type (Name);
         Base := Elab.Vhdl_Expr.Exec_External_Name (Syn_Inst, Name);
         Off := No_Value_Offsets;
         Typ := Base.Typ;
      else
         Atype := Get_Declaration_Type (Decl);
         Vhdl_Stmts.Synth_Object_Name (Syn_Inst, Name, Base, Typ, Off);
      end if;

      --  In case of error (in particular invalid external names)
      if Base = No_Valtyp then
         Set_Error (Syn_Inst);
         Release_Expr_Pool (Marker);
         return;
      end if;

      if Base.Val.Kind = Value_Net then
         --  Object is a net if it is not writable.  Extract the
         --  bits for the alias.
         Res := Create_Value_Net
           (Build2_Extract
              (Ctxt, Get_Value_Net (Base.Val), Off.Net_Off, Typ.W, +Decl),
            Typ);
      else
         Res := Create_Value_Alias (Base, Off, Typ, Expr_Pool'Access);
      end if;

      --  Subtype indication may not be present.
      if Atype /= Null_Node then
         if Get_Kind (Name) not in Iir_Kinds_External_Name
           or else
              Get_Kind (Get_Parent (Decl)) not in Iir_Kinds_Subprogram_Body
         then
            Synth_Subtype_Indication (Syn_Inst, Atype);
         else
            --  In a subprogram, there is an implicit declaration for the
            --  external name, so its subtype is already elaborated.
            null;
         end if;
         Obj_Typ := Get_Subtype_Object (Syn_Inst, Atype);
      else
         Obj_Typ := null;
      end if;

      if Obj_Typ /= null
        and then Obj_Typ.Kind not in Type_Scalars
      then
         --  Reshape composite types
         --  (but not scalar, as it will suppress the alias of the value is
         --   constant - humm).
         Res := Synth_Subtype_Conversion (Syn_Inst, Res, Obj_Typ, True, Decl);
      end if;
      Res.Typ := Unshare (Res.Typ, Instance_Pool);
      Res := Unshare (Res, Instance_Pool);
      Release_Expr_Pool (Marker);
      Create_Object (Syn_Inst, Decl, Res);
   end Synth_Object_Alias_Declaration;

   procedure Synth_Concurrent_External_Name
     (Inst : Synth_Instance_Acc; Decl : Node; Name : Node)
   is
      Prev_Instance_Pool : constant Areapools.Areapool_Acc := Instance_Pool;
      Marker : Mark_Type;

      Prev : Valtyp;
      Res : Valtyp;
      Name_Typ : Type_Acc;
   begin
      Mark_Expr_Pool (Marker);
      Instance_Pool := Global_Pool'Access;

      Prev := Get_Value (Inst, Decl);

      --  Resolve the external name.
      Res := Elab.Vhdl_Expr.Exec_External_Name (Inst, Name);

      if Res /= No_Valtyp then
         --  Rewrite the external name as an alias.
         Name_Typ := Prev.Typ;
         case Res.Val.Kind is
            when Value_Signal
              | Value_Memory
              | Value_Net =>
               Prev.Val.all := (Kind => Value_Alias,
                                A_Obj => Res.Val,
                                A_Typ => Res.Typ,
                                A_Off => No_Value_Offsets);
            when others => raise Internal_Error;
         end case;

         --  Subtype conversion.
         --  The type of the external name is Res.Typ, and the target type is
         --  in Prev.Typ.  Need to do some gymnastic.
         Prev.Typ := Res.Typ;
         Prev := Elab.Vhdl_Expr.Exec_Subtype_Conversion
           (Prev, Name_Typ, True, Name);
--         Convert_Type_Width (Prev.Typ);
         Prev.Typ := Unshare (Prev.Typ, Instance_Pool);

         Mutate_Object (Inst, Decl, Prev);
      end if;

      Instance_Pool := Prev_Instance_Pool;
      Release_Expr_Pool (Marker);
   end Synth_Concurrent_External_Name;

   procedure Synth_Concurrent_Object_Alias_Declaration
     (Syn_Inst : Synth_Instance_Acc; Decl : Node)
   is
      Marker : Mark_Type;
      Val : Valtyp;
      Aval : Valtyp;
      Obj : Value_Acc;
      Name : Node;
      Base : Node;
      Off : Uns32;
   begin
      Val := Get_Value (Syn_Inst, Decl);
      pragma Assert (Val.Val.Kind = Value_Alias);
      Obj := Val.Val.A_Obj;
      if Obj.Kind /= Value_Signal then
         return;
      end if;

      --  A signal must have been changed to a wire or a net, but the
      --  aliases have not been updated.  Update here.
      Name := Get_Name (Decl);
      if Get_Kind (Name) in Iir_Kinds_External_Name then
         Synth_Concurrent_External_Name (Syn_Inst, Decl, Name);
         return;
      end if;

      --  Root of the alias (handle alias of alias).
      loop
         Base := Get_Base_Name (Name);
         exit when Get_Kind (Base) /= Iir_Kind_Object_Alias_Declaration;
         Name := Get_Name (Base);
      end loop;

      Mark_Expr_Pool (Marker);

      Aval := Synth_Expression (Syn_Inst, Base);

      Off := Val.Val.A_Off.Net_Off;

      --  Handle alias of alias here.
      if Aval.Val.Kind = Value_Alias then
         Aval := (Aval.Val.A_Typ, Aval.Val.A_Obj);
      end if;

      if Aval.Val.Kind = Value_Net then
         --  Object is a net if it is not writable.  Extract the
         --  bits for the alias.
         Aval := (Val.Typ,
                  Create_Value_Net (Build2_Extract
                                      (Get_Build (Syn_Inst),
                                       Get_Value_Net (Aval.Val),
                                       Off, Val.Typ.W, +Decl),
                                      Instance_Pool));
         Val.Val.A_Off := (0, 0);
      else
         Aval := Unshare (Aval, Instance_Pool);
      end if;
      Val.Val.A_Obj := Aval.Val;

      Release_Expr_Pool (Marker);
   end Synth_Concurrent_Object_Alias_Declaration;

   --  For declarations of subprograms or processes.
   procedure Synth_Declaration (Syn_Inst : Synth_Instance_Acc;
                                Decl : Node;
                                Is_Subprg : Boolean;
                                Last_Type : in out Node)
   is
      Marker : Mark_Type;
   begin
      Mark_Expr_Pool (Marker);

      case Get_Kind (Decl) is
         when Iir_Kind_Variable_Declaration =>
            Synth_Variable_Declaration (Syn_Inst, Decl, Is_Subprg);
         when Iir_Kind_Constant_Declaration =>
            Synth_Constant_Declaration (Syn_Inst, Decl, Is_Subprg, Last_Type);
         when Iir_Kind_Object_Alias_Declaration =>
            Synth_Object_Alias_Declaration (Syn_Inst, Decl);
         when Iir_Kind_Procedure_Declaration
            | Iir_Kind_Function_Declaration =>
            Elab_Subprogram_Declaration (Syn_Inst, Decl);
         when Iir_Kind_Procedure_Body
            | Iir_Kind_Function_Body =>
            null;
         when Iir_Kind_Non_Object_Alias_Declaration =>
            null;
         when Iir_Kind_Attribute_Declaration =>
            --  Nothing to do: the type is a type_mark, not a subtype
            --  indication.
            null;
         when Iir_Kind_Attribute_Specification =>
            Synth_Attribute_Specification (Syn_Inst, Decl);
         when Iir_Kind_Type_Declaration =>
            Elab_Type_Definition (Syn_Inst, Get_Type_Definition (Decl));
         when Iir_Kind_Anonymous_Type_Declaration =>
            Elab_Anonymous_Type_Definition
              (Syn_Inst, Get_Type_Definition (Decl),
               Get_Subtype_Definition (Decl));
         when Iir_Kind_Subtype_Declaration =>
            declare
               T : Type_Acc;
            begin
               T := Elab_Declaration_Type (Syn_Inst, Decl);
               pragma Unreferenced (T);
            end;
         when Iir_Kind_Component_Declaration =>
            null;
         when Iir_Kind_File_Declaration =>
            Elab.Vhdl_Decls.Elab_File_Declaration (Syn_Inst, Decl);
         when Iir_Kind_Protected_Type_Body =>
            null;
         when Iir_Kind_Psl_Default_Clock =>
            --  Ignored; directly used by PSL directives.
            null;
         when Iir_Kind_Use_Clause =>
            null;
         when Iir_Kind_Configuration_Specification =>
            null;
         when Iir_Kind_Attribute_Implicit_Declaration =>
            Elab.Vhdl_Decls.Elab_Attribute_Implicit_Declaration
              (Syn_Inst, Decl);
         when Iir_Kind_Group_Template_Declaration
           | Iir_Kind_Group_Declaration =>
            null;

         when Iir_Kind_Package_Declaration =>
            declare
               Pkg_Inst : Synth_Instance_Acc;
            begin
               if Is_Uninstantiated_Package (Decl) then
                  --  Nothing to do (yet) for uninstantiated packages.
                  return;
               end if;

               Pkg_Inst := Create_Package_Instance (Syn_Inst, Decl);

               Synth_Declarations
                 (Pkg_Inst, Get_Declaration_Chain (Decl), Is_Subprg);
            end;

         when Iir_Kind_Package_Body =>
            declare
               Spec : constant Node := Get_Package (Decl);
               Pkg_Inst : Synth_Instance_Acc;
            begin
               if Is_Uninstantiated_Package (Spec) then
                  --  Nothing to do (yet) for uninstantiated packages.
                  return;
               end if;

               Pkg_Inst := Get_Package_Object (Syn_Inst, Spec);

               Synth_Declarations
                 (Pkg_Inst, Get_Declaration_Chain (Decl), Is_Subprg);
            end;

         when Iir_Kind_Package_Instantiation_Declaration =>
            declare
               Pkg_Inst : Synth_Instance_Acc;
               Bod : Node;
            begin
               Elab.Vhdl_Insts.Elab_Package_Instantiation_Assoc
                 (Syn_Inst, Decl, Pkg_Inst, Bod);
               Synth_Declarations
                 (Pkg_Inst, Get_Declaration_Chain (Decl), Is_Subprg);
               if Bod /= Null_Node then
                  Synth_Declarations
                    (Pkg_Inst, Get_Declaration_Chain (Bod), Is_Subprg);
               end if;
            end;

         when Iir_Kind_Suspend_State_Declaration =>
            declare
               Val : Valtyp;
               Typ : Type_Acc;
            begin
               --  Use Integer for suspend state.  Just to get a size.
               Typ := Get_Subtype_Object
                 (Syn_Inst, Vhdl.Std_Package.Integer_Subtype_Definition);
               Current_Pool := Instance_Pool;
               Val := Create_Value_Memtyp (Create_Memory_Zero (Typ));
               Current_Pool := Expr_Pool'Access;
               Create_Object (Syn_Inst, Decl, Val);
            end;

         when others => Vhdl.Errors.Error_Kind ("synth_declaration", Decl);
      end case;

      pragma Assert (Areapools.Is_At_Mark (Expr_Pool, Marker));
   end Synth_Declaration;

   procedure Synth_Declarations (Syn_Inst : Synth_Instance_Acc;
                                 Decls : Node;
                                 Is_Subprg : Boolean := False)
   is
      Decl : Node;
      Last_Type : Node;
   begin
      Last_Type := Null_Node;
      Decl := Decls;
      while Is_Valid (Decl) loop
         Synth_Declaration (Syn_Inst, Decl, Is_Subprg, Last_Type);

         exit when Is_Error (Syn_Inst);

         Decl := Get_Chain (Decl);
      end loop;
   end Synth_Declarations;

   --  Return True iff N is connected to an inout port of a sub-instance.
   function Is_Connected_To_Inout (N : Net) return Boolean
   is
      use Netlists.Gates;
      Snk : Input;
      Inst : Instance;
      Smod : Module;
   begin
      Snk := Get_First_Sink (N);
      while Snk /= No_Input loop
         Inst := Get_Input_Parent (Snk);
         Smod := Get_Module (Inst);

         if Get_Id (Smod) = Id_Extract
           or else Get_Id (Smod) in Concat_Module_Id
         then
            --  Handle parts, ports of record and individual associations.
            if Is_Connected_To_Inout (Get_Output (Inst, 0)) then
               return True;
            end if;
         elsif Get_Input_Idx (Snk) < Get_Nbr_Inputs (Smod)
           and then Get_Inout_Flag (Smod, Get_Input_Idx (Snk))
         then
            --  Note: the number of inputs of some gates (like pmux) is not
            --  fixed; the extra ones are not described by the module.
            return True;
         end if;

         Snk := Get_Next_Sink (Snk);
      end loop;
      return False;
   end Is_Connected_To_Inout;

   --  Finalize a variable or a signal.
   procedure Finalize_Signal_Wire (Syn_Inst : Synth_Instance_Acc;
                                   Decl : Node;
                                   Vt : in out Valtyp)
   is
      use Netlists.Gates;
      Gate_Net : Net;
      Gate : Instance;
      Drv : Net;
      Def_Val : Net;
      W : Wire_Id;
      Mid : Module_Id;
   begin
      if Vt = No_Valtyp then
         pragma Assert (Is_Error (Syn_Inst));
         return;
      end if;
      if Vt.Val.Kind /= Value_Wire then
         --  Could be a net for in ports.
         --  Could be a static value for a variable of type file.
         return;
      end if;

      W := Get_Value_Wire (Vt.Val);

      Finalize_Assignment (Get_Build (Syn_Inst), W);

      Gate_Net := Get_Wire_Gate (W);

      Free_Wire (W);

      --  Replace the wire with a net so that external names can refer to it.
      Vt := (Vt.Typ, Create_Value_Net (Gate_Net, Process_Pool'Access));

      Gate := Get_Net_Parent (Gate_Net);
      Mid := Get_Id (Gate);
      Drv := Get_Input_Net (Gate, 0);
      case Mid is
         when Id_Signal
            | Id_Output
            | Id_Inout =>
            Def_Val := No_Net;
         when Id_Isignal
            | Id_Ioutput =>
            Def_Val := Get_Input_Net (Gate, 1);
         when Id_Iinout
           | Id_Ioport =>
            Def_Val := Get_Input_Net (Gate, 2);
         when others => raise Internal_Error; --  Todo: output ?
      end case;

      if Drv = No_Net then
         if Mid in Id_Inout | Id_Iinout | Id_Signal | Id_Isignal
           and then Is_Connected_To_Inout (Gate_Net)
         then
            --  Consider inout ports and signals as driven if they are
            --  connected to an inout port of a sub-instance.
            return;
         end if;

         --  Undriven signals.
         if Is_Connected (Gate_Net) then
            --  No warning if the signal is not used.
            --  TODO: maybe simply remove it.
            if Def_Val = No_Net then
               Warning_Msg_Synth
                 (Warnid_Nowrite, +Decl,
                  "%n is never assigned and has no default value", +Decl);
            else
               Warning_Msg_Synth
                 (Warnid_Nowrite, +Decl, "%n is never assigned", +Decl);
            end if;
         end if;
         if Def_Val = No_Net then
            declare
               Marker : Mark_Type;
               Init : Valtyp;
            begin
               Mark_Expr_Pool (Marker);
               --  Use default value for the type.
               Init := Create_Value_Default (Vt.Typ);
               Def_Val := Get_Net (Get_Build (Syn_Inst), Init);
               Release_Expr_Pool (Marker);
            end;
         end if;

         --  The value of an undriven signal is its initial value.
         Connect (Get_Input (Gate, 0), Def_Val);
      end if;
   end Finalize_Signal_Wire;

   --  Finalize a variable or a signal.
   procedure Finalize_Signal (Syn_Inst : Synth_Instance_Acc; Decl : Node)
   is
      Vt : Valtyp;
   begin
      Vt := Get_Value (Syn_Inst, Decl);
      Finalize_Signal_Wire (Syn_Inst, Decl, Vt);

      --  Replace the wire with a net so that external names can refer to it.
      if Vt.Val /= null then
         Mutate_Object (Syn_Inst, Decl, Vt);
      end if;
   end Finalize_Signal;

   procedure Finalize_Record_Interface_View (Syn_Inst : Synth_Instance_Acc;
                                             View : Node;
                                             Reversed : Boolean;
                                             Vt : Valtyp);

   procedure Finalize_Array_Interface_View (Syn_Inst : Synth_Instance_Acc;
                                            View : Node;
                                            Reversed : Boolean;
                                            Vt : Valtyp)
   is
      Sub_Vt : Valtyp;
   begin
      Sub_Vt.Typ := Get_Array_Element_Multidim (Vt.Typ);
      for I in Vt.Val.Arr.E'Range loop
         Sub_Vt.Val := Vt.Val.Arr.E (I);
         Finalize_Record_Interface_View (Syn_Inst, View, Reversed, Sub_Vt);
      end loop;
   end Finalize_Array_Interface_View;

   procedure Finalize_Record_Interface_View (Syn_Inst : Synth_Instance_Acc;
                                             View : Node;
                                             Reversed : Boolean;
                                             Vt : Valtyp)
   is
      Def_List : constant Iir_Flist :=
        Get_Elements_Definition_List (View);
      View_El : Node;
      Pkind : Port_Kind;
      Idx : Iir_Index32;
      El_Vt : Valtyp;
   begin
      for I in Flist_First .. Flist_Last (Def_List) loop
         View_El := Get_Nth_Element (Def_List, I);
         Idx := Iir_Index32 (I + 1);
         El_Vt := (Typ => Vt.Typ.Rec.E (Idx).Typ, Val => Vt.Val.Arr.E (Idx));
         case Get_Kind (View_El) is
            when Iir_Kind_Simple_Mode_View_Element =>
               Pkind := Mode_To_Port_Kind (Get_Mode (View_El), Reversed);
               case Pkind is
                  when Port_In =>
                     null;
                  when Port_Out
                    | Port_Inout =>
                     Finalize_Signal_Wire (Syn_Inst, View, El_Vt);
               end case;
            when Iir_Kind_Record_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Finalize_Record_Interface_View
                    (Syn_Inst, Sub_Ind, Reversed xor Sub_Reversed, El_Vt);
               end;
            when Iir_Kind_Array_Mode_View_Element =>
               declare
                  Sub_Ind : Node;
                  Sub_Reversed : Boolean;
               begin
                  Extract_Mode_View_Decl
                    (Get_Mode_View_Name (View_El), Sub_Ind, Sub_Reversed);
                  Finalize_Array_Interface_View
                    (Syn_Inst, Sub_Ind, Reversed xor Sub_Reversed, El_Vt);
               end;
            when others => Vhdl.Errors.Error_Kind
               ("finalize_record_interface_view", View_El);
         end case;
         Vt.Val.Arr.E (Idx) := El_Vt.Val;
      end loop;
   end Finalize_Record_Interface_View;

   procedure Finalize_Interface_View
     (Syn_Inst : Synth_Instance_Acc; Decl : Node)
   is
      Ind : constant Node := Get_Mode_View_Indication (Decl);
      Vt : Valtyp;
      View : Node;
      Reversed : Boolean;
   begin
      Vt := Get_Value (Syn_Inst, Decl);
      if Vt = No_Valtyp then
         pragma Assert (Is_Error (Syn_Inst));
         return;
      end if;

      Extract_Mode_View_Decl (Get_Name (Ind), View, Reversed);

      case Get_Kind (Ind) is
         when Iir_Kind_Record_Mode_View_Indication =>
            Finalize_Record_Interface_View (Syn_Inst, View, Reversed, Vt);
         when Iir_Kind_Array_Mode_View_Indication =>
            Finalize_Array_Interface_View (Syn_Inst, View, Reversed, Vt);
         when others => Vhdl.Errors.Error_Kind
            ("finalize_interface_view", Ind);
      end case;
   end Finalize_Interface_View;

   procedure Finalize_Declaration
     (Syn_Inst : Synth_Instance_Acc; Decl : Node; Is_Subprg : Boolean) is
   begin
      case Get_Kind (Decl) is
         when Iir_Kind_Variable_Declaration
           | Iir_Kind_Interface_Variable_Declaration =>
            if not Get_Instance_Const (Syn_Inst) then
               Finalize_Signal (Syn_Inst, Decl);
            else
               --  TODO: finalize protected object
               null;
            end if;
         when Iir_Kind_Constant_Declaration =>
            null;
         when Iir_Kind_Signal_Declaration
            | Iir_Kind_Interface_Signal_Declaration =>
            pragma Assert (not Is_Subprg);
            Finalize_Signal (Syn_Inst, Decl);
         when Iir_Kind_Interface_View_Declaration =>
            pragma Assert (not Is_Subprg);
            Finalize_Interface_View (Syn_Inst, Decl);
         when Iir_Kind_Object_Alias_Declaration =>
            null;
         when Iir_Kind_Procedure_Declaration
           | Iir_Kind_Function_Declaration =>
            null;
         when Iir_Kind_Procedure_Body
           | Iir_Kind_Function_Body =>
            null;
         when Iir_Kind_Non_Object_Alias_Declaration
            | Iir_Kind_Attribute_Declaration
            | Iir_Kind_Attribute_Specification
            | Iir_Kind_Type_Declaration
            | Iir_Kind_Anonymous_Type_Declaration
            | Iir_Kind_Subtype_Declaration
            | Iir_Kind_Component_Declaration =>
            null;
         when Iir_Kind_File_Declaration =>
            Elab.Vhdl_Files.Finalize_File (Syn_Inst, Decl);
         when Iir_Kind_Configuration_Specification =>
            null;
         when Iir_Kind_Psl_Default_Clock =>
            --  Ignored; directly used by PSL directives.
            null;
         when Iir_Kind_Attribute_Implicit_Declaration =>
            --  Not supported by synthesis.
            null;
         when Iir_Kind_Protected_Type_Body =>
            null;

         when Iir_Kind_Package_Declaration =>
            declare
               Pkg_Inst : Synth_Instance_Acc;
            begin
               if Is_Uninstantiated_Package (Decl) then
                  --  Nothing to do (yet) for uninstantiated packages.
                  return;
               end if;

               Pkg_Inst := Get_Package_Object (Syn_Inst, Decl);

               Finalize_Declarations
                 (Pkg_Inst, Get_Declaration_Chain (Decl), Is_Subprg);
            end;

         when Iir_Kind_Package_Body =>
            declare
               Spec : constant Node := Get_Package (Decl);
               Pkg_Inst : Synth_Instance_Acc;
            begin
               if Is_Uninstantiated_Package (Spec) then
                  --  Nothing to do (yet) for uninstantiated packages.
                  return;
               end if;

               Pkg_Inst := Get_Package_Object (Syn_Inst, Spec);

               Finalize_Declarations
                 (Pkg_Inst, Get_Declaration_Chain (Decl), Is_Subprg);
            end;

         when Iir_Kind_Package_Instantiation_Declaration =>
            --  TODO: also finalize ?
            null;
         when Iir_Kind_Disconnection_Specification =>
            null;
         when Iir_Kind_Use_Clause =>
            null;
         when Iir_Kind_Suspend_State_Declaration =>
            null;
         when others => Vhdl.Errors.Error_Kind ("finalize_declaration", Decl);
      end case;
   end Finalize_Declaration;

   procedure Finalize_Declarations (Syn_Inst : Synth_Instance_Acc;
                                    Decls : Node;
                                    Is_Subprg : Boolean := False)
   is
      Decl : Node;
   begin
      Decl := Decls;
      while Is_Valid (Decl) loop
         Finalize_Declaration (Syn_Inst, Decl, Is_Subprg);

         Decl := Get_Chain (Decl);
      end loop;
   end Finalize_Declarations;

   procedure Synth_Concurrent_Declaration (Syn_Inst : Synth_Instance_Acc;
                                           Decl : Node;
                                           Top_Level : Boolean) is
   begin
      case Get_Kind (Decl) is
         when Iir_Kind_Signal_Declaration =>
            Synth_Signal_Declaration (Syn_Inst, Decl);
         when Iir_Kind_Variable_Declaration =>
            Synth_Shared_Variable_Declaration (Syn_Inst, Decl, Top_Level);
         when Iir_Kind_Constant_Declaration
           | Iir_Kind_Function_Declaration
           | Iir_Kind_Function_Body
           | Iir_Kind_Function_Instantiation_Declaration
           | Iir_Kind_Procedure_Declaration
           | Iir_Kind_Procedure_Body
           | Iir_Kind_Procedure_Instantiation_Declaration
           | Iir_Kind_Subprogram_Instantiation_Body
           | Iir_Kind_Type_Declaration
           | Iir_Kind_Protected_Type_Body
           | Iir_Kind_Anonymous_Type_Declaration
           | Iir_Kind_Subtype_Declaration
           | Iir_Kind_Component_Declaration
           | Iir_Kind_File_Declaration
           | Iir_Kind_Attribute_Declaration
           | Iir_Kind_Configuration_Specification
           | Iir_Kind_Psl_Default_Clock
           | Iir_Kind_Non_Object_Alias_Declaration
           | Iir_Kind_Mode_View_Declaration
           | Iir_Kind_Use_Clause =>
            --  Fully handled during elaboration.
            null;
         when Iir_Kind_Object_Alias_Declaration =>
            Synth_Concurrent_Object_Alias_Declaration (Syn_Inst, Decl);
         when Iir_Kind_Attribute_Specification =>
            null;
         when Iir_Kind_Package_Instantiation_Declaration =>
            Synth_Concurrent_Package_Instantiation (Syn_Inst, Decl, Top_Level);
         when Iir_Kind_Attribute_Implicit_Declaration =>
            --  Error will be printed when the attribute is used.
            null;
         when Iir_Kind_Disconnection_Specification =>
            --  Only for guarded assignments and null transactions, which are
            --  not supported.
            null;
         when others => Vhdl.Errors.Error_Kind ("synth_concurrent_declaration",
                                                Decl);
      end case;
      pragma Assert (Is_Expr_Pool_Empty);
   end Synth_Concurrent_Declaration;

   procedure Synth_Concurrent_Declarations (Syn_Inst : Synth_Instance_Acc;
                                            Decls : Node;
                                            Top_Level : Boolean)
   is
      Decl : Node;
   begin
      Decl := Decls;
      while Decl /= Null_Node loop
         Synth_Concurrent_Declaration (Syn_Inst, Decl, Top_Level);
         Decl := Get_Chain (Decl);
      end loop;
   end Synth_Concurrent_Declarations;
end Synth.Vhdl_Decls;
