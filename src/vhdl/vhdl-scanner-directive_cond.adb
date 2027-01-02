--  Lexical analysis for conditional analysis directives.
--  Copyright (C) 2027 Tristan Gingold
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

with Tables;
with Version;

--  The grammar below is the one written in the sources of nvc (src/scan.c of
--  https://github.com/nickg/nvc), it was not checked against the text of
--  IEEE 1076-2019.

separate (Vhdl.Scanner)
package body Directive_Cond is
   --  An `if block, from `if to `end.
   type Cond_Block is record
      --  Location of the `if, for error messages.
      Loc : Location_Type;

      --  True if a branch has been selected, so the next ones are skipped.
      Selected : Boolean;

      --  True after `else.
      Has_Else : Boolean;
   end record;

   --  The blocks around the current position.  The number of blocks is in
   --  Current_Context.Cond_Depth.
   package Cond_Blocks is new Tables
     (Table_Component_Type => Cond_Block,
      Table_Index_Type => Natural,
      Table_Low_Bound => 1,
      Table_Initial => 8);

   --  Value of an expression.
   type Cond_Value is (Cond_False, Cond_True, Cond_Error);

   To_Cond_Value : constant array (Boolean) of Cond_Value :=
     (False => Cond_False, True => Cond_True);

   --  Enter a block.  Its location is the one of the current directive.
   procedure Push_Block (Selected : Boolean) is
   begin
      Current_Context.Cond_Depth := Current_Context.Cond_Depth + 1;
      Cond_Blocks.Set_Last (Current_Context.Cond_Depth);
      Cond_Blocks.Table (Current_Context.Cond_Depth) :=
        (Loc => Get_Token_Location,
         Selected => Selected,
         Has_Else => False);
   end Push_Block;

   --  Return the value of identifier ID.
   function Get_Value (Id : Name_Id) return String
   is
      use Std_Names;
   begin
      case Id is
         when Name_Vhdl_Version =>
            case Vhdl_Std is
               when Vhdl_87 =>
                  return "1987";
               when Vhdl_93 =>
                  return "1993";
               when Vhdl_00 =>
                  return "2000";
               when Vhdl_02 =>
                  return "2002";
               when Vhdl_08 =>
                  return "2008";
               when Vhdl_19 =>
                  return "2019";
            end case;
         when Name_Tool_Type =>
            if Flag_Synthesis then
               return "SYNTHESIS";
            else
               return "SIMULATION";
            end if;
         when Name_Tool_Vendor =>
            return "https://github.com/ghdl/ghdl";
         when Name_Tool_Name =>
            return "GHDL";
         when Name_Tool_Edition =>
            return "GPL";
         when Name_Tool_Version =>
            return Version.Ghdl_Ver;
         when others =>
            --  The value of an identifier that is not defined is an empty
            --  string.
            return "";
      end case;
   end Get_Value;

   function Eval_Expression return Cond_Value;

   --  Scan and evaluate an expression within parentheses.
   function Eval_Parenthesis return Cond_Value
   is
      Res : Cond_Value;
   begin
      Skip_Spaces;
      if Source (Pos) /= '(' then
         Error_Msg_Scan ("'(' expected after 'not'");
         return Cond_Error;
      end if;

      --  Eat '('.
      Pos := Pos + 1;

      Res := Eval_Expression;
      if Res = Cond_Error then
         return Cond_Error;
      end if;

      Skip_Spaces;
      if Source (Pos) /= ')' then
         Error_Msg_Scan ("')' expected in conditional analysis expression");
         return Cond_Error;
      end if;

      --  Eat ')'.
      Pos := Pos + 1;

      return Res;
   end Eval_Parenthesis;

   --  conditional_analysis_relation ::=
   --      ( conditional_analysis_expression )
   --    | not ( conditional_analysis_expression )
   --    | conditional_analysis_identifier = string_literal
   --    | conditional_analysis_identifier /= string_literal
   --    | conditional_analysis_identifier < string_literal
   --    | conditional_analysis_identifier <= string_literal
   --    | conditional_analysis_identifier > string_literal
   --    | conditional_analysis_identifier >= string_literal
   function Eval_Relation return Cond_Value
   is
      type Relation_Type is (Rel_Eq, Rel_Ne, Rel_Lt, Rel_Le, Rel_Gt, Rel_Ge);
      Rel : Relation_Type;
      Id : Name_Id;
   begin
      Skip_Spaces;

      if Source (Pos) = '(' then
         return Eval_Parenthesis;
      end if;

      if Characters_Kind (Source (Pos)) not in Letter then
         Error_Msg_Scan ("identifier expected in conditional analysis "
                           & "expression");
         return Cond_Error;
      end if;

      Scan_Identifier (False);
      if Current_Token /= Tok_Identifier then
         Error_Msg_Scan ("identifier expected in conditional analysis "
                           & "expression");
         return Cond_Error;
      end if;
      Id := Current_Identifier;

      if Id = Std_Names.Name_Not then
         case Eval_Parenthesis is
            when Cond_False =>
               return Cond_True;
            when Cond_True =>
               return Cond_False;
            when Cond_Error =>
               return Cond_Error;
         end case;
      end if;

      Skip_Spaces;
      case Source (Pos) is
         when '=' =>
            Rel := Rel_Eq;
         when '/' =>
            if Source (Pos + 1) /= '=' then
               Error_Msg_Scan ("relational operator expected");
               return Cond_Error;
            end if;
            Rel := Rel_Ne;
            Pos := Pos + 1;
         when '<' =>
            if Source (Pos + 1) = '=' then
               Rel := Rel_Le;
               Pos := Pos + 1;
            else
               Rel := Rel_Lt;
            end if;
         when '>' =>
            if Source (Pos + 1) = '=' then
               Rel := Rel_Ge;
               Pos := Pos + 1;
            else
               Rel := Rel_Gt;
            end if;
         when others =>
            Error_Msg_Scan ("relational operator expected");
            return Cond_Error;
      end case;

      --  Eat the (last character of the) operator.
      Pos := Pos + 1;

      Skip_Spaces;
      if Source (Pos) /= '"' then
         Error_Msg_Scan ("string literal expected");
         return Cond_Error;
      end if;
      Scan_String;

      declare
         L : constant String := Get_Value (Id);
         R : constant String := Str_Table.String_String8
           (Current_Context.Str_Id, Current_Context.Str_Len);
         Res : Boolean;
      begin
         case Rel is
            when Rel_Eq =>
               Res := L = R;
            when Rel_Ne =>
               Res := L /= R;
            when Rel_Lt =>
               Res := L < R;
            when Rel_Le =>
               Res := L <= R;
            when Rel_Gt =>
               Res := L > R;
            when Rel_Ge =>
               Res := L >= R;
         end case;
         return To_Cond_Value (Res);
      end;
   end Eval_Relation;

   --  conditional_analysis_expression ::=
   --      conditional_analysis_relation
   --    | conditional_analysis_relation { and conditional_analysis_relation }
   --    | conditional_analysis_relation { or conditional_analysis_relation }
   --    | conditional_analysis_relation { xor conditional_analysis_relation }
   --    | conditional_analysis_relation { xnor conditional_analysis_relation }
   function Eval_Expression return Cond_Value
   is
      use Std_Names;
      Res : Boolean;
      Val : Cond_Value;
      Op : Name_Id;
      Prev_Op : Name_Id;
      Op_Pos : Source_Ptr;
   begin
      Val := Eval_Relation;
      Prev_Op := Null_Identifier;
      loop
         if Val = Cond_Error then
            return Cond_Error;
         end if;
         Res := Val = Cond_True;

         --  Scan the operator, if any.
         Skip_Spaces;
         exit when Characters_Kind (Source (Pos)) not in Letter;
         Op_Pos := Pos;
         Scan_Identifier (False);
         Op := Current_Identifier;
         if Op /= Name_And
           and then Op /= Name_Or
           and then Op /= Name_Xor
           and then Op /= Name_Xnor
         then
            --  Not an operator (certainly 'then'), to be scanned again.
            Pos := Op_Pos;
            exit;
         end if;

         if Prev_Op /= Null_Identifier and then Op /= Prev_Op then
            Error_Msg_Scan ("parentheses are required to mix operators");
            return Cond_Error;
         end if;
         Prev_Op := Op;

         Val := Eval_Relation;
         if Val /= Cond_Error then
            case Op is
               when Name_And =>
                  Res := Res and Val = Cond_True;
               when Name_Or =>
                  Res := Res or Val = Cond_True;
               when Name_Xor =>
                  Res := Res xor Val = Cond_True;
               when others =>
                  Res := not (Res xor Val = Cond_True);
            end case;
            Val := To_Cond_Value (Res);
         end if;
      end loop;

      return To_Cond_Value (Res);
   end Eval_Expression;

   --  Check there is nothing but comments after a directive.
   procedure Expect_End_Of_Directive
   is
      Start : constant Source_Ptr := Pos;
      P : Source_Ptr;
   begin
      --  Skip the delimited comments that end on this line.
      loop
         Skip_Spaces;
         exit when Source (Pos) /= '/' or else Source (Pos + 1) /= '*';
         P := Pos + 2;
         while not Is_EOL (Source (P))
           and then not (Source (P) = '*' and then Source (P + 1) = '/')
         loop
            P := P + 1;
         end loop;
         exit when Is_EOL (Source (P));
         Pos := P + 2;
      end loop;

      if Is_Token_On_Line then
         Error_Msg_Scan ("end of line expected after the directive");
         Skip_Until_EOL;
      else
         --  The comments are scanned as usual.
         Pos := Start;
      end if;
   end Expect_End_Of_Directive;

   --  Scan: conditional_analysis_expression THEN
   --  Return False in case of error.
   function Scan_Condition return Boolean
   is
      Val : Cond_Value;
   begin
      Val := Eval_Expression;
      if Val /= Cond_Error then
         Skip_Spaces;
         if Characters_Kind (Source (Pos)) in Letter then
            Scan_Identifier (False);
         else
            Invalidate_Current_Identifier;
         end if;
         if Current_Identifier = Std_Names.Name_Then then
            Expect_End_Of_Directive;
            return Val = Cond_True;
         end if;
         Error_Msg_Scan ("'then' expected after the condition");
      end if;

      Skip_Until_EOL;
      return False;
   end Scan_Condition;

   procedure Scan_If_Directive
   is
      Selected : Boolean;
   begin
      Selected := Scan_Condition;
      Push_Block (Selected);
      Current_Context.Cond_Skip := not Selected;
   end Scan_If_Directive;

   --  Common code for `elsif and `else.  Return False if there is no block.
   function Check_In_Block (Name : String) return Boolean is
   begin
      if Current_Context.Cond_Depth = 0 then
         if Current_Context.Cond_Partial then
            --  The `if is before the start of the scan, and the text before
            --  this directive was selected.
            Push_Block (True);
         else
            Error_Msg_Scan
              (+Get_Token_Location, "`" & Name & " without `if");
            Skip_Until_EOL;
            return False;
         end if;
      end if;

      if Cond_Blocks.Table (Current_Context.Cond_Depth).Has_Else then
         Error_Msg_Scan (+Get_Token_Location, "`" & Name & " after `else");
      end if;
      return True;
   end Check_In_Block;

   procedure Scan_Elsif_Directive is
   begin
      if not Check_In_Block ("elsif") then
         return;
      end if;

      declare
         Blk : Cond_Block renames
           Cond_Blocks.Table (Current_Context.Cond_Depth);
         --  The condition is always checked.
         Cond : constant Boolean := Scan_Condition;
      begin
         Current_Context.Cond_Skip := Blk.Selected or not Cond;
         Blk.Selected := Blk.Selected or Cond;
      end;
   end Scan_Elsif_Directive;

   procedure Scan_Else_Directive is
   begin
      if not Check_In_Block ("else") then
         return;
      end if;

      Expect_End_Of_Directive;

      declare
         Blk : Cond_Block renames
           Cond_Blocks.Table (Current_Context.Cond_Depth);
      begin
         Current_Context.Cond_Skip := Blk.Selected;
         Blk.Selected := True;
         Blk.Has_Else := True;
      end;
   end Scan_Else_Directive;

   procedure Scan_End_Directive is
   begin
      --  Optional 'if'.
      Skip_Spaces;
      if Characters_Kind (Source (Pos)) in Letter then
         Scan_Identifier (False);
         if Current_Identifier /= Std_Names.Name_If then
            Error_Msg_Scan ("only 'if' is allowed after `end");
         end if;
      end if;
      Expect_End_Of_Directive;

      Current_Context.Cond_Skip := False;
      if Current_Context.Cond_Depth > 0 then
         Current_Context.Cond_Depth := Current_Context.Cond_Depth - 1;
      elsif not Current_Context.Cond_Partial then
         Error_Msg_Scan (+Get_Token_Location, "`end without `if");
      end if;
   end Scan_End_Directive;

   procedure Scan_Message_Directive (Id : Msgid_Type)
   is
      use Grt.Vstrings;
      Msg : Vstring (128);
      C : Character;
   begin
      Skip_Spaces;
      if Source (Pos) /= '"' then
         Error_Msg_Scan ("string literal expected");
         Skip_Until_EOL;
         return;
      end if;
      Scan_String;

      --  Do not repeat the message when a file is read again to be displayed,
      --  or a warning when a unit is loaded from a library.  But in that case
      --  the branches selected for synthesis are read for the first time.
      if not Flag_Comment
        and then (Id = Msgid_Error
                    or not Current_Context.Cond_Partial
                    or Flag_Synthesis)
      then
         for I in 1 .. Current_Context.Str_Len loop
            C := Str_Table.Char_String8 (Current_Context.Str_Id, I);
            Append (Msg, C);
            if C = '%' then
               --  This is a format character for Report_Msg.
               Append (Msg, C);
            end if;
         end loop;
         Report_Msg (Id, Scan, +Get_Token_Location,
                     Get_C_String (Msg) (1 .. Length (Msg)));
         Free (Msg);
      end if;

      Expect_End_Of_Directive;
   end Scan_Message_Directive;

   --  The current character is '`', in skipped text.  If it starts a
   --  conditional analysis directive that matters, return its name and set
   --  the position after it.  Otherwise return Null_Identifier.
   --  Scan_Identifier cannot be used as it can report errors.
   function Scan_Skipped_Directive return Name_Id
   is
      --  The longest name is 'elsif'.
      Buffer : String (1 .. 5);
      Len : Natural;
      P : Source_Ptr;
      C : Character;
      Id : Name_Id;
   begin
      P := Pos + 1;
      while Source (P) = ' ' or Source (P) = HT loop
         P := P + 1;
      end loop;

      Len := 0;
      loop
         C := Source (P);
         exit when C /= '_' and then Characters_Kind (C) not in Letter
           and then Characters_Kind (C) /= Digit;
         if Len = Buffer'Last then
            return Null_Identifier;
         end if;
         Len := Len + 1;
         Buffer (Len) := To_Lower_Map (C);
         P := P + 1;
      end loop;

      if Buffer (1 .. Len) = "if" then
         Id := Std_Names.Name_If;
      elsif Buffer (1 .. Len) = "elsif" then
         Id := Std_Names.Name_Elsif;
      elsif Buffer (1 .. Len) = "else" then
         Id := Std_Names.Name_Else;
      elsif Buffer (1 .. Len) = "end" then
         Id := Std_Names.Name_End;
      else
         return Null_Identifier;
      end if;

      Pos := P;
      return Id;
   end Scan_Skipped_Directive;

   --  Return True if there are only blanks from the start of the token to P.
   function Is_Blank_Until (P : Source_Ptr) return Boolean is
   begin
      for I in Current_Context.Token_Pos .. P - 1 loop
         if Source (I) /= ' ' and then Source (I) /= HT then
            return False;
         end if;
      end loop;
      return True;
   end Is_Blank_Until;

   --  Skipped text doesn't have to be valid VHDL, so it isn't divided into
   --  tokens.  But a directive within a comment or a string isn't a
   --  directive, as in the text which is not skipped.
   function Scan_Skipped_Text return Boolean
   is
      use Std_Names;
      Id : Name_Id;
      P : Source_Ptr;
      C : Character;
   begin
      Current_Context.Token_Pos := Pos;

      while Current_Context.Cond_Skip loop
         case Source (Pos) is
            when CR | LF =>
               if Flag_Comment and then Pos > Current_Context.Token_Pos then
                  --  First return the text before the newline.
                  Current_Token := Tok_Block_Comment_Text;
                  return True;
               end if;
               if Source (Pos) = CR then
                  Scan_CR_Newline;
               else
                  Scan_LF_Newline;
               end if;
               if Flag_Newline then
                  Current_Token := Tok_Newline;
                  return True;
               end if;
               Current_Context.Token_Pos := Pos;
            when Files_Map.EOT =>
               if Pos >= Current_Context.File_Len then
                  if Flag_Comment and then Pos > Current_Context.Token_Pos
                  then
                     Current_Token := Tok_Block_Comment_Text;
                     return True;
                  end if;
                  --  The error is reported by Check_Unterminated.
                  Current_Context.Cond_Skip := False;
                  return False;
               end if;
               Pos := Pos + 1;
            when '*' =>
               if Current_Context.Cond_Comment
                 and then Source (Pos + 1) = '/'
               then
                  Current_Context.Cond_Comment := False;
                  Pos := Pos + 1;
               end if;
               Pos := Pos + 1;
            when '/' =>
               if not Current_Context.Cond_Comment
                 and then Source (Pos + 1) = '*'
               then
                  Current_Context.Cond_Comment := True;
                  Pos := Pos + 1;
               end if;
               Pos := Pos + 1;
            when '-' =>
               if not Current_Context.Cond_Comment
                 and then Source (Pos + 1) = '-'
               then
                  Skip_Until_EOL;
               else
                  Pos := Pos + 1;
               end if;
            when '"' | '\' =>
               C := Source (Pos);
               Pos := Pos + 1;
               if not Current_Context.Cond_Comment then
                  --  Skip a string or an extended identifier.  Without a
                  --  closing mark it extends to the end of the line, as in
                  --  the text which is not skipped.
                  while Source (Pos) /= C and then not Is_EOL (Source (Pos))
                  loop
                     Pos := Pos + 1;
                  end loop;
                  if Source (Pos) = C then
                     Pos := Pos + 1;
                  end if;
               end if;
            when ''' =>
               --  Skip a character literal, as it can be a quote or a
               --  backslash.
               if (Source (Pos + 1) = '"' or else Source (Pos + 1) = '\')
                 and then Source (Pos + 2) = '''
               then
                  Pos := Pos + 2;
               end if;
               Pos := Pos + 1;
            when '`' =>
               P := Pos;
               if Current_Context.Cond_Comment then
                  Id := Null_Identifier;
               else
                  Id := Scan_Skipped_Directive;
               end if;
               if Id = Null_Identifier then
                  Pos := Pos + 1;
               elsif Id = Name_If then
                  Current_Context.Cond_Nested :=
                    Current_Context.Cond_Nested + 1;
               elsif Current_Context.Cond_Nested > 0 then
                  if Id = Name_End then
                     Current_Context.Cond_Nested :=
                       Current_Context.Cond_Nested - 1;
                  end if;
               elsif Flag_Comment and then not Is_Blank_Until (P) then
                  --  First return the text before the directive.
                  Pos := P;
                  Current_Token := Tok_Block_Comment_Text;
                  return True;
               else
                  Current_Context.Token_Pos := P;
                  case Id is
                     when Name_Elsif =>
                        Scan_Elsif_Directive;
                     when Name_Else =>
                        Scan_Else_Directive;
                     when others =>
                        Scan_End_Directive;
                  end case;
                  if Flag_Comment then
                     Current_Token := Tok_Line_Comment;
                     return True;
                  end if;
               end if;
            when others =>
               Pos := Pos + 1;
         end case;
      end loop;
      return False;
   end Scan_Skipped_Text;

   procedure Check_Unterminated is
   begin
      for I in 1 .. Current_Context.Cond_Depth loop
         Error_Msg_Scan (+Cond_Blocks.Table (I).Loc,
                         "`if without `end at end of file");
      end loop;
      Current_Context.Cond_Depth := 0;
   end Check_Unterminated;
end Directive_Cond;
