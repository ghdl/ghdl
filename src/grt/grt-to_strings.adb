--  GHDL Run Time (GRT) -  'image subprograms.
--  Copyright (C) 2002 - 2014 Tristan Gingold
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
--
--  As a special exception, if other files instantiate generics from this
--  unit, or you link this unit with other files to produce an executable,
--  this unit does not by itself cause the resulting executable to be
--  covered by the GNU General Public License. This exception does not
--  however invalidate any other reasons why the executable file might be
--  covered by the GNU Public License.

with Grt.Fcvt;
with Grt.Strings; use Grt.Strings;

package body Grt.To_Strings is
   generic
      type Ntype is range <>;
      --Max_Len : Natural;
   procedure Gen_To_String (Str : out String; First : out Natural; N : Ntype);

   procedure Gen_To_String (Str : out String; First : out Natural; N : Ntype)
   is
      subtype R_Type is String (1 .. Str'Length);
      S : R_Type renames Str;
      P : Natural := S'Last;
      V : Ntype;
   begin
      if N > 0 then
         V := -N;
      else
         V := N;
      end if;
      loop
         S (P) := Character'Val (48 - (V rem 10));
         V := V / 10;
         exit when V = 0;
         P := P - 1;
      end loop;
      if N < 0 then
         P := P - 1;
         S (P) := '-';
      end if;
      First := P;
   end Gen_To_String;

   procedure To_String_I32 is new Gen_To_String (Ntype => Ghdl_I32);

   procedure To_String (Str : out String; First : out Natural; N : Ghdl_I32)
     renames To_String_I32;

   procedure To_String_I64 is new Gen_To_String (Ntype => Ghdl_I64);

   procedure To_String (Str : out String; First : out Natural; N : Ghdl_I64)
     renames To_String_I64;

   procedure To_String (Str : out String; Last : out Natural; N : Ghdl_F64) is
   begin
      Grt.Fcvt.Format_Image (Str, Last, N);
   end To_String;

   procedure To_String (Str : out String;
                        Last : out Natural;
                        N : Ghdl_F64;
                        Nbr_Digits : Ghdl_I32) is
   begin
      Grt.Fcvt.Format_Digits (Str, Last, N, Natural (Nbr_Digits));
   end To_String;

   --  According to ISO-C, the format should be:
   --   "%[flags][width][.precision][length]conversion"
   --   where flags is among "#0- +"
   --   width and precision are decimal string or '*'
   --
   --  LRM08 5.2.6 Predefined operations on scalar types
   --  A model is erroneous if it calls the operation with a valud for the
   --  FORMAT parameter that is other than a conversion specificatio in
   --  which the conversion specifier is one of e, E, f, F, g, G, a, or A.
   --  Moreover, the model is errorneous is the conversion specification
   --  contains a length modifier or uses an asterisk for the field width
   --  or precision.
   function Validate_Real_Format (Fmt : Ghdl_C_String) return Boolean
   is
      P : Positive;
   begin
      P := Fmt'First;
      --  '%'
      if Fmt (P) /= '%' then
         return False;
      end if;
      P := P + 1;

      --  Flag
      loop
         case Fmt (P) is
            when '#' | '0' | '-' | ' '| '+' =>
               P := P + 1;
            when others =>
               exit;
         end case;
      end loop;

      --  Width
      loop
         case Fmt (P) is
            when '0' .. '9' =>
               P := P + 1;
            when '*' =>
               return False;
            when others =>
               exit;
         end case;
      end loop;

      --  Precision
      if Fmt (P) = '.' then
         P := P + 1;
         loop
            case Fmt (P) is
               when '0' .. '9' =>
                  P := P + 1;
               when '*' =>
                  return False;
               when others =>
                  exit;
            end case;
         end loop;
      end if;

      --  No length modifier

      --  Conversion
      case Fmt (P) is
         when 'e' | 'E' | 'f' | 'F' | 'g' | 'G' | 'a' | 'A' =>
            P := P + 1;
         when others =>
            return False;
      end case;

      return Fmt (P) = NUL;
   end Validate_Real_Format;

   procedure To_String (Str : out String_Real_Format;
                        Last : out Natural;
                        N : Ghdl_F64;
                        Format : Ghdl_C_String)
   is
      procedure Snprintf_Fmtf (Str : in out String;
                               Len : Natural;
                               Format : Ghdl_C_String;
                               V : Ghdl_F64);
      pragma Import (C, Snprintf_Fmtf, "__ghdl_snprintf_fmtf");

      Err_Msg : constant String := "*BAD-FORMAT*";
   begin
      --  Validate format.
      if not Validate_Real_Format (Format) then
         Last := Err_Msg'Length;
         Str (1 .. Last) := Err_Msg;
         return;
      end if;

      Snprintf_Fmtf (Str, Str'Length, Format, N);
      Last := strlen (To_Ghdl_C_String (Str'Address));
   end To_String;

   procedure To_String_Time (Str : out String_Time_Unit;
                             Last : out Natural;
                             Value : Ghdl_I64;
                             Unit : Ghdl_I64)
   is
      V, U, R : Ghdl_I64;
      Nd : Integer;
      P : Natural := Str'First;
   begin
      --  Always work on negative values (to avoid overflow)
      if Value >= 0 then
         V := -Value;
      else
         V := Value;
         Str (P) := '-';
         P := P + 1;
      end if;

      --  We'd like to get the representation of VALUE / UNIT.
      --  Do the division like with paper and pen: shift UNIT (but
      --  also avoid overflow...)
      U := Unit;
      Nd := 1;
      while U < 1e18 and then (-U) * 10 >= V loop
         U := U * 10;
         Nd := Nd + 1;
      end loop;

      loop
         R := V / U;  -- Negative
         V := V - R * U;
         if U >= 100 then
            --  Shift divisor (as long as it is a multiple of 10, to avoid
            --  shifting from 36 to 3).
            U := U / 10;
         else
            --  Shift dividend otherwise (cannot always do it as it could
            --  overflow like from 1.9 hr to 9 hr).
            V := V * 10;
         end if;
         Str (P) := Character'Val (48 + Natural (-R));
         P := P + 1;

         exit when V = 0 and Nd <= 1;
         exit when P > Str'Last;

         if Nd = 1 then
            Str (P) := '.';
            P := P + 1;
         end if;
         Nd := Nd - 1;
      end loop;

      Last := P - 1;
   end To_String_Time;

   NBSP : constant Character := Character'Val (160);
   HT : constant Character := Character'Val (9);

   --  Convert S (INIT_POS .. LEN) to a signed integer.
   function Value_I64 (S : Std_String_Basep;
                       Len : Ghdl_Index_Type;
                       Init_Pos : Ghdl_Index_Type) return Value_I64_Result
   is
      Pos : Ghdl_Index_Type := Init_Pos;
      C : Character;
      Sep : Character;
      Val, D, Base : Ghdl_I64;
      Exp : Integer;
      Is_Neg : Boolean;
   begin
      C := S (Pos);
      Val := 0;

      --  LRM02 14.1 Predefined attributes
      --  Restrictions: It is an error is the parameter is not a valid string
      --  representation of a literal ot type T.
      --
      --  Apparently there is no definition of 'string representation', the
      --  closest is:
      --
      --  LRM02 14.3 Package TEXTIO
      --  The representation of both INTEGER and REAL values [...]
      Is_Neg := False;
      if C = '+' or C = '-' then
         if Pos = Len then
            return (Status => Value_Err_No_Digit, Pos => Pos);
         end if;
         Pos := Pos + 1;
         Is_Neg := C = '-';
         C := S (Pos);
      end if;

      loop
         if C in '0' .. '9' then
            Val := Val * 10 - (Character'Pos (C) - Character'Pos ('0'));
            Pos := Pos + 1;
            exit when Pos >= Len;
            C := S (Pos);
         else
            return (Status => Value_Err_No_Digit, Pos => Pos);
         end if;
         case C is
            when '_' =>
               Pos := Pos + 1;
               if Pos >= Len then
                  return (Status => Value_Err_Underscore, Pos => Pos);
               end if;
               C := S (Pos);
            when '#'
              | ':'
              | 'E'
              | 'e' =>
               exit;
            when ' '
              | NBSP
              | HT =>
               Pos := Pos + 1;
               exit;
            when others =>
               null;
         end case;
      end loop;

      if Pos >= Len then
         if not Is_Neg then
            Val := -Val;
         end if;
         return (Status => Value_Ok, Val => Val);
      end if;

      if C = '#' or C = ':' then
         Base := -Val;
         Val := 0;
         Sep := C;
         Pos := Pos + 1;
         if Base < 2 or Base > 16 then
            return (Status => Value_Err_Bad_Base, Pos => Pos);
         end if;
         if Pos >= Len then
            return (Status => Value_Err_No_Digit, Pos => Pos);
         end if;
         C := S (Pos);
         loop
            case C is
               when '0' .. '9' =>
                  D := Character'Pos (C) - Character'Pos ('0');
               when 'a' .. 'f' =>
                  D := Character'Pos (C) - Character'Pos ('a') + 10;
               when 'A' .. 'F' =>
                  D := Character'Pos (C) - Character'Pos ('A') + 10;
               when others =>
                  return (Status => Value_Err_Bad_Digit, Pos => Pos);
            end case;
            if D >= Base then
               return (Status => Value_Err_Bad_Digit, Pos => Pos);
            end if;
            Val := Val * Base - D;
            Pos := Pos + 1;
            if Pos >= Len then
               return (Status => Value_Err_Bad_End_Sign, Pos => Pos);
            end if;
            C := S (Pos);
            if C = '#' or C = ':' then
               if C /= Sep then
                  return (Status => Value_Err_Bad_End_Sign, Pos => Pos);
               end if;
               Pos := Pos + 1;
               exit;
            elsif C = '_' then
               Pos := Pos + 1;
               if Pos >= Len then
                  return (Status => Value_Err_Underscore, Pos => Pos);
               end if;
               C := S (Pos);
            end if;
         end loop;
      else
         Base := 10;
      end if;

      -- Handle exponent.
      if C = 'e' or C = 'E' then
         Pos := Pos + 1;
         if Pos >= Len then
            return (Status => Value_Err_No_Digit, Pos => Pos);
         end if;
         C := S (Pos);
         if C = '+' then
            Pos := Pos + 1;
            if Pos >= Len then
               return (Status => Value_Err_No_Digit, Pos => Pos);
            end if;
            C := S (Pos);
         elsif C = '-' then
            return (Status => Value_Err_Bad_Exponent, Pos => Pos);
         end if;
         Exp := 0;
         loop
            if C in '0' .. '9' then
               Exp := Exp * 10 + Character'Pos (C) - Character'Pos ('0');
               Pos := Pos + 1;
               exit when Pos >= Len;
               C := S (Pos);
            else
               return (Status => Value_Err_Bad_Digit, Pos => Pos);
            end if;
            case C is
               when '_' =>
                  Pos := Pos + 1;
                  if Pos >= Len then
                     return (Status => Value_Err_Underscore, Pos => Pos);
                  end if;
                  C := S (Pos);
               when ' '
                 | NBSP
                 | HT =>
                  Pos := Pos + 1;
                  exit;
               when others =>
                  null;
            end case;
         end loop;
         while Exp > 0 loop
            if Exp mod 2 = 1 then
               Val := Val * Base;
            end if;
            Exp := Exp / 2;
            Base := Base * Base;
         end loop;
      end if;

      if Pos /= Len then
         return (Status => Value_Err_Trailing_Chars, Pos => Pos);
      end if;

      if not Is_Neg then
         Val := -Val;
      end if;

      return (Status => Value_Ok, Val => Val);
   end Value_I64;

   -- From patch attached to https://gna.org/bugs/index.php?18352
   -- thanks to Christophe Curis https://gna.org/users/lobotomy
   function Value_F64 (S : Std_String_Basep;
                       Len : Ghdl_Index_Type;
                       Init_Pos : Ghdl_Index_Type) return Value_F64_Result
   is
      use Grt.Fcvt;

      --  Upper bound of exponents, large enough for any non-zero and finite
      --  value.
      Max_Exp : constant := 100_000;

      --  Approximation of the base-2 logarithm.
      type Log2_Array is array (2 .. 16) of Ghdl_F64;
      Log2 : constant Log2_Array :=
        (1.0, 1.58497, 2.0, 2.32193, 2.58497, 2.80736, 3.0, 3.16993,
         3.32193, 3.45944, 3.58497, 3.70044, 3.80736, 3.90690, 4.0);

      Pos     : Ghdl_Index_Type := Init_Pos;
      C       : Character;
      Is_Negative, Is_Neg_Exp : Boolean := False;
      Base    : Natural;
      Intg    : Natural;
      Digit   : Natural;
      Sep     : Character;

      --  The value is Mant * Base**Exp.
      --  Only the first digits are used: there are enough of them so that the
      --  result is correct, and the size of a bignum is limited.
      Mant       : Bignum;
      Exp        : Integer;
      Nbr_Digits : Natural;
      Max_Digits : Natural;
      --  True if a non-zero digit was discarded.
      Is_Inexact : Boolean;

      Mag : Ghdl_F64;

      --  Append a digit to the value.
      procedure Add_Digit (D : Natural; Is_Frac : Boolean) is
      begin
         if Nbr_Digits = 0 and then D = 0 then
            --  Skip leading 0.
            null;
         elsif Nbr_Digits < Max_Digits then
            Bignum_Mul_Int (Mant, Base, D);
            Nbr_Digits := Nbr_Digits + 1;
         else
            --  Not significant, but may break a tie.
            Is_Inexact := Is_Inexact or D /= 0;
            if not Is_Frac and then Exp < Max_Exp then
               Exp := Exp + 1;
            end if;
            return;
         end if;
         if Is_Frac and then Exp > -Max_Exp then
            Exp := Exp - 1;
         end if;
      end Add_Digit;

      procedure Set_Base (B : Natural) is
      begin
         Base := B;
         --  About 96 bits.
         Max_Digits := Natural (96.0 / Log2 (B));
         Bignum_Int (Mant, 0);
         Nbr_Digits := 0;
         Is_Inexact := False;
         Exp := 0;
      end Set_Base;
   begin
      C := S (Pos);
      if C = '-' then
         Is_Negative := True;
         Pos := Pos + 1;
      elsif C = '+' then
         Pos := Pos + 1;
      end if;

      if Pos >= Len then
         return (Status => Value_Err_No_Digit, Pos => Pos);
      end if;

      -- Read Integer-or-Base part (may be optional)
      Set_Base (10);
      Intg := 0;
      while Pos < Len loop
         C := S (Pos);
         if C in '0' .. '9' then
            Digit := Character'Pos (C) - Character'Pos ('0');
            Add_Digit (Digit, False);
            --  Only used for the base.
            if Intg <= 16 then
               Intg := Intg * 10 + Digit;
            end if;
         elsif C /= '_' then
            exit;
         end if;
         Pos := Pos + 1;
      end loop;

      -- Special case: base was specified
      if Pos < Len and then (C = '#' or C = ':') then
         if Intg < 2 or Intg > 16 then
            return (Status => Value_Err_Bad_Base, Pos => Pos);
         end if;
         Set_Base (Intg);
         Sep  := C;
         Pos  := Pos + 1;
         if Pos >= Len then
            return (Status => Value_Err_No_Digit, Pos => Pos);
         end if;

         -- Get the Integer part of the Value
         while Pos < Len loop
            C := S (Pos);
            case C is
               when '0' .. '9' =>
                  Digit := Character'Pos (C) - Character'Pos ('0');
               when 'A' .. 'F' =>
                  Digit := Character'Pos (C) - Character'Pos ('A') + 10;
               when 'a' .. 'f' =>
                  Digit := Character'Pos (C) - Character'Pos ('a') + 10;
               when '_' =>
                  null;
               when others =>
                  exit;
            end case;
            if C /= '_' then
               if Digit >= Base then
                  return (Status => Value_Err_Bad_Digit, Pos => Pos);
               end if;
               Add_Digit (Digit, False);
            end if;
            Pos := Pos + 1;
         end loop;
         if Pos >= Len then
            return (Status => Value_Err_Bad_End_Sign, Pos => Pos);
         end if;
      else
         Sep  := ' ';
      end if;

      -- Handle the Fractional part
      if Pos < Len and then C = '.' then
         Pos := Pos + 1;
         while Pos < Len loop
            C := S (Pos);
            case C is
               when '0' .. '9' =>
                  Digit := Character'Pos (C) - Character'Pos ('0');
               when 'A' .. 'F' =>
                  exit when Sep = ' ';
                  Digit := Character'Pos (C) - Character'Pos ('A') + 10;
               when 'a' .. 'f' =>
                  exit when Sep = ' ';
                  Digit := Character'Pos (C) - Character'Pos ('a') + 10;
               when '_' =>
                  null;
               when others =>
                  exit;
            end case;
            if C /= '_' then
               if Digit >= Base then
                  return (Status => Value_Err_Bad_Digit, Pos => Pos);
               end if;
               Add_Digit (Digit, True);
            end if;
            Pos := Pos + 1;
         end loop;
      end if;

      -- If base was specified, we must find here the end marker
      if Sep /= ' ' then
         if Pos >= Len or else C /= Sep then
            return (Status => Value_Err_Bad_End_Sign, Pos => Pos);
         end if;
         Pos := Pos + 1;
      end if;

      -- Handle exponent
      if Pos < Len then
         C := S (Pos);
         if C = 'e' or C = 'E' then
            Pos := Pos + 1;
            if Pos >= Len then
               return (Status => Value_Err_No_Digit, Pos => Pos);
            end if;
            C := S (Pos);
            if C = '-' then
               Is_Neg_Exp := True;
               Pos := Pos + 1;
            elsif C = '+' then
               Pos := Pos + 1;
            end if;
            Intg := 0;
            while Pos < Len loop
               C := S (Pos);
               if C in '0' .. '9' then
                  if Intg < Max_Exp then
                     Intg := Intg * 10
                       + Character'Pos (C) - Character'Pos ('0');
                  end if;
               else
                  exit;
               end if;
               Pos := Pos + 1;
            end loop;

            --  LRM93 13.4.2 Based literals
            --  An exponent in a based literal indicates the power of the base
            --  by which the value of the based literal without the exponent
            --  is to be multiplied to obtain the value of the based literal
            --  with the exponent.
            if Is_Neg_Exp then
               Exp := Exp - Intg;
            else
               Exp := Exp + Intg;
            end if;
         end if;
      end if;

      if Pos /= Len then
         return (Status => Value_Err_Trailing_Chars, Pos => Pos);
      end if;

      if Is_Inexact then
         Bignum_Mul_Int (Mant, Base, 1);
         Nbr_Digits := Nbr_Digits + 1;
         Exp := Exp - 1;
      end if;

      --  The value is less than 2**Mag.  Handle very small and very large
      --  values, as they would not fit in a bignum.
      Mag := Ghdl_F64 (Nbr_Digits + Exp) * Log2 (Base);
      if Nbr_Digits = 0 or else Mag < -1077.0 then
         Bignum_Int (Mant, 0);
         Exp := 0;
      elsif Mag > 1030.0 then
         --  Infinite.
         Bignum_Int (Mant, 1);
         Base := 2;
         Exp := 1024;
      end if;

      return (Status => Value_Ok,
              Val => To_Float_64 (Is_Negative, Mant, Base, Exp));
   end Value_F64;

   --  Increase POS to skip leading whitespace characters, decrease LEN to
   --  skip trailing whitespaces in string S.
   procedure Remove_Whitespaces (S     : Std_String_Basep;
                                 Len   : in out Ghdl_Index_Type;
                                 Pos   : in out Ghdl_Index_Type) is
   begin
      --  GHDL: allow several leading whitespace.
      while Pos < Len loop
         exit when not Is_Whitespace (S (Pos));
         Pos := Pos + 1;
      end loop;

      --  GHDL: allow several leading whitespace.
      while Len > Pos loop
         exit when not Is_Whitespace (S (Len - 1));
         Len := Len - 1;
      end loop;
   end Remove_Whitespaces;

   function Is_Digit (C : Character; Is_Extended : Boolean) return Boolean is
   begin
      case C is
         when '0' .. '9' =>
            return True;
         when 'a' .. 'f'
           | 'A' .. 'F' =>
            return Is_Extended;
         when others =>
            return False;
      end case;
   end Is_Digit;

   --  Return the position of the next character after an integer.
   --  Return 0 in case of error.
   --
   --  LRM08 15.5.2 Decimal literals
   --   integer ::= digit { [underline] digit }
   --
   --   based_integer ::= extended_digit { [underline] extended_digit }
   function Skip_Integer (Str : Std_String_Basep;
                          Len : Ghdl_Index_Type;
                          Is_Extended : Boolean;
                          Start : Ghdl_Index_Type) return Ghdl_Index_Type
   is
      P : Ghdl_Index_Type;
   begin
      P := Start;

      --  Must start with a digit.
      if P >= Len then
         return 0;
      end if;
      if not Is_Digit (Str (P), Is_Extended) then
         return 0;
      end if;

      while Is_Digit (Str (P), Is_Extended) loop
         P := P + 1;
         if P >= Len then
            return P;
         end if;
         --  Optional underline.
         if Str (P) = '_' then
            P := P + 1;
            if P >= Len then
               return 0;
            end if;
         end if;
      end loop;

      return P;
   end Skip_Integer;

   procedure Ghdl_Value_Physical_Split (Str : Std_String_Basep;
                                        Len : Ghdl_Index_Type;
                                        Is_Real : out Boolean;
                                        Has_Space : out Boolean;
                                        Lit_Pos : out Ghdl_Index_Type;
                                        Lit_End : out Ghdl_Index_Type;
                                        Unit_Pos : out Ghdl_Index_Type)
   is
      P : Ghdl_Index_Type;
   begin
      --  Default values.
      Lit_Pos := 0;
      Lit_End := 0;
      Is_Real := False;
      Has_Space := False;
      Unit_Pos := Len;

      --  LRM 14.1
      --  Leading and trailing whitespace is allowed and ignored.
      P := 0;
      loop
         if P >= Len then
            return;
         end if;
         exit when not Is_Whitespace (Str (P));
         P := P + 1;
      end loop;

      Lit_Pos := P;

      --  Previously, the abstract literal was extracted by finding the
      --  whitespace separator.
      --  Scan now the based number to handle missing whitespace.

      if Str (P) = '+' or Str (P) = '-' then
         P := P + 1;
         if P >= Len then
            return;
         end if;
      end if;

      P := Skip_Integer (Str, Len, False, P);
      if P >= Len then
         --  Error: empty string or only an integer.
         return;
      end if;

      if P /= 0 then
         if Str (P) = '.' then
            --  Real literal.
            Is_Real := True;
            P := P + 1;
            if P >= Len then
               return;
            end if;
            P := Skip_Integer (Str, Len, False, P);
            if P = 0 or else P >= Len then
               return;
            end if;
         elsif Str (P) = '#' then
            --  Based literal.
            P := Skip_Integer (Str, Len, True, P);
            if P = 0 or P >= Len then
               return;
            end if;
            if Str (P) = '.' then
               Is_Real := True;
               P := P + 1;
               if P >= Len then
                  return;
               end if;
               P := Skip_Integer (Str, Len, True, P);
               if P = 0 or else P >= Len then
                  return;
               end if;
            end if;
            if Str (P) /= '#' then
               return;
            end if;
            P := P + 1;
            if P >= Len then
               return;
            end if;
         end if;

         --  Exponent
         if Str (P) = 'e' or Str (P) = 'E' then
            P := P + 1;
            if P >= Len then
               return;
            end if;
            if Str (P) = '+' or Str (P) = '-' then
               P := P + 1;
               if P >= Len then
                  return;
               end if;
            end if;
            P := Skip_Integer (Str, Len, False, P);
            if P = 0 or else P >= Len then
               return;
            end if;
         end if;
      end if;

      Lit_End := P;

      --  Past the abstract literal.
      while Is_Whitespace (Str (P)) loop
         P := P + 1;
         Has_Space := True;
         if P >= Len then
            return;
         end if;
      end loop;

      Unit_Pos := P;
   end Ghdl_Value_Physical_Split;
end Grt.To_Strings;
