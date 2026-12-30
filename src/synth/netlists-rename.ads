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

with Types; use Types;
with Netlists.Builders; use Netlists.Builders;

package Netlists.Rename is
   --  Return True if ID cannot be used as a simple identifier in verilog.
   function Is_Verilog_Keyword (Id : Name_Id) return Boolean;

   --  Return the prefix of the signals of the vhdl wrapper of module M: the
   --  signal for port P is named PREFIX_P and its subtype typ_PREFIX_P.  These
   --  must not be names of ports, so no port name contains PREFIX_.
   function Get_Wrap_Prefix (M : Module) return Name_Id;

   procedure Rename_Module
     (Ctxt : Context_Acc; M : Module; Lang : Language_Type);
end Netlists.Rename;
