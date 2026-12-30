--  Split arrays of memories.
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

with Netlists.Builders; use Netlists.Builders;

package Netlists.Memarray is
   --  Split the signals which are arrays of memories, when each memory is
   --  accessed separately.
   --  To be called before the inference.  CHANGED is set if a signal was split
   --  (and in that case unused gates have to be removed).
   procedure Split_Memory_Arrays
     (Ctxt : Context_Acc; M : Module; Changed : out Boolean);
end Netlists.Memarray;
