--
--  Copyright (C) 2026  Reto Buerki <reet@codelabs.ch>
--  Copyright (C) 2026  Adrian-Ken Rueegsegger <ken@codelabs.ch>
--
--  This program is free software: you can redistribute it and/or modify
--  it under the terms of the GNU General Public License as published by
--  the Free Software Foundation, either version 3 of the License, or
--  (at your option) any later version.
--
--  This program is distributed in the hope that it will be useful,
--  but WITHOUT ANY WARRANTY; without even the implied warranty of
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
--  GNU General Public License for more details.
--
--  You should have received a copy of the GNU General Public License
--  along with this program.  If not, see <http://www.gnu.org/licenses/>.
--

with SK.Mitigations.Arch_Cap;
with SK.Mitigations.MCU;
with SK.Mitigations.VM_Entry.IBPB;
with SK.Mitigations.VM_Entry.L1D_Flush;
with SK.Mitigations.VM_Entry.Verw;
with SK.Mitigations.VM_Exit;

package body SK.Mitigations
is

   -------------------------------------------------------------------------

   procedure Check_State
   is
   begin
      MCU.Check;
      Arch_Cap.Check;
      VM_Entry.IBPB.Check;
      VM_Entry.Verw.Check;
      VM_Entry.L1D_Flush.Check;
      VM_Exit.Check;
   end Check_State;

end SK.Mitigations;
