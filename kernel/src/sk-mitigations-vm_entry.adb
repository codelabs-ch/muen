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

with SK.Mitigations.VM_Entry.IBPB;
with SK.Mitigations.VM_Entry.L1D_Flush;
with SK.Mitigations.VM_Entry.Verw;

package body SK.Mitigations.VM_Entry
is

   -------------------------------------------------------------------------

   --  Execute the enabled VM-entry mitigation primitives.
   procedure Run
   is
   begin
      IBPB.Execute;
      L1D_Flush.Execute;
      Verw.Execute;
   end Run;

   -------------------------------------------------------------------------

   procedure Check_Prerequisites
     (Reason  :    out Crash_Audit_Types.Reason_Type;
      Context : in out Crash_Audit_Types.Mitigations_Context_Type)
   is
      use type Crash_Audit_Types.Reason_Type;
   begin
      IBPB.Check
        (Reason  => Reason,
         Context => Context);
      if Reason /= Crash_Audit_Types.Reason_Undefined then
         return;
      end if;

      L1D_Flush.Check
        (Reason  => Reason,
         Context => Context);
      if Reason /= Crash_Audit_Types.Reason_Undefined then
         return;
      end if;

      Verw.Check
        (Reason  => Reason,
         Context => Context);
   end Check_Prerequisites;

end SK.Mitigations.VM_Entry;
