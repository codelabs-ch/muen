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

with Interfaces;

with SK.CPU;
with SK.Crash_Audit_Types;

pragma $Release_Warnings
  (Off, "unit * is not referenced", Reason => "Only used for debug output");
with SK.Apic;
with SK.Dump;
with SK.Strings;
pragma $Release_Warnings (On, "unit * is not referenced");

with Skp.Mitigations;

package body SK.Mitigations.Arch_Cap
is

   IA32_ARCH_CAPABILITIES : constant := 16#10a#;

   -------------------------------------------------------------------------

   procedure Check
   is
      Audit   : Crash_Audit.Entry_Type;
      Value   : constant Interfaces.Unsigned_64 := CPU.Get_MSR64
        (Register => IA32_ARCH_CAPABILITIES);
      Mask    : constant Interfaces.Unsigned_64
        := Interfaces.Unsigned_64 (Skp.Mitigations.Arch_Cap_Mask);
      Mit_Ctx : Crash_Audit_Types.Mitigations_Context_Type
        := Crash_Audit_Types.Null_Mitigations_Context;
   begin
      if (Value and Mask) /= Mask then

         --  Common info is only logged on BSP.

         pragma Debug
           (Apic.Is_BSP,
            Dump.Print_Message
              (Msg => "IA32_ARCH_CAPABILITIES: Value "
               & Strings.Img (Item => Value)
               & " does not satisfy required mask "
               & Strings.Img (Item => Mask)
               & ", system init failure"));
         Mit_Ctx.Arch_Cap_Value := Value;
         Mit_Ctx.Arch_Cap_Mask  := Mask;
         Crash_Audit.Allocate (Audit => Audit);
         Crash_Audit.Set_Reason
           (Audit  => Audit,
            Reason => Crash_Audit_Types.Mitigations_Arch_Cap);
         Crash_Audit.Set_Mitigations_Context
           (Audit   => Audit,
            Context => Mit_Ctx);
         Crash_Audit.Finalize (Audit => Audit);
      end if;
   end Check;

end SK.Mitigations.Arch_Cap;
