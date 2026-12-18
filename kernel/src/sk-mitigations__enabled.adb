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

with SK.CPU;

pragma $Release_Warnings
  (Off, "unit * is not referenced", Reason => "Only used for debug output");
with SK.Apic;
with SK.Dump;
with SK.Strings;
pragma $Release_Warnings (On, "unit * is not referenced");

with SK.Mitigations.Arch_Cap;
with SK.Mitigations.MCU;
with SK.Mitigations.VM_Entry;
with SK.Mitigations.VM_Exit;

package body SK.Mitigations
is

   CPUID_LEAF_FEATURES : constant := 16#7#;

   -------------------------------------------------------------------------

   procedure Check_State
     (Reason  : out Crash_Audit_Types.Reason_Type;
      Context : out Crash_Audit_Types.Mitigations_Context_Type)
   is
      use type Crash_Audit_Types.Reason_Type;
   begin
      Context := Crash_Audit_Types.Null_Mitigations_Context;

      MCU.Check
        (Reason  => Reason,
         Context => Context);
      if Reason /= Crash_Audit_Types.Reason_Undefined then
         return;
      end if;

      Arch_Cap.Check
        (Reason  => Reason,
         Context => Context);
      if Reason /= Crash_Audit_Types.Reason_Undefined then
         return;
      end if;

      VM_Entry.Check_Prerequisites
        (Reason  => Reason,
         Context => Context);
      if Reason /= Crash_Audit_Types.Reason_Undefined then
         return;
      end if;

      VM_Exit.Check
        (Reason  => Reason,
         Context => Context);
   end Check_State;

   -------------------------------------------------------------------------

   procedure Check_Cpuid_Feature
     (Subleaf  : Interfaces.Unsigned_32;
      Bit      : Natural;
      Is_Valid :    out Boolean;
      Context  : in out Crash_Audit_Types.Mitigations_Context_Type)
   is
      Unused_EAX : Interfaces.Unsigned_32;
      Unused_EBX : Interfaces.Unsigned_32;
      Unused_ECX : Interfaces.Unsigned_32;
      EDX        : Interfaces.Unsigned_32;
   begin
      Unused_EAX := CPUID_LEAF_FEATURES;
      Unused_ECX := Subleaf;
      CPU.CPUID
        (EAX => Unused_EAX,
         EBX => Unused_EBX,
         ECX => Unused_ECX,
         EDX => EDX);
      Context.Cpuid_Value := EDX;
      Is_Valid := (EDX and Interfaces.Shift_Left
        (Value  => Interfaces.Unsigned_32 (1),
         Amount => Bit)) /= 0;
      pragma Debug
        (not Is_Valid and Apic.Is_BSP,
         Dump.Print_Message
           (Msg =>
              "CPUID."
              & Strings.Img_Nobase (Byte (CPUID_LEAF_FEATURES))
              & "H.00H:EDX[bit "
              & Strings.Img (Item => Byte (Bit))
              & "] not set, mitigation unsupported, system init failure"));
   end Check_Cpuid_Feature;

end SK.Mitigations;
