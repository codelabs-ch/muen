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
with SK.Mitigations.VM_Entry.IBPB;
with SK.Mitigations.VM_Entry.L1D_Flush;
with SK.Mitigations.VM_Entry.Verw;
with SK.Mitigations.VM_Exit;

package body SK.Mitigations
is

   CPUID_LEAF_FEATURES : constant := 16#7#;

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

   -------------------------------------------------------------------------

   procedure Check_Cpuid_Feature
     (Subleaf : Interfaces.Unsigned_32;
      Bit     : Natural;
      Reason  : Crash_Audit_Types.Reason_Type)
   is
      Audit      : Crash_Audit.Entry_Type;
      Unused_EAX : Interfaces.Unsigned_32;
      Unused_EBX : Interfaces.Unsigned_32;
      Unused_ECX : Interfaces.Unsigned_32;
      EDX        : Interfaces.Unsigned_32;
      Ctx        : Crash_Audit_Types.Mitigations_Context_Type
        := Crash_Audit_Types.Null_Mitigations_Context;
   begin
      Unused_EAX := CPUID_LEAF_FEATURES;
      Unused_ECX := Subleaf;
      CPU.CPUID
        (EAX => Unused_EAX,
         EBX => Unused_EBX,
         ECX => Unused_ECX,
         EDX => EDX);
      if (EDX and Interfaces.Shift_Left
        (Value  => Interfaces.Unsigned_32 (1),
         Amount => Bit)) = 0
      then
         pragma Debug
           (Apic.Is_BSP,
            Dump.Print_Message
              (Msg =>
                 "CPUID."
                 & Strings.Img_Nobase (Byte (CPUID_LEAF_FEATURES))
                 & "H.00H:EDX[bit "
                 & Strings.Img (Item => Byte (Bit))
                 & "] not set, mitigation unsupported, system init failure"));
         Ctx.Cpuid_Value := EDX;
         Crash_Audit.Allocate (Audit => Audit);
         Crash_Audit.Set_Reason
           (Audit  => Audit,
            Reason => Reason);
         Crash_Audit.Set_Mitigations_Context
           (Audit   => Audit,
            Context => Ctx);
         Crash_Audit.Finalize (Audit => Audit);
      end if;
   end Check_Cpuid_Feature;

end SK.Mitigations;
