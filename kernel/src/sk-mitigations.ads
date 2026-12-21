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

with X86_64;

with SK.Crash_Audit_Types;

--D @Interface
--D This package runs the boot-time mitigation checks. The individual
--D checks live in the Arch_Cap, MCU, VM_Entry and VM_Exit children.
package SK.Mitigations
is

   --  Verify the enabled mitigation policy prerequisites: microcode
   --  revision floor, IA32_ARCH_CAPABILITIES mask and CPUID features.
   --  Return the failure reason and the measured values.
   procedure Check_State
     (Reason  : out Crash_Audit_Types.Reason_Type;
      Context : out Crash_Audit_Types.Mitigations_Context_Type)
   with
      Global  => (In_Out => X86_64.State),
      Depends => (X86_64.State      =>+ null,
                  (Reason, Context) => X86_64.State);

private

   CPUID_IBRS_IBPB_BIT : constant := 26;

   --  Shared boot-time CPUID feature check for the enabled mitigation
   --  primitives. The check is compiled in unconditionally; the
   --  per-mitigation enablement selects which callers exist.
   procedure Check_Cpuid_Feature
     (Subleaf  : Interfaces.Unsigned_32;
      Bit      : Natural;
      Is_Valid :    out Boolean;
      Context  : in out Crash_Audit_Types.Mitigations_Context_Type)
   with
      Pre     => Bit <= 31,
      Global  => (Input => X86_64.State),
      Depends => (Context  =>+ (Subleaf, X86_64.State),
                  Is_Valid => (Bit, Subleaf, X86_64.State));

end SK.Mitigations;
