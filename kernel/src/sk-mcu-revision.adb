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

package body SK.MCU.Revision
is

   IA32_BIOS_SIGN_ID : constant := 16#8b#;

   -------------------------------------------------------------------------

   procedure Get_Update_Revision (Value : out SK.Word32)
   is
      Unused_EAX, Unused_EBX, Unused_ECX, Unused_EDX : SK.Word32;
   begin
      SK.CPU.Write_MSR64
        (Register => IA32_BIOS_SIGN_ID,
         Value    => 0);
      Unused_EAX := 1;
      Unused_ECX := 0;
      pragma Warnings
        (GNATprove, Off, "statement has no effect",
         Reason => "The effect is to trigger the sign ID update");
      SK.CPU.CPUID
        (EAX => Unused_EAX,
         EBX => Unused_EBX,
         ECX => Unused_ECX,
         EDX => Unused_EDX);
      pragma Warnings (GNATprove, On, "statement has no effect");
      SK.CPU.Get_MSR
        (Register => IA32_BIOS_SIGN_ID,
         Low      => Unused_EAX,
         High     => Value);
   end Get_Update_Revision;

end SK.MCU.Revision;
