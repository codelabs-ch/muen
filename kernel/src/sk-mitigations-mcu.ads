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

with X86_64;

with SK.Crash_Audit_Types;

--D @Interface
--D This package verifies the microcode revision floor of the mitigation
--D policy.
package SK.Mitigations.MCU
is

   --  Verify that the loaded microcode revision meets the policy floor. Fill
   --  Context with the measured and required revisions, and set Reason on
   --  failure.
   procedure Check
     (Reason  :    out Crash_Audit_Types.Reason_Type;
      Context : in out Crash_Audit_Types.Mitigations_Context_Type)
   with
      Global  => (In_Out => X86_64.State),
      Depends => (X86_64.State =>+ null,
                  Context      =>+ X86_64.State,
                  Reason       => X86_64.State),
      Inline_Always;

end SK.Mitigations.MCU;
