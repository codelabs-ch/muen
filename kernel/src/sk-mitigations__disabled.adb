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

package body SK.Mitigations
with
   SPARK_Mode => Off
is

   -------------------------------------------------------------------------

   procedure Check_State
     (Reason  : out Crash_Audit_Types.Reason_Type;
      Context : out Crash_Audit_Types.Mitigations_Context_Type)
   is
   begin
      Reason  := Crash_Audit_Types.Reason_Undefined;
      Context := Crash_Audit_Types.Null_Mitigations_Context;
   end Check_State;

   -------------------------------------------------------------------------

   procedure Check_Cpuid_Feature
     (Subleaf  : Interfaces.Unsigned_32;
      Bit      : Natural;
      Is_Valid :    out Boolean;
      Context  : in out Crash_Audit_Types.Mitigations_Context_Type)
   is
      pragma Unreferenced (Subleaf, Bit, Context);
   begin
      Is_Valid := True;
   end Check_Cpuid_Feature;

end SK.Mitigations;
