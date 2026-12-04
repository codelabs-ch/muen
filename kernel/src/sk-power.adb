--
--  Copyright (C) 2016  Reto Buerki <reet@codelabs.ch>
--  Copyright (C) 2016  Adrian-Ken Rueegsegger <ken@codelabs.ch>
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

with SK.IO;
with SK.CPU;
with SK.Delays;
with SK.Dump;

with Skp.Hardware;

package body SK.Power
is

   -------------------------------------------------------------------------

   procedure Shutdown
   is
      --  Enable S5 soft-off (1 << 13).
      ACPI_PM1_CNT_SLP_EN : constant := 16#2000#;
   begin
      pragma Debug (Dump.Print_Message (Msg => "System will shutdown"));

      IO.Outw (Port  => Skp.Hardware.System_Board_Poweroff_Port,
               Value => Skp.Hardware.System_Board_Pm1a_Cnt_Slp_Typ
               or ACPI_PM1_CNT_SLP_EN);

      --  Somehow we survived, stop the CPU.

      CPU.Stop;
   end Shutdown;

   -------------------------------------------------------------------------

   procedure Reboot (Power_Cycle : Boolean)
   is
      FULL_RST    : constant := 2#1000#; --  Power cycle.
      RST_CPU     : constant := 2#0100#; --  Do the actual reset.
      SYS_RST     : constant := 2#0010#; --  CPU soft (0) or hard (1) reset.
      Reset_Delay : constant := 50;      --  Delay after register write in us

      Code : Byte := SYS_RST;
   begin
      pragma Debug (Dump.Print_Message (Msg => "System will reboot"));

      if Power_Cycle then
         Code := Code or FULL_RST;
      end if;

      --  Ensure a 0-to-1 transition on RST_CPU: write the command with
      --  RST_CPU clear first, then write it with RST_CPU set. Also add
      --  a short delay after each register write, see Linux kernel,
      --  arch/x86/kernel/reboot.c, native_machine_emergency_restart.

      IO.Outb (Port  => Skp.Hardware.System_Board_Reset_Port,
               Value => Code);
      Delays.U_Delay (US => Reset_Delay);
      IO.Outb (Port  => Skp.Hardware.System_Board_Reset_Port,
               Value => Code or RST_CPU);
      Delays.U_Delay (US => Reset_Delay);

      --  Somehow we survived, stop the CPU.

      CPU.Stop;
   end Reboot;

end SK.Power;
