--
--  Copyright (C) 2014  Reto Buerki <reet@codelabs.ch>
--  Copyright (C) 2014  Adrian-Ken Rueegsegger <ken@codelabs.ch>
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

with Skp.IOMMU;

with SK.CPU_Info;
with SK.Crash_Audit;
with SK.Crash_Audit_Types;

--D @Interface
--D This package provides facilities to interact with the IOMMU as specified by
--D Intel \cite{intelvtd}. It is required for DMA and Interrupt Remapping to
--D isolate hardware devices according to the system policy.
package SK.VTd
with
   Abstract_State =>
     (Invalidation_Queue with External => (Async_Readers,
                                           Effective_Writes)),
   Initializes    => Invalidation_Queue
is

   --  Check validity of initial VT-d subsystem state.
   procedure Check_State
     (Is_Valid : out Boolean;
      Ctx      : out Crash_Audit_Types.VTd_Init_Context_Type)
   with
      Global => (Input => Skp.IOMMU.State);

   --  Initialize VT-d device isolation.
   procedure Initialize
   with
      Global  => (Input  => CPU_Info.APIC_ID,
                  In_Out => (Crash_Audit.State, Invalidation_Queue,
                             Skp.IOMMU.State, X86_64.State)),
      Depends => ((Crash_Audit.State,
                   X86_64.State)      => (CPU_Info.APIC_ID, Crash_Audit.State,
                                          Skp.IOMMU.State, X86_64.State),
                  Invalidation_Queue  =>+ Skp.IOMMU.State,
                  Skp.IOMMU.State =>+ null);

private

   --  Clears the Fault recording register given by FRI of the specified IOMMU.
   procedure Clear_Fault_Record
     (IOMMU : Skp.IOMMU.IOMMU_Device_Range;
      FRI   : Skp.IOMMU.Fault_Recording_Index)
   with
      Global  => (In_Out => Skp.IOMMU.State),
      Depends => (Skp.IOMMU.State =>+ (IOMMU, FRI));

   --  Clears the Primary Fault Overflow flag of the specified IOMMU.
   procedure Clear_Fault_Overflow (IOMMU : Skp.IOMMU.IOMMU_Device_Range)
   with
      Global  => (In_Out => Skp.IOMMU.State),
      Depends => (Skp.IOMMU.State =>+ IOMMU);

   --  Clears all Fault recording registers of the specified IOMMU.
   procedure Clear_All_Fault_Records (IOMMU : Skp.IOMMU.IOMMU_Device_Range)
   with
      Global  => (In_Out => Skp.IOMMU.State),
      Depends => (Skp.IOMMU.State =>+ IOMMU);

end SK.VTd;
