--
--  Copyright (C) 2014, 2015  Reto Buerki <reet@codelabs.ch>
--  Copyright (C) 2014, 2015  Adrian-Ken Rueegsegger <ken@codelabs.ch>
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

with System;

with SK.VTd.Debug;
with SK.VTd.Dump;
with SK.VTd.Queue;

pragma $Release_Warnings
  (Off, "unit * is not referenced", Reason => "Only used for debug output");
with SK.Strings;
pragma $Release_Warnings (On, "unit * is not referenced");

package body SK.VTd
with
   Refined_State => (Invalidation_Queue => Inv_Queue)
is

   use Skp.IOMMU;

   --  Commands issued using the Global Command Register.
   type Global_Command_Kind is
     (Set_Root_Table_Pointer, Set_IR_Table_Pointer, Enable_Translation,
      Block_CF_Interrupts, Enable_Interrupt_Remapping,
      Enable_Queued_Invalidation, Disable_Queued_Invalidation);

   --  Maximum number of busy-loops to perform when waiting for the hardware to
   --  set a status flag.
   Loop_Count_Max : constant := 10000;

   --  Invalidation descriptors in order to invalidate all caches.
   Invalidation_Descriptors : constant
     array (Queue.Queue_Index range <>) of Queue.Descriptor_Type
     := (--  Global context-cache invalidation.
         0 => (Kind             => Queue.Context_Cache,
               Context_G        => 1,
               Context_Reserved => 0,
               High             => 0),
         --  Global IOTLB invalidation.
         1 => (Kind           => Queue.IOTLB,
               IOTLB_G        => 1,
               IOTLB_Reserved => 0,
               High           => 0),
         --  Global interrupt-entry-cache invalidation. Note: IEC_G is 0 for
         --  global invalidation; 1 would select a single entry.
         2 => (Kind         => Queue.Interrupt_Entry_Cache,
               IEC_G        => 0,
               IEC_Reserved => 0,
               High         => 0),
         --  Invalidation wait, IF=1 and FN=1.
         3 => (Kind          => Queue.Wait,
               Wait_IF       => 1,
               Wait_SW       => 0,
               Wait_FN       => 1,
               Wait_Reserved => 0,
               High          => 0));

   --  Invalidation queue tail, i.e. the index one past the last descriptor
   --  in Invalidation_Descriptors. Used as the IQT value and expected IQH
   --  after the queue drains.
   Invalidation_Queue_Tail : constant Bit_15_Type
     := Bit_15_Type (Invalidation_Descriptors'Length);

   Clear_Completion_Status : constant Reg_Inv_Completion_Status_Type
     := (IWC      => 1,
         Reserved => (others => 0));

   No_Wait_Interrupt : constant Reg_Fault_Event_Control_Type
     := (Reserved => (others => 0),
         IP       => 0,
         IM       => 1);

   type Inv_Queue_Array is array (IOMMU_Device_Range) of Queue.Queue_Array
   with
      Component_Size => Page_Size * 8,
      Alignment      => Page_Size;

   pragma Warnings
     (GNATprove, Off,
      "writing * is assumed to have no effects on other non-volatile objects",
      Reason => "Queue pages are mapped to memory shared with the IOMMU.");
   --D @Interface
   --D Consecutive kernel mappings of the per-IOMMU invalidation queues.
   Inv_Queue : Inv_Queue_Array
     with
       Import,
       Volatile,
       Async_Readers,
       Effective_Writes,
       Address => System'To_Address (IQ_Virtual_Addr);
   pragma Warnings
     (GNATprove, On,
      "writing * is assumed to have no effects on other non-volatile objects");

   -------------------------------------------------------------------------

   --  Check capabilities of IOMMU given by index. Return False if capability
   --  requirements are not met.
   procedure Check_Capabilities
     (Idx    :     IOMMU_Device_Range;
      Ctx    : out Crash_Audit_Types.VTd_IOMMU_Status_Type;
      Result : out Boolean)
   with
      Global  => (Input  => Skp.IOMMU.State),
      Depends => ((Ctx, Result) => (Skp.IOMMU.State, Idx))
   is
      Version : Reg_Version_Type;
      Caps    : Reg_Capability_Type;
      Extcaps : Reg_Extcapability_Type;
   begin
      Version := Read_Version (Index => Idx);
      Ctx.Version_Support := Version.MAX >= 1;
      pragma Debug
        (not Ctx.Version_Support,
         Dump.Print_Message
           (IOMMU   => Idx,
            Message => "Init: Unsupported IOMMU version "
            & Strings.Img (Word16 (Version.MAX) * 2 ** 8
              + Word16 (Version.MIN))));

      Caps := Read_Capability (Index => Idx);

      Ctx.Nr_Domains_OK := Caps.ND >= 2;
      pragma Debug
        (not Ctx.Nr_Domains_OK,
         Dump.Print_Message
           (IOMMU   => Idx,
            Message => "Init: IOMMU supports less than 256 domains"));

      Ctx.AGAW_Support := Caps.SAGAW (Cap_AGAW_Bit) = 1;
      pragma Debug
        (not Ctx.AGAW_Support,
         Dump.Print_Message
           (IOMMU   => Idx,
            Message => "Init: IOMMU SAGAW bit clear at position "
            & Strings.Img (Byte (Cap_AGAW_Bit))));

      Ctx.FR_Offset_Match := SK.Word16 (Caps.FRO) * 16
        = Skp.IOMMU.Config_Get_FR_Offset (Index => Idx);
      pragma Debug
        (not Ctx.FR_Offset_Match,
         Dump.Print_Message
           (IOMMU   => Idx,
            Message => "Init: IOMMU FR offset mismatch "
            & Strings.Img (Word16 (Caps.FRO) * 16)));

      Ctx.NFR_Match := Caps.NFR = Byte (Skp.IOMMU.Fault_Recording_Index'Last);
      pragma Debug
        (not Ctx.NFR_Match,
         Dump.Print_Message
           (IOMMU   => Idx,
            Message => "Init: Unsupported IOMMU NFR " & Strings.Img (Caps.NFR)
            & ", expected " & Strings.Img
              (Byte (Skp.IOMMU.Fault_Recording_Index'Last))));

      Extcaps := Read_Extended_Capability (Index => Idx);

      Ctx.IOTLB_Inv_Offset_Match := SK.Word16 (Extcaps.IRO) * 16 + 8
        = Skp.IOMMU.Config_Get_IOTLB_Inv_Offset (Index => Idx);
      pragma Debug
        (not Ctx.IOTLB_Inv_Offset_Match,
         Dump.Print_Message
           (IOMMU   => Idx,
            Message => "Init: IOMMU IOTLB invalidate offset mismatch "
            & Strings.Img (Word16 (Extcaps.IRO) * 16 + 8)));

      Ctx.IR_Support := Extcaps.IR = 1;
      pragma Debug
        (not Ctx.IR_Support,
         Dump.Print_Message
           (IOMMU   => Idx,
            Message => "Init: No support for IOMMU Interrupt Remapping"));

      Ctx.EIM_Support := Extcaps.EIM = 1;
      pragma Debug
        (not Ctx.EIM_Support,
         Dump.Print_Message
           (IOMMU   => Idx,
            Message => "Init: No support for IOMMU Extended Interrupt Mode"));

      Result := Ctx.Version_Support and
        Ctx.Nr_Domains_OK           and
        Ctx.AGAW_Support            and
        Ctx.FR_Offset_Match         and
        Ctx.NFR_Match               and
        Ctx.IOTLB_Inv_Offset_Match  and
        Ctx.IR_Support              and
        Ctx.EIM_Support;
   end Check_Capabilities;

   -------------------------------------------------------------------------

   procedure Check_State
     (Is_Valid : out Boolean;
      Ctx      : out Crash_Audit_Types.VTd_Init_Context_Type)
   is
      Needed_Caps_Present : Boolean;
   begin
      Is_Valid        := True;
      Ctx             := Crash_Audit_Types.Null_VTd_Init_Context;
      Ctx.IOMMU_Count := Byte'Mod (IOMMU_Device_Range'Last);

      for I in IOMMU_Device_Range loop
         Check_Capabilities (Idx    => I,
                             Ctx    => Ctx.Status (Positive (I)),
                             Result => Needed_Caps_Present);
         pragma Debug (not Needed_Caps_Present, Dump.Print_Message
                       (IOMMU   => I,
                        Message => "Capability check failed"));
         Is_Valid := Is_Valid and Needed_Caps_Present;
      end loop;
   end Check_State;

   -------------------------------------------------------------------------

   --  Set command register fields based on given status register values.
   --  The current state of the global command register must be reconstructed
   --  from the global status register since command register values are
   --  *undefined* when read, see Intel VT-d Specification, "10.4.4 Global
   --  Command Register".
   procedure Set_Command_From_Status
     (Command : out Reg_Global_Command_Type;
      Status  :     Reg_Global_Status_Type)
   with
      Depends => (Command => Status)
   is
   begin
      Command := (CFI      => Status.CFIS,
                  SIRTP    => 0,
                  IRE      => Status.IRES,
                  QIE      => Status.QIES,
                  WBF      => 0,
                  EAFL     => Status.AFLS,
                  SFL      => 0,
                  SRTP     => 0,
                  TE       => Status.TES,
                  Reserved => (others => 0));
   end Set_Command_From_Status;

   -------------------------------------------------------------------------

   --  Return True if the global status register shows that the given command
   --  has taken effect.
   function Command_Done
     (Command : Global_Command_Kind;
      Status  : Reg_Global_Status_Type)
      return Boolean
   with
      Depends => (Command_Done'Result => (Command, Status))
   is
   begin
      case Command is
         when Set_Root_Table_Pointer      => return Status.RTPS  = 1;
         when Set_IR_Table_Pointer        => return Status.IRTPS = 1;
         when Enable_Translation          => return Status.TES   = 1;
         when Block_CF_Interrupts         => return Status.CFIS  = 0;
         when Enable_Interrupt_Remapping  => return Status.IRES  = 1;
         when Enable_Queued_Invalidation  => return Status.QIES  = 1;
         when Disable_Queued_Invalidation => return Status.QIES  = 0;
      end case;
   end Command_Done;

   -------------------------------------------------------------------------

   --  Issue given global command to IOMMU with specified index and wait for
   --  its completion.
   procedure Execute_Global_Command
     (IOMMU   :     IOMMU_Device_Range;
      Command :     Global_Command_Kind;
      Success : out Boolean)
   with
      Global  => (In_Out => Skp.IOMMU.State),
      Depends => ((Skp.IOMMU.State, Success) => (Skp.IOMMU.State, IOMMU,
                                                 Command))
   is
      Global_Status  : Reg_Global_Status_Type;
      Global_Command : Reg_Global_Command_Type;
   begin
      Global_Status := Read_Global_Status (Index => IOMMU);
      Set_Command_From_Status (Command => Global_Command,
                               Status  => Global_Status);
      case Command is
         when Set_Root_Table_Pointer      => Global_Command.SRTP  := 1;
         when Set_IR_Table_Pointer        => Global_Command.SIRTP := 1;
         when Enable_Translation          => Global_Command.TE    := 1;
         when Block_CF_Interrupts         => Global_Command.CFI   := 0;
         when Enable_Interrupt_Remapping  => Global_Command.IRE   := 1;
         when Enable_Queued_Invalidation  => Global_Command.QIE   := 1;
         when Disable_Queued_Invalidation => Global_Command.QIE   := 0;
      end case;
      Write_Global_Command (Index => IOMMU,
                            Value => Global_Command);

      for I in 1 .. Loop_Count_Max loop
         Global_Status := Read_Global_Status (Index => IOMMU);
         exit when Command_Done (Command => Command,
                                 Status  => Global_Status);
      end loop;
      Success := Command_Done (Command => Command,
                               Status  => Global_Status);
   end Execute_Global_Command;

   -------------------------------------------------------------------------

   --  Program the invalidation queue address, reset the queue tail and enable
   --  queued invalidation through the global command register.
   procedure Setup_Queued_Invalidation
     (IOMMU   :     IOMMU_Device_Range;
      Success : out Boolean)
   with
      Global  => (In_Out => Skp.IOMMU.State),
      Depends => ((Skp.IOMMU.State, Success) => (Skp.IOMMU.State, IOMMU))
   is
      Null_IQ_Pointer : constant Reg_IQ_Pointer_Type
        := (Reserved_1 => 0,
            Index      => 0,
            Reserved_2 => (others => 0));
   begin
      Write_IQ_Address
        (Index => IOMMU,
         Value => (QS       => 0,
                   Reserved => (others => 0),
                   DW       => 0,
                   IQA      => IQ_Phys_Page_Frame (IOMMU)));
      Write_IQ_Tail
        (Index => IOMMU,
         Value => Null_IQ_Pointer);
      Execute_Global_Command
        (IOMMU   => IOMMU,
         Command => Enable_Queued_Invalidation,
         Success => Success);
   end Setup_Queued_Invalidation;

   -------------------------------------------------------------------------

   --  Invalidate all IOMMU caches by letting the given IOMMU process the
   --  invalidation queue and waiting for the final invalidation wait
   --  descriptor to complete. Success is set to True if the queue drained to
   --  the expected tail index and no invalidation queue, completion or timeout
   --  error was indicated.
   procedure Invalidate_Caches
     (IOMMU   :     IOMMU_Device_Range;
      Success : out Boolean)
   with
      Global  => (In_Out => Skp.IOMMU.State),
      Depends => ((Skp.IOMMU.State, Success) => (Skp.IOMMU.State, IOMMU))
   is
      Status       : Reg_Inv_Completion_Status_Type;
      IQ_Head      : Reg_IQ_Pointer_Type;
      Fault_Status : Reg_Fault_Status_Type;
   begin

      --  Never deliver a wait-completion interrupt, and clear a completion
      --  status possibly left set by firmware (IWC is RW1CS).

      Write_Inv_Event_Control
        (Index => IOMMU,
         Value => No_Wait_Interrupt);
      Write_Inv_Completion_Status
        (Index => IOMMU,
         Value => Clear_Completion_Status);

      Write_IQ_Tail
        (Index => IOMMU,
         Value => (Reserved_1 => 0,
                   Index      => Invalidation_Queue_Tail,
                   Reserved_2 => (others => 0)));

      --  Wait until all descriptors, including the final wait descriptor, are
      --  processed. The queue head must reach the expected tail.

      for I in 1 .. Loop_Count_Max loop
         Status  := Read_Inv_Completion_Status (Index => IOMMU);
         IQ_Head := Read_IQ_Head (Index => IOMMU);
         exit when Status.IWC = 1
           and IQ_Head.Index = Invalidation_Queue_Tail;
      end loop;

      Fault_Status := Read_Fault_Status (Index => IOMMU);
      Success := Status.IWC = 1
        and IQ_Head.Index = Invalidation_Queue_Tail
        and Fault_Status.IQE = 0
        and Fault_Status.ICE = 0
        and Fault_Status.ITE = 0;

      pragma Debug
        (not Success,
         Dump.Print_Message
           (IOMMU   => IOMMU,
            Message => "Cache invalidation error: IQH "
            & Strings.Img (Word32 (IQ_Head.Index))
            & ", FSTS IQE " & Strings.Img_Nobase (Byte (Fault_Status.IQE))
            & ", ICE " & Strings.Img_Nobase (Byte (Fault_Status.ICE))
            & ", ITE " & Strings.Img_Nobase (Byte (Fault_Status.ITE))
            & ", IQERCD "
            & Strings.Img (Read_IQ_Error_Record (Index => IOMMU))));
   end Invalidate_Caches;

   -------------------------------------------------------------------------

   procedure Clear_All_Fault_Records (IOMMU : Skp.IOMMU.IOMMU_Device_Range)
   is
   begin
      for I in Fault_Recording_Index'Range loop
         Clear_Fault_Record
           (IOMMU => IOMMU,
            FRI   => I);
      end loop;
   end Clear_All_Fault_Records;

   -------------------------------------------------------------------------

   procedure Clear_Fault_Record
     (IOMMU : Skp.IOMMU.IOMMU_Device_Range;
      FRI   : Skp.IOMMU.Fault_Recording_Index)
   is
      Fault_Recording : Reg_Fault_Recording_Type;
   begin
      Fault_Recording := Read_Fault_Recording
        (Index     => IOMMU,
         FRI       => FRI);
      Fault_Recording.F := 1;
      Write_Fault_Recording
        (Index => IOMMU,
         FRI   => FRI,
         Value => Fault_Recording);
   end Clear_Fault_Record;

   -------------------------------------------------------------------------

   procedure Clear_Fault_Overflow (IOMMU : Skp.IOMMU.IOMMU_Device_Range)
   is
      Fault_Status : constant Reg_Fault_Status_Type
        := (PFO      => 1,
            PPF      => 0,
            AFO      => 0,
            APF      => 0,
            IQE      => 0,
            ICE      => 0,
            ITE      => 0,
            PRO      => 0,
            FRI      => 0,
            Reserved => 0);
   begin
      Write_Fault_Status
        (Index => IOMMU,
         Value => Fault_Status);
   end Clear_Fault_Overflow;

   -------------------------------------------------------------------------

   procedure Clear_Fault_Status (IOMMU : Skp.IOMMU.IOMMU_Device_Range)
   is
      Fault_Status : constant Reg_Fault_Status_Type
        := (PFO      => 1,
            PPF      => 0,
            AFO      => 1,
            APF      => 0,
            IQE      => 1,
            ICE      => 1,
            ITE      => 1,
            PRO      => 1,
            FRI      => 0,
            Reserved => 0);
   begin
      Write_Fault_Status
        (Index => IOMMU,
         Value => Fault_Status);
   end Clear_Fault_Status;

   -------------------------------------------------------------------------

   --  Sets the fault event interrupt mask of the specified IOMMU to the given
   --  state. Setting the mask to true prohibits hardware from generating an
   --  interrupt when a fault event occurs.
   procedure Set_Fault_Event_Mask
     (IOMMU  : IOMMU_Device_Range;
      Enable : Boolean)
   with
      Global  => (In_Out => Skp.IOMMU.State),
      Depends => (Skp.IOMMU.State =>+ (IOMMU, Enable))
   is
      Fault_Event_Control : Reg_Fault_Event_Control_Type;
   begin
      Fault_Event_Control := Read_Fault_Event_Control
        (Index => IOMMU);
      Fault_Event_Control.IM := (if Enable then 1 else 0);
      Write_Fault_Event_Control
        (Index => IOMMU,
         Value => Fault_Event_Control);
   end Set_Fault_Event_Mask;

   -------------------------------------------------------------------------

   --  Invalidate context cache of IOMMU with given index.
   procedure Invalidate_Context_Cache
     (IOMMU   :     IOMMU_Device_Range;
      Success : out Boolean)
   with
      Global  => (In_Out => Skp.IOMMU.State),
      Depends => ((Skp.IOMMU.State, Success) => (Skp.IOMMU.State, IOMMU))
   is
      Context_Command : Reg_Context_Command_Type;
   begin

      --  Explicitly set Unused values to 0.

      Context_Command.Unused := (others => 0);
      Context_Command.ICC    := 1;
      Context_Command.CIRG   := 1;
      Context_Command.CAIG   := 0;

      Write_Context_Command
        (Index => IOMMU,
         Value => Context_Command);

      for J in 1 .. Loop_Count_Max loop
         Context_Command := Read_Context_Command (Index => IOMMU);
         exit when Context_Command.ICC = 0;
      end loop;
      Success := Context_Command.ICC = 0 and then Context_Command.CAIG = 1;
   end Invalidate_Context_Cache;

   -------------------------------------------------------------------------

   --  Flush IOTLB of IOMMU with given index.
   procedure Flush_IOTLB
     (IOMMU   :     IOMMU_Device_Range;
      Success : out Boolean)
   with
      Global  => (In_Out => Skp.IOMMU.State),
      Depends => ((Skp.IOMMU.State, Success) => (Skp.IOMMU.State, IOMMU))
   is
      IOTLB_Invalidate : Reg_IOTLB_Invalidate;
   begin
      IOTLB_Invalidate := Read_IOTLB_Invalidate (Index => IOMMU);

      IOTLB_Invalidate.IIRG := 1;
      IOTLB_Invalidate.IVT  := 1;
      IOTLB_Invalidate.IAIG := 0;

      Write_IOTLB_Invalidate
        (Index => IOMMU,
         Value => IOTLB_Invalidate);

      for J in 1 .. Loop_Count_Max loop
         IOTLB_Invalidate := Read_IOTLB_Invalidate (Index => IOMMU);
         exit when IOTLB_Invalidate.IVT = 0;
      end loop;
      Success := IOTLB_Invalidate.IVT = 0 and IOTLB_Invalidate.IAIG = 1;
   end Flush_IOTLB;

   -------------------------------------------------------------------------

   --  Write all descriptors required for full invalidation into the queue of
   --  the given IOMMU.
   procedure Write_Invalidation_Queue (IOMMU : IOMMU_Device_Range)
   with
      Global  => (In_Out => Inv_Queue),
      Depends => (Inv_Queue =>+ IOMMU)
   is
      use type SK.VTd.Queue.Queue_Index;

      Invalid_Descriptor : constant Queue.Descriptor_Type
        := (Kind             => Queue.Invalid,
            Invalid_Reserved => 0,
            High             => 0);
   begin
      for I in Invalidation_Descriptors'Range loop
         Inv_Queue (IOMMU) (I) := Invalidation_Descriptors (I);
      end loop;

      for I in Queue.Queue_Index range
        Invalidation_Descriptors'Last + 1 .. Queue.Queue_Index'Last
      loop
         Inv_Queue (IOMMU) (I) := Invalid_Descriptor;
      end loop;
   end Write_Invalidation_Queue;

   -------------------------------------------------------------------------

   procedure VTd_Error
     (IOMMU   : IOMMU_Device_Range;
      Message : String;
      Reason  : Crash_Audit_Types.VTd_Reason_Range)
   with
      Global  => (Input  => CPU_Info.APIC_ID,
                  In_Out => (Crash_Audit.State, X86_64.State)),
      Depends => ((Crash_Audit.State,
                   X86_64.State) => (Reason, CPU_Info.APIC_ID,
                                     Crash_Audit.State, X86_64.State),
                  null => (IOMMU, Message)),
      No_Return
   is
      Audit_Entry : Crash_Audit.Entry_Type;
   begin
      pragma Debug (VTd.Dump.Print_Message
                    (IOMMU   => IOMMU,
                     Message => Message));
      Crash_Audit.Allocate (Audit => Audit_Entry);
      Crash_Audit.Set_Reason (Audit  => Audit_Entry,
                              Reason => Reason);
      Crash_Audit.Finalize (Audit => Audit_Entry);
   end VTd_Error;

   -------------------------------------------------------------------------

   procedure Initialize
   is
      use Crash_Audit_Types;

      Status : Boolean;
      IRT_Address : constant Reg_IRT_Address
        := (IRTA     => IR_Table_Phys_Address,
            S        => IR_Table_Size,
            EIME     => 1,
            Reserved => (others => 0));
   begin
      for I in IOMMU_Device_Range loop

         --  Explicitly disable QI (required on DELL R*40 servers).

         Execute_Global_Command
           (IOMMU   => I,
            Command => Disable_Queued_Invalidation,
            Success => Status);
         if not Status then
            VTd_Error
              (IOMMU   => I,
               Message => "Unable to disable queued invalidation",
               Reason  => VTd_Unable_To_Disable_QI);
         end if;

         --  Clear fault status after QI has been disabled, so an invalidation
         --  queue set up by firmware cannot restart fetching descriptors.

         Set_Fault_Event_Mask (IOMMU  => I,
                               Enable => True);
         Clear_All_Fault_Records (IOMMU => I);
         Clear_Fault_Status (IOMMU => I);
         pragma Debug (Debug.Setup_Fault_Interrupt (IOMMU => I));
         pragma Debug (Set_Fault_Event_Mask (IOMMU  => I,
                                             Enable => False));

         --  DMAR

         Write_Root_Table_Address
           (Index => I,
            Value => Root_Table_Address);
         Execute_Global_Command
           (IOMMU   => I,
            Command => Set_Root_Table_Pointer,
            Success => Status);
         if not Status then
            VTd_Error
              (IOMMU   => I,
               Message => "Unable to set root table address",
               Reason  => VTd_Unable_To_Set_DMAR_Root_Table);
         end if;

         Invalidate_Context_Cache
           (IOMMU   => I,
            Success => Status);
         if not Status then
            VTd_Error
              (IOMMU   => I,
               Message => "Unable to invalidate context cache",
               Reason  => VTd_Unable_To_Invalidate_Ctx_Cache);
         end if;

         Flush_IOTLB (IOMMU   => I,
                      Success => Status);
         if not Status then
            VTd_Error
              (IOMMU   => I,
               Message => "Unable to flush IOTLB",
               Reason  => VTd_Unable_To_Flush_IOTLB);
         end if;

         Execute_Global_Command
           (IOMMU   => I,
            Command => Enable_Translation,
            Success => Status);
         if not Status then
            VTd_Error
              (IOMMU   => I,
               Message => "Error enabling translation",
               Reason  => VTd_Unable_To_Enable_Translation);
         end if;

         --  IR

         Write_IRT_Address
           (Index => I,
            Value => IRT_Address);
         Execute_Global_Command
           (IOMMU   => I,
            Command => Set_IR_Table_Pointer,
            Success => Status);
         if not Status then
            VTd_Error
              (IOMMU   => I,
               Message => "Unable to set IR table address",
               Reason  => VTd_Unable_To_Set_IR_Table);
         end if;

         Execute_Global_Command
           (IOMMU   => I,
            Command => Block_CF_Interrupts,
            Success => Status);
         if not Status then
            VTd_Error
              (IOMMU   => I,
               Message => "Unable to block CF interrupts",
               Reason  => VTd_Unable_To_Block_CF);
         end if;

         Execute_Global_Command
           (IOMMU   => I,
            Command => Enable_Interrupt_Remapping,
            Success => Status);
         if not Status then
            VTd_Error
              (IOMMU   => I,
               Message => "Error enabling interrupt remapping",
               Reason  => VTd_Unable_To_Enable_IR);
         end if;

         declare
            Dummy : constant Reg_Global_Status_Type
              := Read_Global_Status (Index => I);
         begin
            pragma Debug (VTd.Dump.Print_Global_Status
                          (IOMMU  => I,
                           Status => Dummy));
            pragma Debug (VTd.Dump.Print_IQ_Head (IOMMU => I));
         end;
      end loop;
   end Initialize;

end SK.VTd;
