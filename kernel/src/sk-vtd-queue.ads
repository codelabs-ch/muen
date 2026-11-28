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

--D @Interface
--D This package specifies data types such as descriptors and the queue of the
--D Intel VT-d Queued Invalidation interface, see Intel VT-d Specification,
--D "6.5.2 Queued Invalidation Interface".
package SK.VTd.Queue
is

   --D @Interface
   --D The different Intel VT-d invalidation descriptors, see Intel VT-d
   --D Specification, "6.5.2 Queued Invalidation Interface".
   type Descriptor_Kind is
     (Invalid, Context_Cache, IOTLB, Interrupt_Entry_Cache, Wait)
   with Size => 4;
   for Descriptor_Kind use
     (Invalid               => 0,
      Context_Cache         => 1,
      IOTLB                 => 2,
      Interrupt_Entry_Cache => 4,
      Wait                  => 5);

   pragma Warnings
     (GNATprove, Off, "pragma ""Suppress_Initialization"" ignored*",
      Reason => "Only affects code generation");
   --D @Interface
   --D A VT-d invalidation descriptor, see Intel VT-d Specification,
   --D "6.5.2 Queued Invalidation Interface".
   --  The default discriminant is required because array components must be
   --  definite. It also introduces an implicit initialization procedure, which
   --  would lead to generation of implicit loops. Thus add the
   --  Suppress_Initialization aspect to avoid the issue.
   type Descriptor_Type (Kind : Descriptor_Kind := Invalid) is record
      High : Word64;
      case Kind is
         when Invalid =>
            Invalid_Reserved : Bit_60_Type;
         when Context_Cache =>
            Context_G        : Bit_Type;
            Context_Reserved : Bit_59_Type;
         when IOTLB =>
            IOTLB_G        : Bit_Type;
            IOTLB_Reserved : Bit_59_Type;
         when Interrupt_Entry_Cache =>
            IEC_G        : Bit_Type;
            IEC_Reserved : Bit_59_Type;
         when Wait =>
            Wait_IF       : Bit_Type;
            Wait_SW       : Bit_Type;
            Wait_FN       : Bit_Type;
            Wait_Reserved : Bit_57_Type;
      end case;
   end record
     with
       Size                  => 128,
       Suppress_Initialization;
   pragma Warnings
     (GNATprove, On, "pragma ""Suppress_Initialization"" ignored*");

   pragma Warnings
     (Off, "*-bit gap before component ""High""",
      Reason => "High is declared before the variant part; its low-word bits "
      & "are covered by the active variant");
   pragma Warnings
     (Off, "memory layout out of order",
      Reason => "High uses byte offset 8 and is declared before the low-word "
      & "variant components");
   for Descriptor_Type use record
      Kind             at 0 range 0 .. 3;
      High             at 8 range 0 .. 63;
      Invalid_Reserved at 0 range 4 .. 63;
      Context_G        at 0 range 4 .. 4;
      Context_Reserved at 0 range 5 .. 63;
      IOTLB_G          at 0 range 4 .. 4;
      IOTLB_Reserved   at 0 range 5 .. 63;
      IEC_G            at 0 range 4 .. 4;
      IEC_Reserved     at 0 range 5 .. 63;
      Wait_IF          at 0 range 4 .. 4;
      Wait_SW          at 0 range 5 .. 5;
      Wait_FN          at 0 range 6 .. 6;
      Wait_Reserved    at 0 range 7 .. 63;
   end record;
   pragma Warnings
     (On, "memory layout out of order");
   pragma Warnings
     (On, "*-bit gap before component ""High""");

   --D @Interface
   --D Index type for an invalidation queue with size 4KB.
   type Queue_Index is mod 2 ** 8;

   --D @Interface
   --D A VT-d invalidation queue with 256 128-bit descriptors, i.e. one 4 KB
   --D page.
   type Queue_Array is array (Queue_Index) of Descriptor_Type
     with
       Component_Size => 128,
       Size           => Page_Size * 8,
       Alignment      => Page_Size;

end SK.VTd.Queue;
