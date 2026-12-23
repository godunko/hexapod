--
--  Copyright (C) 2026, Vadim Godunko <vgodunko@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

--  This package provides definitions for the DMA peripheral registers of
--  the second generation of STM32 DMA peripherals, used on the following
--  microcontroller series:
--   * STM32G4 [RM0440]

pragma Ada_2022;

with A0B.Storage;
with A0B.Types;

package A0B.Peripherals.DMA
  with Pure, No_Elaboration_Code_All
is

   type DMA_Channel is range 1 .. 8;
   --  Number of DMA channels available on the STM32G4 series can vary
   --  depending on the specific microcontroller model and be 6 or 8.

   type Priority_Level is (Low, Medium, High, Very_High) with Size => 2;

   type Item_Size is (Byte, Half_Word, Word, Reserved) with Size => 2;

   DMA_ISR_Offset  : constant := 16#00#;
   DMA_IFCR_Offset : constant := 16#04#;
   DMA_CCR1_Offset : constant := 16#08#;

   -------------
   -- DMA_ISR --
   -------------

   type DMA_ISR_Channel is record
      TEIF : Boolean;
      HTIF : Boolean;
      TCIF : Boolean;
      GIF  : Boolean;
   end record with Size => 4;

   for DMA_ISR_Channel use record
      GIF  at 0 range 0 .. 0;
      TCIF at 0 range 1 .. 1;
      HTIF at 0 range 2 .. 2;
      TEIF at 0 range 3 .. 3;
   end record;

   type DMA_ISR_Channel_Array is array (DMA_Channel) of DMA_ISR_Channel
   with Size => 32, Component_Size => 4;

   type DMA_ISR_Register is record
      Channel : DMA_ISR_Channel_Array;
   end record with Size => 32;

   --------------
   -- DMA_IFCR --
   --------------

   type DMA_IFCR_Channel is record
      CTEIF : Boolean := False;
      CHTIF : Boolean := False;
      CTCIF : Boolean := False;
      CGIF  : Boolean := False;
   end record with Size => 4;

   for DMA_IFCR_Channel use record
      CGIF  at 0 range 0 .. 0;
      CTCIF at 0 range 1 .. 1;
      CHTIF at 0 range 2 .. 2;
      CTEIF at 0 range 3 .. 3;
   end record;

   type DMA_IFCR_Channel_Array is array (DMA_Channel) of DMA_IFCR_Channel
   with Size => 32, Component_Size => 4;

   type DMA_IFCR_Register is record
      Channel : DMA_IFCR_Channel_Array;
   end record with Size => 32;

   --------------
   -- DMA_CCRx --
   --------------

   type DMA_CCRx_Register is record
      Reserved_31_15 : A0B.Types.Reserved_17;
      MEM2MEM        : Boolean;
      PL             : Priority_Level;
      MSIZE          : Item_Size;
      PSIZE          : Item_Size;
      MINC           : Boolean;
      PINC           : Boolean;
      CIRC           : Boolean;
      DIR            : Boolean;
      TEIE           : Boolean;
      HTIE           : Boolean;
      TCIE           : Boolean;
      EN             : Boolean;
   end record with Size => 32;

   for DMA_CCRx_Register use record
      EN             at 0 range 0 .. 0;
      TCIE           at 0 range 1 .. 1;
      HTIE           at 0 range 2 .. 2;
      TEIE           at 0 range 3 .. 3;
      DIR            at 0 range 4 .. 4;
      CIRC           at 0 range 5 .. 5;
      PINC           at 0 range 6 .. 6;
      MINC           at 0 range 7 .. 7;
      PSIZE          at 0 range 8 .. 9;
      MSIZE          at 0 range 10 .. 11;
      PL             at 0 range 12 .. 13;
      MEM2MEM        at 0 range 14 .. 14;
      Reserved_31_15 at 0 range 15 .. 31;
   end record;

   ----------------
   -- DMA_CNDTRx --
   ----------------

   type DMA_CNDTRx_Register is record
      Reserved_31_16 : A0B.Types.Reserved_16;
      NDT            : A0B.Types.Unsigned_16;
   end record with Size => 32;

   for DMA_CNDTRx_Register use record
      NDT            at 0 range 0 .. 15;
      Reserved_31_16 at 0 range 16 .. 31;
   end record;

   ---------------
   -- DMA_CPARx --
   ---------------

   type DMA_CPARx_Register is record
      PA : A0B.Storage.Address;
   end record with Size => 32;

   for DMA_CPARx_Register use record
      PA at 0 range 0 .. 31;
   end record;

   ---------------
   -- DMA_CMARx --
   ---------------

   type DMA_CMARx_Register is record
      MA : A0B.Storage.Address;
   end record with Size => 32;

   for DMA_CMARx_Register use record
      MA at 0 range 0 .. 31;
   end record;

   ---------
   -- DMA --
   ---------

   type DMA_Channel_Registers is record
      DMA_CCR   : DMA_CCRx_Register   with Volatile, Full_Access_Only;
      DMA_CNDTR : DMA_CNDTRx_Register with Volatile, Full_Access_Only;
      DMA_CPAR  : DMA_CPARx_Register  with Volatile, Full_Access_Only;
      DMA_CMAR  : DMA_CMARx_Register  with Volatile, Full_Access_Only;
   end record with Size => 160;

   for DMA_Channel_Registers use record
      DMA_CCR   at 0  range 0 .. 31;
      DMA_CNDTR at 4  range 0 .. 31;
      DMA_CPAR  at 8  range 0 .. 31;
      DMA_CMAR  at 12 range 0 .. 31;
   end record;

   type DMA_Channel_Registers_Array is
     array (DMA_Channel) of DMA_Channel_Registers
   with Size => 1_280, Component_Size => 160;

   type DMA_Registers is record
      DMA_ISR  : DMA_ISR_Register  with Volatile, Full_Access_Only;
      DMA_IFCR : DMA_IFCR_Register with Volatile, Full_Access_Only;
      Channel  : DMA_Channel_Registers_Array;
   end record;

   for DMA_Registers use record
      DMA_ISR  at DMA_ISR_Offset  range 0 .. 31;
      DMA_IFCR at DMA_IFCR_Offset range 0 .. 31;
      Channel  at DMA_CCR1_Offset range 0 .. 1_279;
   end record;

end A0B.Peripherals.DMA;