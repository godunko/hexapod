--
--  Copyright (C) 2025, Vadim Godunko <vgodunko@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

--  This package provides definitions for the GPIO peripheral registers of
--  the second generation of STM32 GPIO peripherals, used on the following
--  microcontroller series:
--   * STM32G4 [RM0440]

with A0B.Types;

package A0B.Peripherals.GPIO
  with Pure, No_Elaboration_Code_All
is

   type GPIO_Line_Identifier is new A0B.Types.Unsigned_4;

   type GPIO_Output_Mode is (Push_Pull, Open_Drain) with Size => 1;

   type GPIO_Output_Speed is (Low, Medium, High, Very_High) with Size => 2;

   type GPIO_Pull_Mode is (No_Pull, Pull_Up, Pull_Down) with Size => 2;

   type GPIO_Alternative_Function is new A0B.Types.Unsigned_4;

   GPIO_MODER_Offset   : constant := 16#00#;
   GPIO_OTYPER_Offset  : constant := 16#04#;
   GPIO_OSPEEDR_Offset : constant := 16#08#;
   GPIO_PUPDR_Offset   : constant := 16#0C#;
   GPIO_IDR_Offset     : constant := 16#10#;
   GPIO_ODR_Offset     : constant := 16#14#;
   GPIO_BSRR_Offset    : constant := 16#18#;
   GPIO_LCKR_Offset    : constant := 16#1C#;
   GPIO_AFR_Offset     : constant := 16#20#;  --  and 16#24#

   --------------
   -- GPIO_AFR --
   --------------

   type GPIO_AFR_AFR_Array is
     array (GPIO_Line_Identifier) of GPIO_Alternative_Function
       with Component_Size => 4, Size => 64;

   type GPIO_AFR_Register is record
      AFR : GPIO_AFR_AFR_Array;
   end record with Size => 64;

   ---------------
   -- GPIO_BSRR --
   ---------------

   type GPIO_BSRR_BS_Array is array (GPIO_Line_Identifier) of Boolean
     with Component_Size => 1, Size => 16;

   type GPIO_BSRR_BR_Array is array (GPIO_Line_Identifier) of Boolean
     with Component_Size => 1, Size => 16;

   type GPIO_BSRR_Register is record
      BR : GPIO_BSRR_BR_Array;
      BS : GPIO_BSRR_BS_Array;
   end record with Size => 32;

   for GPIO_BSRR_Register use record
      BS at 0 range 0 .. 15;
      BR at 0 range 16 .. 31;
   end record;

   --------------
   -- GPIO_IDR --
   --------------

   type GPIO_IDR_ID_Array is array (GPIO_Line_Identifier) of Boolean
     with Component_Size => 1, Size => 16;

   type GPIO_IDR_Register is record
      Reserved_16_31 : A0B.Types.Reserved_16;
      ID             : GPIO_IDR_ID_Array;
   end record with Size => 32;

   for GPIO_IDR_Register use record
      ID             at 0 range 0 .. 15;
      Reserved_16_31 at 0 range 16 .. 31;
   end record;

   ---------------
   -- GPIO_LCKR --
   ---------------

   type GPIO_LCKR_LCK_Array is array (GPIO_Line_Identifier) of Boolean
     with Component_Size => 1, Size => 16;

   type GPIO_LCKR_Register is record
      Reserved_17_31 : A0B.Types.Reserved_15;
      LCKK           : Boolean;
      LCK            : GPIO_LCKR_LCK_Array;
   end record with Size => 32;

   for GPIO_LCKR_Register use record
      LCK            at 0 range 0 .. 15;
      LCKK           at 0 range 16 .. 16;
      Reserved_17_31 at 0 range 17 .. 31;
   end record;

   ----------------
   -- GPIO_MODER --
   ----------------

   type GPIO_MODER_MODER_Field is
     (Input,
      Output,
      Alternate,
      Analog) with Size => 2;

   type GPIO_MODER_MODER_Array is
     array (GPIO_Line_Identifier) of GPIO_MODER_MODER_Field
       with Component_Size => 2, Size => 32;

   type GPIO_MODER_Register is record
      MODER : GPIO_MODER_MODER_Array;
   end record with Size => 32;

   --------------
   -- GPIO_ODR --
   --------------

   type GPIO_ODR_OD_Array is array (GPIO_Line_Identifier) of Boolean
     with Component_Size => 1, Size => 16;

   type GPIO_ODR_Register is record
      Reserved_16_31 : A0B.Types.Reserved_16;
      OD             : GPIO_ODR_OD_Array;
   end record with Size => 32;

   for GPIO_ODR_Register use record
      OD             at 0 range 0 .. 15;
      Reserved_16_31 at 0 range 16 .. 31;
   end record;

   ------------------
   -- GPIO_OSPEEDR --
   ------------------

   type GPIO_OSPEEDR_OSPEEDR_Array is
     array (GPIO_Line_Identifier) of GPIO_Output_Speed
       with Component_Size => 2, Size => 32;

   type GPIO_OSPEEDR_Register is record
      OSPEEDR : GPIO_OSPEEDR_OSPEEDR_Array;
   end record with Size => 32;

   -----------------
   -- GPIO_OTYPER --
   -----------------

   type GPIO_OTYPER_OTYPER_Array is
     array (GPIO_Line_Identifier) of GPIO_Output_Mode
       with Component_Size => 1, Size => 16;

   type GPIO_OTYPER_Register is record
      Reserved_16_31 : A0B.Types.Reserved_16;
      OTYPER         : GPIO_OTYPER_OTYPER_Array;
   end record with Size => 32;

   for GPIO_OTYPER_Register use record
      OTYPER         at 0 range 0 .. 15;
      Reserved_16_31 at 0 range 16 .. 31;
   end record;

   ----------------
   -- GPIO_PUPDR --
   ----------------

   type GPIO_PUPDR_PUPDR_Array is
     array (GPIO_Line_Identifier) of GPIO_Pull_Mode
       with Component_Size => 2, Size => 32;

   type GPIO_PUPDR_Register is record
      PUPDR : GPIO_PUPDR_PUPDR_Array;
   end record with Size => 32;

   type GPIO_Registers is record
      GPIO_MODER   : GPIO_MODER_Register   with Volatile;
      GPIO_OTYPER  : GPIO_OTYPER_Register  with Volatile;
      GPIO_OSPEEDR : GPIO_OSPEEDR_Register with Volatile;
      GPIO_PUPDR   : GPIO_PUPDR_Register   with Volatile;
      GPIO_IDR     : GPIO_IDR_Register     with Volatile;
      GPIO_ODR     : GPIO_ODR_Register     with Volatile;
      GPIO_BSRR    : GPIO_BSRR_Register    with Volatile;
      GPIO_LCKR    : GPIO_LCKR_Register    with Volatile;
      GPIO_AFR     : GPIO_AFR_Register     with Volatile;
   end record;

   for GPIO_Registers use record
      GPIO_MODER   at GPIO_MODER_Offset   range 0 .. 31;
      GPIO_OTYPER  at GPIO_OTYPER_Offset  range 0 .. 31;
      GPIO_OSPEEDR at GPIO_OSPEEDR_Offset range 0 .. 31;
      GPIO_PUPDR   at GPIO_PUPDR_Offset   range 0 .. 31;
      GPIO_IDR     at GPIO_IDR_Offset     range 0 .. 31;
      GPIO_ODR     at GPIO_ODR_Offset     range 0 .. 31;
      GPIO_BSRR    at GPIO_BSRR_Offset    range 0 .. 31;
      GPIO_LCKR    at GPIO_LCKR_Offset    range 0 .. 31;
      GPIO_AFR     at GPIO_AFR_Offset     range 0 .. 63;
   end record;

end A0B.Peripherals.GPIO;
