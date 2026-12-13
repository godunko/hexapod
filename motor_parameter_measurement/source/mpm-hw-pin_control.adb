--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Peripherals.GPIO;
with A0B.STM32G4.Peripherals;

with MPM.HW.RCC;

package body MPM.HW.Pin_Control is

   USART3_TX : constant A0B.Peripherals.GPIO.GPIO_Line_Identifier := 10;
   USART3_RX : constant A0B.Peripherals.GPIO.GPIO_Line_Identifier := 11;

   GPIOB : A0B.Peripherals.GPIO.GPIO_Registers
     with Import, Address => A0B.STM32G4.Peripherals.GPIOB_Base;

   ---------------------------
   -- Configure_USART3_Pins --
   ---------------------------

   procedure Configure_USART3_Pins is
   begin
      GPIOB.GPIO_PUPDR.PUPDR (USART3_TX)     := A0B.Peripherals.GPIO.No_Pull;
      GPIOB.GPIO_OTYPER.OTYPER (USART3_TX)   := A0B.Peripherals.GPIO.Push_Pull;
      GPIOB.GPIO_OSPEEDR.OSPEEDR (USART3_TX) := A0B.Peripherals.GPIO.Low;
      GPIOB.GPIO_AFR.AFR (USART3_TX)         := 7;
      GPIOB.GPIO_MODER.MODER (USART3_TX)     := A0B.Peripherals.GPIO.Alternate;

      GPIOB.GPIO_PUPDR.PUPDR (USART3_RX)     := A0B.Peripherals.GPIO.No_Pull;
      GPIOB.GPIO_AFR.AFR (USART3_RX)         := 7;
      GPIOB.GPIO_MODER.MODER (USART3_RX)     := A0B.Peripherals.GPIO.Alternate;
   end Configure_USART3_Pins;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      MPM.HW.RCC.Enable_GPIOB;
   end Initialize;

end MPM.HW.Pin_Control;
