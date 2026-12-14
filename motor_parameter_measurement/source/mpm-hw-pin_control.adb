--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Peripherals.GPIO;
with A0B.STM32G4.Peripherals;

with MPM.HW.RCC;

package body MPM.HW.Pin_Control is

   I2C2_SCL  : constant A0B.Peripherals.GPIO.GPIO_Line_Identifier := 9;   --  A
   I2C2_SDA  : constant A0B.Peripherals.GPIO.GPIO_Line_Identifier := 8;   --  A
   USART3_TX : constant A0B.Peripherals.GPIO.GPIO_Line_Identifier := 10;  --  B
   USART3_RX : constant A0B.Peripherals.GPIO.GPIO_Line_Identifier := 11;  --  B

   GPIOA : A0B.Peripherals.GPIO.GPIO_Registers
     with Import, Address => A0B.STM32G4.Peripherals.GPIOA_Base;
   GPIOB : A0B.Peripherals.GPIO.GPIO_Registers
     with Import, Address => A0B.STM32G4.Peripherals.GPIOB_Base;

   -------------------------
   -- Configure_I2C2_Pins --
   -------------------------

   procedure Configure_I2C2_Pins is
   begin
      GPIOA.GPIO_OTYPER.OTYPER (I2C2_SCL)   := A0B.Peripherals.GPIO.Open_Drain;
      GPIOA.GPIO_OSPEEDR.OSPEEDR (I2C2_SCL) := A0B.Peripherals.GPIO.Low;
      GPIOA.GPIO_PUPDR.PUPDR (I2C2_SCL)     := A0B.Peripherals.GPIO.No_Pull;
      GPIOA.GPIO_AFR.AFR (I2C2_SCL)         := 4;
      GPIOA.GPIO_MODER.MODER (I2C2_SCL)     := A0B.Peripherals.GPIO.Alternate;

      GPIOA.GPIO_OTYPER.OTYPER (I2C2_SDA)   := A0B.Peripherals.GPIO.Open_Drain;
      GPIOA.GPIO_OSPEEDR.OSPEEDR (I2C2_SDA) := A0B.Peripherals.GPIO.Low;
      GPIOA.GPIO_PUPDR.PUPDR (I2C2_SDA)     := A0B.Peripherals.GPIO.No_Pull;
      GPIOA.GPIO_AFR.AFR (I2C2_SDA)         := 4;
      GPIOA.GPIO_MODER.MODER (I2C2_SDA)     := A0B.Peripherals.GPIO.Alternate;
   end Configure_I2C2_Pins;

   ---------------------------
   -- Configure_USART3_Pins --
   ---------------------------

   procedure Configure_USART3_Pins is
   begin
      GPIOB.GPIO_OTYPER.OTYPER (USART3_TX)   := A0B.Peripherals.GPIO.Push_Pull;
      GPIOB.GPIO_OSPEEDR.OSPEEDR (USART3_TX) := A0B.Peripherals.GPIO.Low;
      GPIOB.GPIO_PUPDR.PUPDR (USART3_TX)     := A0B.Peripherals.GPIO.No_Pull;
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
      MPM.HW.RCC.Enable_GPIOA;
      MPM.HW.RCC.Enable_GPIOB;
   end Initialize;

end MPM.HW.Pin_Control;
