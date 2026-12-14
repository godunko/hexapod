--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.STM32G4.Peripherals.RCC;

package body MPM.HW.RCC is

   ------------------
   -- Enable_GPIOA --
   ------------------

   procedure Enable_GPIOA is
      Aux : A0B.STM32G4.Peripherals.RCC.RCC_AHB2ENR_Register
        with Unreferenced;

   begin
      A0B.STM32G4.Peripherals.RCC.RCC_AHB2ENR.GPIOAEN := True;
      Aux := A0B.STM32G4.Peripherals.RCC.RCC_AHB2ENR;
   end Enable_GPIOA;

   ------------------
   -- Enable_GPIOB --
   ------------------

   procedure Enable_GPIOB is
      Aux : A0B.STM32G4.Peripherals.RCC.RCC_AHB2ENR_Register
        with Unreferenced;

   begin
      A0B.STM32G4.Peripherals.RCC.RCC_AHB2ENR.GPIOBEN := True;
      Aux := A0B.STM32G4.Peripherals.RCC.RCC_AHB2ENR;
   end Enable_GPIOB;

   -----------------
   -- Enable_I2C2 --
   -----------------

   procedure Enable_I2C2 is
      Aux : A0B.STM32G4.Peripherals.RCC.RCC_APB1ENR1_Register
        with Unreferenced;

   begin
      A0B.STM32G4.Peripherals.RCC.RCC_APB1ENR1.I2C2EN := True;
      Aux := A0B.STM32G4.Peripherals.RCC.RCC_APB1ENR1;
   end Enable_I2C2;

   -------------------
   -- Enable_USART3 --
   -------------------

   procedure Enable_USART3 is
      Aux : A0B.STM32G4.Peripherals.RCC.RCC_APB1ENR1_Register
        with Unreferenced;

   begin
      A0B.STM32G4.Peripherals.RCC.RCC_APB1ENR1.USART3EN := True;
      Aux := A0B.STM32G4.Peripherals.RCC.RCC_APB1ENR1;
   end Enable_USART3;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      null;
   end Initialize;

   --------------------
   -- Set_I2C2_HSI16 --
   --------------------

   procedure Set_I2C2_HSI16 is
   begin
      A0B.STM32G4.Peripherals.RCC.RCC_CCIPR.I2C2SEL :=
        A0B.STM32G4.Peripherals.RCC.HSI16;
   end Set_I2C2_HSI16;

   ----------------------
   -- Set_USART3_HSI16 --
   ----------------------

   procedure Set_USART3_HSI16 is
   begin
      A0B.STM32G4.Peripherals.RCC.RCC_CCIPR.USART3SEL :=
        A0B.STM32G4.Peripherals.RCC.HSI16;
   end Set_USART3_HSI16;

end MPM.HW.RCC;
