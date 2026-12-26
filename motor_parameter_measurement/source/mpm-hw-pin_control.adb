--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.ARMv7M.NVIC_Utilities;
with A0B.Peripherals.GPIO;
with A0B.STM32G4.Interrupts;
with A0B.STM32G4.Peripherals.RCC;
with A0B.STM32G431.SVD.EXTI;
with A0B.STM32G431.SVD.SYSCFG;
with A0B.STM32G4.Peripherals;

with MPM.HW.RCC;

package body MPM.HW.Pin_Control is

   subtype GPIO_Line_Identifier is A0B.Peripherals.GPIO.GPIO_Line_Identifier;

   I2C2_SCL       : constant GPIO_Line_Identifier := 9;   --  A
   I2C2_SDA       : constant GPIO_Line_Identifier := 8;   --  A
   INA226_ALERT   : constant GPIO_Line_Identifier := 10;  --  A
   USART3_TX      : constant GPIO_Line_Identifier := 10;  --  B
   USART3_RX      : constant GPIO_Line_Identifier := 11;  --  B
   DRV8874_nSLEEP : constant GPIO_Line_Identifier := 12;  --  B
   DRV8874_IN1    : constant GPIO_Line_Identifier := 13;  --  B
   DRV8874_IN2    : constant GPIO_Line_Identifier := 14;  --  B
   DRV8874_nFAULT : constant GPIO_Line_Identifier := 15;  --  B

   GPIOA : A0B.Peripherals.GPIO.GPIO_Registers
     with Import, Address => A0B.STM32G4.Peripherals.GPIOA_Base;
   GPIOB : A0B.Peripherals.GPIO.GPIO_Registers
     with Import, Address => A0B.STM32G4.Peripherals.GPIOB_Base;

   INA226_Callback : A0B.Callbacks.Callback;

   procedure EXTI15_10_Handler
     with Export, Convention => C, External_Name => "EXTI15_10_Handler";

   procedure Configure_DRV8874_Pins;

   ----------------------------
   -- Configure_DRV8874_Pins --
   ----------------------------

   procedure Configure_DRV8874_Pins is
   begin
      GPIOB.GPIO_OTYPER.OTYPER (DRV8874_nSLEEP)   :=
        A0B.Peripherals.GPIO.Push_Pull;
      GPIOB.GPIO_OSPEEDR.OSPEEDR (DRV8874_nSLEEP) :=
        A0B.Peripherals.GPIO.Low;
      GPIOB.GPIO_PUPDR.PUPDR (DRV8874_nSLEEP)     :=
        A0B.Peripherals.GPIO.No_Pull;
      GPIOB.GPIO_MODER.MODER (DRV8874_nSLEEP)     :=
        A0B.Peripherals.GPIO.Output;

      GPIOB.GPIO_OTYPER.OTYPER (DRV8874_IN1)   :=
        A0B.Peripherals.GPIO.Push_Pull;
      GPIOB.GPIO_OSPEEDR.OSPEEDR (DRV8874_IN1) :=
        A0B.Peripherals.GPIO.Low;
      GPIOB.GPIO_PUPDR.PUPDR (DRV8874_IN1)     :=
        A0B.Peripherals.GPIO.No_Pull;
      GPIOB.GPIO_MODER.MODER (DRV8874_IN1)     :=
        A0B.Peripherals.GPIO.Output;
      GPIOB.GPIO_OTYPER.OTYPER (DRV8874_IN2)   :=
        A0B.Peripherals.GPIO.Push_Pull;
      GPIOB.GPIO_OSPEEDR.OSPEEDR (DRV8874_IN2) :=
        A0B.Peripherals.GPIO.Low;
      GPIOB.GPIO_PUPDR.PUPDR (DRV8874_IN2)     :=
        A0B.Peripherals.GPIO.No_Pull;
      GPIOB.GPIO_MODER.MODER (DRV8874_IN2)     :=
        A0B.Peripherals.GPIO.Output;

      GPIOB.GPIO_PUPDR.PUPDR (DRV8874_nFAULT) :=
        A0B.Peripherals.GPIO.No_Pull;
      GPIOB.GPIO_MODER.MODER (DRV8874_nFAULT) :=
        A0B.Peripherals.GPIO.Input;
   end Configure_DRV8874_Pins;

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

   ----------------------
   -- Configure_INA226 --
   ----------------------

   procedure Configure_INA226 (Callback : A0B.Callbacks.Callback) is
   begin
      INA226_Callback := Callback;

      A0B.STM32G4.Peripherals.RCC.RCC_APB2ENR.SYSCFGEN := True;

      declare
         Readback : constant
           A0B.STM32G4.Peripherals.RCC.RCC_APB2ENR_Register :=
           A0B.STM32G4.Peripherals.RCC.RCC_APB2ENR with Unreferenced;
      begin
         null;
      end;

      GPIOA.GPIO_PUPDR.PUPDR (INA226_ALERT) := A0B.Peripherals.GPIO.No_Pull;
      GPIOA.GPIO_MODER.MODER (INA226_ALERT) := A0B.Peripherals.GPIO.Input;
      A0B.STM32G431.SVD.SYSCFG.SYSCFG_Periph.EXTICR3.EXTI.Arr (10) := 0;
      A0B.STM32G431.SVD.EXTI.EXTI_Periph.RTSR1.RT.Arr (10) := False;
      A0B.STM32G431.SVD.EXTI.EXTI_Periph.FTSR1.FT.Arr (10) := True;
      A0B.STM32G431.SVD.EXTI.EXTI_Periph.PR1 :=
        (PIF => (As_Array => False, Val => 16#400#), others => <>);
      A0B.ARMv7M.NVIC_Utilities.Clear_Pending
        (A0B.STM32G4.Interrupts.EXTI15_10);
      A0B.STM32G431.SVD.EXTI.EXTI_Periph.IMR1.Arr (10) := True;
      A0B.ARMv7M.NVIC_Utilities.Enable_Interrupt
        (A0B.STM32G4.Interrupts.EXTI15_10);
   end Configure_INA226;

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

   -----------------------
   -- Disable_DRV8874 --
   -----------------------

   procedure Disable_DRV8874 is
   begin
      GPIOB.GPIO_BSRR :=
        (BR => (DRV8874_nSLEEP => True, others => <>), others => <>);
   end Disable_DRV8874;

   ----------------------
   -- Enable_DRV8874 --
   ----------------------

   procedure Enable_DRV8874 is
   begin
      GPIOB.GPIO_BSRR :=
        (BS => (DRV8874_nSLEEP => True, others => <>), others => <>);
   end Enable_DRV8874;

   -----------------------
   -- EXTI15_10_Handler --
   -----------------------

   procedure EXTI15_10_Handler is
   begin
      if A0B.STM32G431.SVD.EXTI.EXTI_Periph.PR1.PIF.Arr (10) then
         A0B.STM32G431.SVD.EXTI.EXTI_Periph.PR1 :=
           (PIF => (As_Array => False, Val => 16#400#), others => <>);
         A0B.Callbacks.Emit (INA226_Callback);
      end if;
   end EXTI15_10_Handler;

   ----------------------
   -- Get_DRV8874_Mode --
   ----------------------

   function Get_DRV8874_Mode return DRV8874_Mode_State is
   begin
      if not Is_DRV8874_Enabled then
         return Sleep_Mode;

      elsif GPIOB.GPIO_IDR.ID (DRV8874_IN1) then
         return
           (if GPIOB.GPIO_IDR.ID (DRV8874_IN2)
            then Brake_Mode
            else Forward_Mode);

      else
         return
           (if GPIOB.GPIO_IDR.ID (DRV8874_IN2)
            then Reverse_Mode
            else Coast_Mode);
      end if;
   end Get_DRV8874_Mode;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      MPM.HW.RCC.Enable_GPIOA;
      MPM.HW.RCC.Enable_GPIOB;

      Configure_DRV8874_Pins;
   end Initialize;

   ----------------------
   -- Is_DRV8874_Fault --
   ----------------------

   function Is_DRV8874_Fault return Boolean is
   begin
      return not GPIOB.GPIO_IDR.ID (DRV8874_nFAULT);
   end Is_DRV8874_Fault;

   ------------------------
   -- Is_DRV8874_Enabled --
   ------------------------

   function Is_DRV8874_Enabled return Boolean is
   begin
      return GPIOB.GPIO_IDR.ID (DRV8874_nSLEEP);
   end Is_DRV8874_Enabled;

   ----------------------
   -- Set_DRV8874_Mode --
   ----------------------

   procedure Set_DRV8874_Mode (Mode : DRV8874_Mode_State) is
   begin
      case Mode is
         when Sleep_Mode =>
            GPIOB.GPIO_BSRR :=
              (BR     => (DRV8874_nSLEEP => True, others => <>),
               others => <>);

         when Coast_Mode =>
            GPIOB.GPIO_BSRR :=
              (BS => (DRV8874_nSLEEP => True, others => <>),
               BR => (DRV8874_IN1 | DRV8874_IN2 => True, others => <>));
            --  Enable_DRV8874;
            --  GPIOB.GPIO_ODR.ODR (DRV8874_IN1) := False;
            --  GPIOB.GPIO_ODR.ODR (DRV8874_IN2) := False;

         when Forward_Mode =>
            GPIOB.GPIO_BSRR :=
              (BS => (DRV8874_nSLEEP | DRV8874_IN2 => True, others => <>),
               BR => (DRV8874_IN1 => True, others => <>));
            --  Enable_DRV8874;
            --  GPIOB.GPIO_ODR.ODR (DRV8874_IN1) := True;
            --  GPIOB.GPIO_ODR.ODR (DRV8874_IN2) := False;

         when Reverse_Mode =>
            GPIOB.GPIO_BSRR :=
              (BS => (DRV8874_nSLEEP | DRV8874_IN1 => True, others => <>),
               BR => (DRV8874_IN2 => True, others => <>));
            --  Enable_DRV8874;
            --  GPIOB.GPIO_ODR.ODR (DRV8874_IN1) := False;
            --  GPIOB.GPIO_ODR.ODR (DRV8874_IN2) := True;

         when Brake_Mode =>
            GPIOB.GPIO_BSRR :=
              (BS =>
                (DRV8874_nSLEEP | DRV8874_IN1 | DRV8874_IN2 => True,
                 others => <>),
               BR => (others => <>));
            --  Enable_DRV8874;
            --  GPIOB.GPIO_ODR.ODR (DRV8874_IN1) := True;
            --  GPIOB.GPIO_ODR.ODR (DRV8874_IN2) := True;
      end case;
   end Set_DRV8874_Mode;

end MPM.HW.Pin_Control;
