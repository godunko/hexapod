--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

pragma Ada_2022;

with A0B.ARMv7M.NVIC_Utilities;
with A0B.Peripherals.I2C;
with A0B.STM32G4.Interrupts;
with A0B.STM32G4.Peripherals;

with MPM.HW.Pin_Control;
with MPM.HW.RCC;

package body MPM.HW.I2C is

   I2C2 : A0B.Peripherals.I2C.I2C_Registers
     with Import, Address => A0B.STM32G4.Peripherals.I2C2_Base;

   type Transfer_State is
     (Idle, Sending_Pointer, Receiving_Value, Sending_Value, Stopping);

   State             : Transfer_State := Idle with Volatile;
   Result            : Transfer_Result_Access;
   Finished_Callback : aliased A0B.Callbacks.Callback;
   Transmit_Buffer   : array (Natural range 0 .. 2) of A0B.Types.Unsigned_8;
   Transmitted       : Natural range 0 .. 3 := 0;
   Received          : Natural range 0 .. 2 := 0;
   Received_Value    : A0B.Types.Unsigned_16 := 0;

   procedure I2C2_EV_Handler
     with Export, Convention => C, External_Name => "I2C2_EV_Handler";

   procedure I2C2_ER_Handler
     with Export, Convention => C, External_Name => "I2C2_ER_Handler";

   procedure On_Interrupt;

   procedure Complete (Status : Transfer_Status);

   procedure Start (Device : A0B.Types.Unsigned_10);

   procedure Configure_I2C2;

   procedure Enable_I2C2;

   --------------
   -- Complete --
   --------------

   procedure Complete (Status : Transfer_Status) is
   begin
      I2C2.I2C_CR1 :=
        (@ with delta
           TXIE   => False,
           RXIE   => False,
           TCIE   => False,
           STOPIE => False,
           NACKIE => False,
           ERRIE  => False);

      I2C2.I2C_ICR := (STOPCF => True, NACKCF => True, others => <>);
      Result.Status := Status;

      if Status = Success and State = Receiving_Value then
         Result.Value := Received_Value;
      end if;

      State := Idle;
      A0B.Callbacks.Emit_Once (Finished_Callback);
   end Complete;

   --------------------
   -- Configure_I2C2 --
   --------------------

   procedure Configure_I2C2 is
   begin
      I2C2.I2C_CR1 :=
        (@ with delta
           PECEN     => False,    --  0: PEC calculation disabled
           ALERTEN   => False,
           --  0: The SMBALERT# signal on SMBA pin is not supported in host
           --  mode (SMBHEN = 1). In device mode (SMBHEN = 0), the SMBA pin
           --  is released and the alert response address header is disabled
           --  (0001100x followed by NACK).
           SMBDEN    => False,
           --  0: Device default address disabled. Address 0b1100001x is
           --  NACKed.
           SMBHEN    => False,
           --  0: Host address disabled. Address 0b0001000x is NACKed.
           GCEN      => False,
           --  0: General call disabled. Address 0b00000000 is NACKed.
           WUPEN     => False,    --  0: Wake-up from Stop mode disabled.
           NOSTRETCH => False,    --  0: Clock stretching enabled
           SBC       => False,    --  0: Target byte control disabled
           RXDMAEN   => False,    --  0: DMA mode disabled for reception
           TXDMAEN   => False,    --  0: DMA mode disabled for transmission
           ANFOFF    => False,    --  0: Analog noise filter enabled
           DNF       => 2#0000#,  --  0000: Digital filter disabled
           ERRIE     => False,    --  0: Error detection interrupts disabled
           TCIE      => False,    --  0: Transfer complete interrupt disabled
           STOPIE    => False,
           --  0: STOP detection (STOPF) interrupt disabled
           NACKIE    => False,
           --  0: Not acknowledge (NACKF) received interrupts disabled
           ADDRIE    => False,
           --  0: Address match (ADDR) interrupts disabled
           RXIE      => False,    --  0: Receive (RXNE) interrupt disabled
           TXIE      => False,    --  0: Transmit (TXIS) interrupt disabled
           PE        => False);   --  0: Peripheral disabled

      --  I2C2.I2C_CR2 :=  --  Transfer control
      --  I2C2.I2C_OAR1 :=  --  Irrelevant
      --  I2C2.I2C_OAR2 :=  --  Irrelevant

      I2C2.I2C_TIMINGR :=
        (@ with delta
           PRESC     => 1,
           SCLDEL    => 3,
           SDADEL    => 2,
           SCLH      => 3,
           SCLL      => 9);

      I2C2.I2C_TIMEOUTR :=
        (@ with delta
           TEXTEN   => False,
           --  0: Extended clock timeout detection is disabled
           TIMOUTEN => False,  --  0: SCL timeout detection is disabled
           TIDLE    => False);
           --  0: TIMEOUTA is used to detect SCL low timeout
         --    TIMEOUTB =>  --  Irrelevant
         --    TIMEOUTA =>  --  Irrelevant
   end Configure_I2C2;

   -----------------
   -- Enable_I2C2 --
   -----------------

   procedure Enable_I2C2 is
   begin
      I2C2.I2C_CR1.PE := True;  --  Enable the I2C2 peripheral
   end Enable_I2C2;

   ---------------------
   -- I2C2_ER_Handler --
   ---------------------

   procedure I2C2_ER_Handler is
   begin
      On_Interrupt;
   end I2C2_ER_Handler;

   ---------------------
   -- I2C2_EV_Handler --
   ---------------------

   procedure I2C2_EV_Handler is
   begin
      On_Interrupt;
   end I2C2_EV_Handler;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      MPM.HW.RCC.Set_I2C2_HSI16;
      MPM.HW.RCC.Enable_I2C2;

      Configure_I2C2;
      MPM.HW.Pin_Control.Configure_I2C2_Pins;

      Enable_I2C2;

      A0B.ARMv7M.NVIC_Utilities.Clear_Pending (A0B.STM32G4.Interrupts.I2C2_EV);
      A0B.ARMv7M.NVIC_Utilities.Clear_Pending (A0B.STM32G4.Interrupts.I2C2_ER);
      A0B.ARMv7M.NVIC_Utilities.Enable_Interrupt
        (A0B.STM32G4.Interrupts.I2C2_EV);
      A0B.ARMv7M.NVIC_Utilities.Enable_Interrupt
        (A0B.STM32G4.Interrupts.I2C2_ER);
   end Initialize;

   ------------------
   -- On_Interrupt --
   ------------------

   procedure On_Interrupt is
      use type A0B.Types.Unsigned_16;

      Status : constant A0B.Peripherals.I2C.I2C_ISR_Register := I2C2.I2C_ISR;
      Byte   : A0B.Types.Unsigned_8;

   begin
      if State = Idle then
         return;
      end if;

      if Status.BERR or Status.ARLO or Status.OVR or Status.TIMEOUT then
         --  Reset the peripheral to release the bus and discard partial
         --  data. The intervening APB accesses keep PE low for the reset.

         I2C2.I2C_CR1.PE := False;
         I2C2.I2C_ICR :=
           (BERRCF   => True,
            ARLOCF   => True,
            OVRCF    => True,
            TIMOUTCF => True,
            others   => <>);
         I2C2.I2C_CR2 :=
           (@ with delta START => False, STOP => False, NBYTES => 0);
         I2C2.I2C_CR1.PE := True;

         Complete (if Status.ARLO then Arbitration_Lost else Bus_Error);

         return;
      end if;

      if Status.NACKF then
         --  Hardware generates STOP on NACK, including the pointer phase.
         --  Wait for STOPF before handing the bus to the next transaction.

         I2C2.I2C_ICR := (NACKCF => True, others => <>);
         Result.Status := NACK;
         State := Stopping;
         I2C2.I2C_CR1 :=
           (@ with delta TXIE => False, RXIE => False, TCIE => False);
      end if;

      --  Drain RXDR before handling STOPF: both flags can be set together
      --  for the final byte.

      if Status.RXNE then
         Byte := I2C2.I2C_RXDR.RXDATA;

         if State = Receiving_Value and Received < 2 then
            Received_Value :=
              Received_Value * 256 + A0B.Types.Unsigned_16 (Byte);
            Received := @ + 1;
         end if;
      end if;

      if Status.STOPF then
         if State = Stopping then
            Complete (Result.Status);

         elsif (State = Receiving_Value and Received = 2)
           or (State = Sending_Value and Transmitted = 3)
         then
            Complete (Success);

         else
            Complete (Bus_Error);
         end if;

         return;
      end if;

      if Status.TXIS then
         if (State = Sending_Pointer and Transmitted = 0)
           or (State = Sending_Value and Transmitted < 3)
         then
            I2C2.I2C_TXDR :=
              (TXDATA => Transmit_Buffer (Transmitted), others => <>);
            Transmitted := @ + 1;
         end if;
      end if;

      if Status.TC and State = Sending_Pointer then
         State := Receiving_Value;
         I2C2.I2C_CR1 :=
           (@ with delta TXIE => False, RXIE => True, TCIE => False);
         I2C2.I2C_CR2 :=
           (@ with delta
              RD_WRN  => True,
              NBYTES  => 2,
              AUTOEND => True,
              STOP    => False,
              START   => True);
         --  Repeated START, followed by two bytes and an automatic STOP.
      end if;
   end On_Interrupt;

   -------------------
   -- Read_Register --
   -------------------

   procedure Read_Register
     (Device      : A0B.Types.Unsigned_10;
      Pointer     : A0B.Types.Unsigned_8;
      Result      : not null Transfer_Result_Access;
      On_Finished : A0B.Callbacks.Callback) is
   begin
      I2C.Result := Result;
      Result.all := (Status => In_Progress, Value => 0);
      Finished_Callback := On_Finished;
      Transmit_Buffer (0) := Pointer;
      State := Sending_Pointer;
      Start (Device);
   end Read_Register;

   -----------
   -- Start --
   -----------

   procedure Start (Device : A0B.Types.Unsigned_10) is
      use type A0B.Types.Unsigned_10;

      ADD10 : constant Boolean := Device > 127;
      SADD  : constant A0B.Types.Unsigned_10 :=
        (if ADD10 then Device else Device * 2);

   begin
      Transmitted := 0;
      Received := 0;
      Received_Value := 0;

      I2C2.I2C_ICR :=
        (STOPCF   => True,
         NACKCF   => True,
         BERRCF   => True,
         ARLOCF   => True,
         OVRCF    => True,
         TIMOUTCF => True,
         others   => <>);
      I2C2.I2C_ISR.TXE := True;  --  Flush any unsent byte.
      I2C2.I2C_CR1 :=
        (@ with delta
           ERRIE  => True,
           TCIE   => State = Sending_Pointer,
           STOPIE => True,
           NACKIE => True,
           RXIE   => False,
           TXIE   => True);
      I2C2.I2C_CR2 :=
        (@ with delta
           ADD10   => ADD10,
           SADD    => SADD,
           RD_WRN  => False,
           HEAD10R => False,
           NBYTES  => (if State = Sending_Pointer then 1 else 3),
           RELOAD  => False,
           AUTOEND => State = Sending_Value,
           STOP    => False,
           START   => True);
   end Start;

   --------------------
   -- Write_Register --
   --------------------

   procedure Write_Register
     (Device      : A0B.Types.Unsigned_10;
      Pointer     : A0B.Types.Unsigned_8;
      Value       : A0B.Types.Unsigned_16;
      Result      : not null Transfer_Result_Access;
      On_Finished : A0B.Callbacks.Callback)
   is
      use type A0B.Types.Unsigned_16;

   begin
      I2C.Result := Result;
      Result.all := (Status => In_Progress, Value => 0);
      Finished_Callback := On_Finished;
      Transmit_Buffer :=
        [Pointer,
         A0B.Types.Unsigned_8 (Value / 256),
         A0B.Types.Unsigned_8 (Value mod 256)];
      State := Sending_Value;
      Start (Device);
   end Write_Register;

end MPM.HW.I2C;
