--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

pragma Ada_2022;

with A0B.Peripherals.I2C;
with A0B.STM32G4.Peripherals;
with A0B.Types.Arrays;
with A0B.Types.Big_Endian;

with MPM.HW.Pin_Control;
with MPM.HW.RCC;

package body MPM.HW.I2C is

   I2C2 : A0B.Peripherals.I2C.I2C_Registers
     with Import, Address => A0B.STM32G4.Peripherals.I2C2_Base;

   procedure Configure_I2C2;

   procedure Enable_I2C2;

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
   end Initialize;

   -------------------
   -- Read_Register --
   -------------------

   procedure Read_Register
     (Device  : A0B.Types.Unsigned_10;
      Pointer : A0B.Types.Unsigned_8;
      Value   : out A0B.Types.Unsigned_16)
   is
      use type A0B.Types.Unsigned_10;

      ADD10   : constant Boolean := (Device > 127);
      SADD    : constant A0B.Types.Unsigned_10 :=
        (if ADD10 then Device else Device * 2);
      Storage : A0B.Types.Arrays.Unsigned_8_Array (1 .. 2);
      Data    : A0B.Types.Big_Endian.Unsigned_16
        with Import, Address => Storage'Address;

   begin
      I2C2.I2C_CR2 :=
        (@ with delta
           ADD10   => ADD10,
           SADD    => SADD,
           RD_WRN  => False,
           --  0: Controller requests a write transfer
           HEAD10R => False,
           NBYTES  => 1,
           RELOAD  => False,
           AUTOEND => False);  --  Don't STOP after transmission
      --  PECBYTE        : Boolean;
      --  NACK           : Boolean;
      --  STOP           : Boolean;
      --  START          : Boolean;

      I2C2.I2C_CR2.START := True;  --  Generate a START condition

      while not I2C2.I2C_ISR.TXIS loop
         null;
      end loop;

      I2C2.I2C_TXDR := (TXDATA => Pointer, others => <>);
      --  Pointer address to transmit

      while not I2C2.I2C_ISR.TC loop
         null;
      end loop;

      I2C2.I2C_CR2 :=
        (@ with delta
      --       ADD10   => False,
      --       --  0: The controller operates in 7-bit addressing mode
      --       SADD    => 2#10001010#,
           RD_WRN  => True,
      --       HEAD10R => False,
           NBYTES  => 2,
           RELOAD  => False,
           AUTOEND => True,

           STOP    => True);
      --  --  PECBYTE        : Boolean;
      --  --  NACK           : Boolean;
      --  --  STOP           : Boolean;
      --  --  START          : Boolean;

      I2C2.I2C_CR2.START := True;  --  Generate a START condition

      while not I2C2.I2C_ISR.RXNE loop
         null;
      end loop;

      Storage (1) := I2C2.I2C_RXDR.RXDATA;

      while not I2C2.I2C_ISR.RXNE loop
         null;
      end loop;

      Storage (2) := I2C2.I2C_RXDR.RXDATA;

      --  while not I2C2.I2C_ISR.TC loop
      while not I2C2.I2C_ISR.STOPF loop
         null;
      end loop;

      Value := Data.Value;
   end Read_Register;

   --------------------
   -- Write_Register --
   --------------------

   procedure Write_Register
     (Device  : A0B.Types.Unsigned_10;
      Pointer : A0B.Types.Unsigned_8;
      Value   : A0B.Types.Unsigned_16)
   is
      use type A0B.Types.Unsigned_10;

      ADD10   : constant Boolean := (Device > 127);
      SADD    : constant A0B.Types.Unsigned_10 :=
        (if ADD10 then Device else Device * 2);
      Storage : A0B.Types.Arrays.Unsigned_8_Array (1 .. 2);
      Data    : A0B.Types.Big_Endian.Unsigned_16
        with Import, Address => Storage'Address;

   begin
      Data.Value := Value;

      I2C2.I2C_CR2 :=
        (@ with delta
           ADD10   => ADD10,
           SADD    => SADD,
           RD_WRN  => False,
           --  0: Controller requests a write transfer
           HEAD10R => False,
           NBYTES  => 3,
           RELOAD  => False,
           AUTOEND => True);
      --  PECBYTE        : Boolean;
      --  NACK           : Boolean;
      --  STOP           : Boolean;
      --  START          : Boolean;

      I2C2.I2C_CR2.START := True;  --  Generate a START condition

      while not I2C2.I2C_ISR.TXIS loop
         null;
      end loop;

      I2C2.I2C_TXDR := (TXDATA => Pointer, others => <>);
      --  Pointer address to transmit

      while not I2C2.I2C_ISR.TXIS loop
         null;
      end loop;

      I2C2.I2C_TXDR := (TXDATA => Storage (1), others => <>);
      --  First byte of data to transmit

      while not I2C2.I2C_ISR.TXIS loop
         null;
      end loop;

      I2C2.I2C_TXDR := (TXDATA => Storage (2), others => <>);
      --  Second byte of data to transmit

      while not I2C2.I2C_ISR.STOPF loop
         null;
      end loop;
   end Write_Register;

end MPM.HW.I2C;
