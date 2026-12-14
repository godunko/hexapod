--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

pragma Ada_2022;

with A0B.Peripherals.I2C;
with A0B.STM32G4.Peripherals;

with MPM.HW.Pin_Control;
with MPM.HW.RCC;

package body MPM.HW.I2C is

   I2C2 : A0B.Peripherals.I2C.I2C_Registers
     with Import, Address => A0B.STM32G4.Peripherals.I2C2_Base;

   procedure Configure_I2C2;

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

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      MPM.HW.RCC.Set_I2C2_HSI16;
      MPM.HW.RCC.Enable_I2C2;

      Configure_I2C2;
      MPM.HW.Pin_Control.Configure_I2C2_Pins;
   end Initialize;

end MPM.HW.I2C;
