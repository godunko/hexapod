--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Callbacks;

package MPM.HW.Pin_Control
  with Preelaborate
is

   procedure Initialize;

   procedure Configure_I2C2_Pins;

   procedure Configure_USART3_Pins;

   procedure Configure_INA226 (Callback : A0B.Callbacks.Callback);

   procedure Enable_DRV8874;

   procedure Disable_DRV8874;

   function Is_DRV8874_Enabled return Boolean;

end MPM.HW.Pin_Control;
