--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

package MPM.HW.RCC
  with Preelaborate, No_Elaboration_Code_All
is

   procedure Initialize;

   procedure Enable_GPIOA;

   procedure Enable_GPIOB;

   procedure Set_I2C2_HSI16;

   procedure Enable_I2C2;

   procedure Set_USART3_HSI16;

   procedure Enable_USART3;

end MPM.HW.RCC;
