--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with MPM.Console;
with MPM.HW.I2C;
with MPM.HW.INA226;
with MPM.HW.Pin_Control;
with MPM.HW.RCC;
with MPM.HW.USART;

with uTUI.Application;
with uTUI.Main_Windows;

procedure MPM.Driver is
   Root : aliased uTUI.Main_Windows.Main_Window;
begin
   MPM.HW.RCC.Initialize;
   MPM.HW.Pin_Control.Initialize;
   MPM.HW.USART.Initialize;
   MPM.HW.I2C.Initialize;

   MPM.Console.Initialize;

   uTUI.Application.Set_Root (Root'Unchecked_Access);
   uTUI.Application.Initialize;

   MPM.HW.INA226.Initialize;

   uTUI.Application.Run;
   uTUI.Application.Finalize;
end MPM.Driver;
