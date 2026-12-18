--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.ARMv7M.Instructions;

with MPM.Console;
with MPM.HW.I2C;
with MPM.HW.INA226;
with MPM.HW.Pin_Control;
with MPM.HW.RCC;
with MPM.HW.USART;

with uTUI.Application;

procedure MPM.Driver is
begin
   MPM.HW.RCC.Initialize;
   MPM.HW.Pin_Control.Initialize;
   MPM.HW.USART.Initialize;
   MPM.HW.I2C.Initialize;

   MPM.Console.Initialize;

   uTUI.Application.Initialize;

   MPM.HW.INA226.Initialize;

   uTUI.Application.Run;
   uTUI.Application.Finalize;
   --  loop
   --     A0B.ARMv7M.Instructions.Wait_For_Interrupt;
   --  end loop;
end MPM.Driver;
