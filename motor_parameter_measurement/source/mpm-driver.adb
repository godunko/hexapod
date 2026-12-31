--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.ARMv7M.SysTick_Clock_Timer;

with MPM.Application;
with MPM.Console;
with MPM.HW.I2C;
with MPM.HW.Pin_Control;
with MPM.HW.RCC;
with MPM.HW.USART;

procedure MPM.Driver is
begin
   A0B.ARMv7M.SysTick_Clock_Timer.Initialize (True, 150_000_000);

   MPM.HW.RCC.Initialize;
   MPM.HW.Pin_Control.Initialize;
   MPM.HW.USART.Initialize;
   MPM.HW.I2C.Initialize;

   MPM.Console.Initialize;
   MPM.Application.Initialize;

   MPM.Application.Run;
   MPM.Application.Finalize;
end MPM.Driver;
