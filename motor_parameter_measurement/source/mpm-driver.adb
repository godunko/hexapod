--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.ARMv7M.Instructions;

with MPM.HW.Pin_Control;

procedure MPM.Driver is
begin
   MPM.HW.Pin_Control.Initialize;

   loop
      A0B.ARMv7M.Instructions.Wait_For_Interrupt;
   end loop;
end MPM.Driver;
