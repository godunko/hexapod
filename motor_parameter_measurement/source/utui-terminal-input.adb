--
--  Copyright (C) 2026, Vadim Godunko <vgodunko@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

with MPM.HW.USART;

package body uTUI.Terminal.Input is

   --------------
   -- Finalize --
   --------------

   procedure Finalize is
   begin
      null;
   end Finalize;

   ---------
   -- Get --
   ---------

   function Get return Input_Token is
   begin
      return MPM.HW.USART.Get;
   end Get;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize (Input_Callback : A0B.Callbacks.Callback) is
   begin
      MPM.HW.USART.Set_Input_Callback (Input_Callback);
   end Initialize;

end uTUI.Terminal.Input;
