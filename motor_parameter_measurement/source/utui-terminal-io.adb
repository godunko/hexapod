--
--  Copyright (C) 2026, Vadim Godunko <vgodunko@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

with MPM.HW.USART;

package body uTUI.Terminal.IO is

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

   ------------
   -- Output --
   ------------

   procedure Output
     (Buffer      : aliased Code_Unit_Array;
      Last        : Natural_32;
      On_Finished : A0B.Callbacks.Callback) is
   begin
      MPM.HW.USART.Put (Buffer, Last, On_Finished);
   end Output;

end uTUI.Terminal.IO;