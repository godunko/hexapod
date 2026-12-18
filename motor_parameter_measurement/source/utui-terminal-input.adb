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
      Code    : A0B.Types.Unsigned_8;
      Error   : Boolean;
      Timeout : Boolean;

   begin
      MPM.HW.USART.Get (Code => Code, Error => Error, Timeout => Timeout);

      return
        (Code     => uTUI.Code_Unit (Code),
         Has_Code => True,
         Error    => Error,
         Timeout  => Timeout,
         others   => <>);
   end Get;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      null;
   end Initialize;

end uTUI.Terminal.Input;