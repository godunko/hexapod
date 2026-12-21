--
--  Copyright (C) 2026, Vadim Godunko <vgodunko@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

with MPM.HW.USART;

package body uTUI.Terminal.Output is

   ------------
   -- Output --
   ------------

   procedure Output (B : Code_Unit) is
   begin
      MPM.HW.USART.Put (A0B.Types.Unsigned_8 (B));
   end Output;

   ------------
   -- Output --
   ------------

   procedure Output (B : Code_Unit_Array) is
   begin
      for C of B loop
         MPM.HW.USART.Put (A0B.Types.Unsigned_8 (C));
      end loop;
   end Output;

end uTUI.Terminal.Output;