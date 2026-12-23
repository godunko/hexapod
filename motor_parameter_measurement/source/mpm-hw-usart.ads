--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Callbacks;
with A0B.Types;

with uTUI.Terminal;

package MPM.HW.USART
  with Preelaborate
is

   use type A0B.Types.Integer_32;

   procedure Initialize;
   --  Initialize the USART hardware

   procedure Set_Input_Callback (Callback : A0B.Callbacks.Callback);

   function Get return uTUI.Terminal.Input_Token;

   procedure Put
     (Buffer      : aliased uTUI.Code_Unit_Array;
      Last        : uTUI.Natural_32;
      On_Finished : A0B.Callbacks.Callback)
   with Pre =>
     Last <= Buffer'Last
     and Last - Buffer'First < 65_535;

end MPM.HW.USART;
