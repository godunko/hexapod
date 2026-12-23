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

   procedure Initialize;
   --  Initialize the USART hardware

   procedure Set_Input_Callback (Callback : A0B.Callbacks.Callback);

   function Get return uTUI.Terminal.Input_Token;

   procedure Put (Code : A0B.Types.Unsigned_8);

end MPM.HW.USART;
