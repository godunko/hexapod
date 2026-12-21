--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Types;

package MPM.HW.USART
  with Preelaborate
is

   procedure Initialize;
   --  Initialize the USART hardware

   procedure Get
     (Code    : out A0B.Types.Unsigned_8;
      Error   : out Boolean;
      Timeout : out Boolean);

   procedure Put (Code : in A0B.Types.Unsigned_8);

end MPM.HW.USART;
