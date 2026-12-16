--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Types;

package MPM.HW.I2C
  with Preelaborate, No_Elaboration_Code_All
is

   procedure Initialize;

   procedure Read_Register
     (Device  : A0B.Types.Unsigned_10;
      Pointer : A0B.Types.Unsigned_8;
      Value   : out A0B.Types.Unsigned_16);

   procedure Write_Register
     (Device  : A0B.Types.Unsigned_10;
      Pointer : A0B.Types.Unsigned_8;
      Value   : A0B.Types.Unsigned_16);

end MPM.HW.I2C;
