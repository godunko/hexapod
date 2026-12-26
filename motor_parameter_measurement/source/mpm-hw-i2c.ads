--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Callbacks;
with A0B.Types;

package MPM.HW.I2C
  with Preelaborate
is

   procedure Initialize;

   type Transfer_Status is
     (In_Progress, Success, NACK, Bus_Error, Arbitration_Lost);

   type Transfer_Result is record
      Status : Transfer_Status := In_Progress;
      Value  : A0B.Types.Unsigned_16 := 0;
   end record;

   type Transfer_Result_Access is access all Transfer_Result;

   procedure Read_Register
     (Device      : A0B.Types.Unsigned_10;
      Pointer     : A0B.Types.Unsigned_8;
      Result      : not null Transfer_Result_Access;
      On_Finished : A0B.Callbacks.Callback);

   procedure Write_Register
     (Device      : A0B.Types.Unsigned_10;
      Pointer     : A0B.Types.Unsigned_8;
      Value       : A0B.Types.Unsigned_16;
      Result      : not null Transfer_Result_Access;
      On_Finished : A0B.Callbacks.Callback);

end MPM.HW.I2C;
