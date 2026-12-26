--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Callbacks;
with A0B.Types;

package MPM.HW.INA226
  with Preelaborate
is

   Configuration_Register_Pointer  : constant := 16#00#;
   Shunt_Voltage_Register_Pointer   : constant := 16#01#;
   Bus_Voltage_Register_Pointer     : constant := 16#02#;
   Power_Register_Pointer           : constant := 16#03#;
   Current_Register_Pointer         : constant := 16#04#;
   Calibration_Register_Pointer     : constant := 16#05#;
   Mask_Enable_Register_Pointer     : constant := 16#06#;
   Alert_Limit_Register_Pointer     : constant := 16#07#;
   Manufacturer_ID_Register_Pointer : constant := 16#FE#;
   Die_ID_Register_Pointer          : constant := 16#FF#;

   type AVG_Field is
     (AVG_1, AVG_2, AVG_16, AVG_64, AVG_128, AVG_256, AVG_512, AVG_1024)
        with Size => 3;

   type CT_Field is
     (CT_140us,
      CT_204us,
      CT_332us,
      CT_588us,
      CT_1_1ms,
      CT_2_116ms,
      CT_4_156ms,
      CT_8_244ms) with Size => 3;

   type MODE_Field is
     (Power_Down_0,
      Shunt_Triggered,
      Bus_Triggered,
      Shunt_Bus_Triggered,
      Power_Down_1,
      Shunt_Continuous,
      Bus_Continuous,
      Shunt_Bus_Continuous) with Size => 3;

   type Configuration_Register is record
      RST            : Boolean;
      Reserved_14_12 : A0B.Types.Reserved_3;
      AVG            : AVG_Field;
      VBUSCT         : CT_Field;
      VSHCT          : CT_Field;
      MODE           : MODE_Field;
   end record with Size => 16;

   for Configuration_Register use record
      MODE           at 0 range 0 .. 2;
      VSHCT          at 0 range 3 .. 5;
      VBUSCT         at 0 range 6 .. 8;
      AVG            at 0 range 9 .. 11;
      Reserved_14_12 at 0 range 12 .. 14;
      RST            at 0 range 15 .. 15;
   end record;

   type Measurement is record
      Shunt_Voltage : A0B.Types.Integer_16;
      Bus_Voltage   : A0B.Types.Unsigned_16;
   end record with Size => 32;

   Latest_Measurement : Measurement := (0, 0)
     with Atomic, Alignment => 4;
   --  Published only after both voltage registers and Mask/Enable have
   --  been read successfully. Copy the whole object to obtain a snapshot.

   procedure Initialize (On_Changed : A0B.Callbacks.Callback);
   --  Start asynchronous configuration and connect ALERT to acquisition.
   --  On_Changed runs in interrupt context after publishing a measurement.

   Cnf : Configuration_Register;
   Cal : A0B.Types.Unsigned_16;
   Msk : A0B.Types.Unsigned_16;

end MPM.HW.INA226;
