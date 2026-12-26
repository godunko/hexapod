--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with MPM.HW.I2C;

package body MPM.HW.INA226 is

   INA_Address : constant := 16#40#;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      declare
         Value : A0B.Types.Unsigned_16 with Import, Address => Cnf'Address;

      begin
         MPM.HW.I2C.Read_Register
           (INA_Address, Configuration_Register_Pointer, Value);
      end;

      MPM.HW.I2C.Write_Register
        (INA_Address, Calibration_Register_Pointer, 2048);

      declare
         Value : A0B.Types.Unsigned_16 with Import, Address => Cal'Address;

      begin
         MPM.HW.I2C.Read_Register
           (INA_Address, Calibration_Register_Pointer, Value);
      end;

      MPM.HW.I2C.Write_Register
        (INA_Address, Mask_Enable_Register_Pointer, 16#0400#);

      declare
         Value : A0B.Types.Unsigned_16 with Import, Address => Msk'Address;

      begin
         MPM.HW.I2C.Read_Register
           (INA_Address, Mask_Enable_Register_Pointer, Value);
      end;
   end Initialize;

   ----------
   -- Read --
   ----------

   procedure Read is
   begin
      declare
         Value : A0B.Types.Unsigned_16 with Import, Address => Shu'Address;

      begin
         MPM.HW.I2C.Read_Register
           (INA_Address, Shunt_Voltage_Register_Pointer, Value);
      end;

      declare
         Value : A0B.Types.Unsigned_16 with Import, Address => Bus'Address;

      begin
         MPM.HW.I2C.Read_Register
           (INA_Address, Bus_Voltage_Register_Pointer, Value);
      end;

      declare
         Value : A0B.Types.Unsigned_16;

      begin
         MPM.HW.I2C.Read_Register
           (INA_Address, Mask_Enable_Register_Pointer, Value);
      end;
   end Read;

end MPM.HW.INA226;
