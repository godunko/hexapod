--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with Ada.Unchecked_Conversion;

with A0B.Callbacks.Generic_Parameterless;

with MPM.HW.I2C;
with MPM.HW.Pin_Control;

package body MPM.HW.INA226 is

   INA_Address : constant := 16#40#;

   type Acquisition_State is
     (Uninitialized,
      Reading_Configuration,
      Writing_Calibration,
      Reading_Calibration,
      Writing_Mask,
      Reading_Initial_Mask,
      Idle,
      Reading_Shunt,
      Reading_Bus,
      Reading_Mask,
      Clearing_Failed_Alert);

   State         : Acquisition_State := Uninitialized with Volatile;
   Alert_Pending : Boolean := False with Volatile;
   Retrying      : Boolean := False;
   Result        : aliased MPM.HW.I2C.Transfer_Result;
   Pending       : Measurement := (0, 0);
   Changed       : A0B.Callbacks.Callback;

   function To_Configuration is new Ada.Unchecked_Conversion
     (A0B.Types.Unsigned_16, Configuration_Register);

   function To_Signed is new Ada.Unchecked_Conversion
     (A0B.Types.Unsigned_16, A0B.Types.Integer_16);

   procedure On_Alert;

   procedure On_Transfer_Finished;

   procedure Start_Transfer;

   package Alert_Callbacks is
     new A0B.Callbacks.Generic_Parameterless (On_Alert);

   package Transfer_Callbacks is
     new A0B.Callbacks.Generic_Parameterless (On_Transfer_Finished);

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize (On_Changed : A0B.Callbacks.Callback) is
   begin
      Changed := On_Changed;
      State := Reading_Configuration;
      MPM.HW.Pin_Control.Configure_INA226 (Alert_Callbacks.Create);
      Start_Transfer;
   end Initialize;

   --------------
   -- On_Alert --
   --------------

   procedure On_Alert is
   begin
      --  EXTI and I2C2 have equal interrupt priority. An alert during
      --  configuration or acquisition is coalesced into one further read.

      if State = Idle then
         Alert_Pending := False;
         Retrying := False;
         State := Reading_Shunt;
         Start_Transfer;

      elsif State /= Uninitialized then
         Alert_Pending := True;
      end if;
   end On_Alert;

   --------------------------
   -- On_Transfer_Finished --
   --------------------------

   procedure On_Transfer_Finished is
      use type MPM.HW.I2C.Transfer_Status;

   begin
      if Result.Status /= MPM.HW.I2C.Success then
         --  Retry once per configuration/acquisition sequence. A failed
         --  sample never replaces the last complete measurement.

         if not Retrying then
            Retrying := True;
            Start_Transfer;

            return;
         end if;

         case State is
            when Reading_Shunt | Reading_Bus | Reading_Mask =>
               State := Clearing_Failed_Alert;
               Start_Transfer;
               --  Try to release ALERT even after a failed measurement.

            when Clearing_Failed_Alert =>
               State := Idle;

            when others =>
               State := Uninitialized;
         end case;

         return;
      end if;

      case State is
         when Reading_Configuration =>
            Cnf := To_Configuration (Result.Value);
            State := Writing_Calibration;

         when Writing_Calibration =>
            State := Reading_Calibration;

         when Reading_Calibration =>
            Cal := Result.Value;
            State := Writing_Mask;

         when Writing_Mask =>
            State := Reading_Initial_Mask;

         when Reading_Initial_Mask =>
            Msk := Result.Value;
            State := Idle;
            --  Reading Mask/Enable also releases an ALERT that was already
            --  active before EXTI was enabled.

         when Reading_Shunt =>
            Pending.Shunt_Voltage := To_Signed (Result.Value);
            State := Reading_Bus;

         when Reading_Bus =>
            Pending.Bus_Voltage := Result.Value;
            State := Reading_Mask;

         when Reading_Mask =>
            Msk := Result.Value;
            Latest_Measurement := Pending;
            State := Idle;
            A0B.Callbacks.Emit (Changed);

         when Clearing_Failed_Alert =>
            Msk := Result.Value;
            State := Idle;

         when Uninitialized | Idle =>
            return;
      end case;

      if State /= Idle then
         Start_Transfer;

      elsif Alert_Pending then
         On_Alert;
      end if;
   end On_Transfer_Finished;

   --------------------
   -- Start_Transfer --
   --------------------

   procedure Start_Transfer is
      Pointer : A0B.Types.Unsigned_8;

   begin
      case State is
         when Writing_Calibration =>
            MPM.HW.I2C.Write_Register
              (INA_Address,
               Calibration_Register_Pointer,
               2048,
               Result'Access,
               Transfer_Callbacks.Create);

            return;

         when Writing_Mask =>
            MPM.HW.I2C.Write_Register
              (INA_Address,
               Mask_Enable_Register_Pointer,
               16#0400#,
               Result'Access,
               Transfer_Callbacks.Create);

            return;

         when Reading_Configuration =>
            Pointer := Configuration_Register_Pointer;

         when Reading_Calibration =>
            Pointer := Calibration_Register_Pointer;

         when Reading_Initial_Mask | Reading_Mask | Clearing_Failed_Alert =>
            Pointer := Mask_Enable_Register_Pointer;

         when Reading_Shunt =>
            Pointer := Shunt_Voltage_Register_Pointer;

         when Reading_Bus =>
            Pointer := Bus_Voltage_Register_Pointer;

         when Uninitialized | Idle =>
            return;
      end case;

      MPM.HW.I2C.Read_Register
        (INA_Address, Pointer, Result'Access, Transfer_Callbacks.Create);
   end Start_Transfer;

end MPM.HW.INA226;
