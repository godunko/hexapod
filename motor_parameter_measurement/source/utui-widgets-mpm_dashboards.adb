--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with uTUI.Extents;
with uTUI.Formatters;
with uTUI.Points;
with uTUI.Styles;

with MPM.HW.INA226;
with MPM.HW.Pin_Control;

package body uTUI.Widgets.MPM_Dashboards is

   Draw_Area : constant uTUI.Rectangles.Rectangle :=
     uTUI.Rectangles.Construct
       (uTUI.Points.Point'(1, 2),
        uTUI.Extents.Extent'(9, 25));

   Enabled_Style : constant uTUI.Styles.Style :=
     (Foreground => uTUI.Styles.Bright_Yellow, others => <>);
   Fault_Style   : constant uTUI.Styles.Style :=
     (Foreground => uTUI.Styles.Bright_Red, others => <>);
   Good_Style    : constant uTUI.Styles.Style :=
     (Foreground => uTUI.Styles.Bright_Green, others => <>);

   Motor_Driver_Status_Label : constant uTUI.Points.Point :=
     uTUI.Points.Point'(5, 7);
   Motor_Driver_Status_Value : constant uTUI.Points.Point :=
     uTUI.Points.Point'(5, 19);
   Motor_Driver_State_Label  : constant uTUI.Points.Point :=
     uTUI.Points.Point'(6, 7);
   Motor_Driver_State_Value  : constant uTUI.Points.Point :=
     uTUI.Points.Point'(6, 19);
   Motor_Driver_Mode_Label   : constant uTUI.Points.Point :=
     uTUI.Points.Point'(7, 7);
   Motor_Driver_Mode_Value   : constant uTUI.Points.Point :=
     uTUI.Points.Point'(7, 19);

   Power_Voltage_Label      : constant uTUI.Points.Point :=
     uTUI.Points.Point'(8, 5);
   Power_Voltage_Value      : constant uTUI.Points.Point :=
     uTUI.Points.Point'(8, 18);
   Power_Voltage_Units      : constant uTUI.Points.Point :=
     uTUI.Points.Point'(8, 26);
   Power_Current_Label      : constant uTUI.Points.Point :=
     uTUI.Points.Point'(9, 5);
   Power_Current_Value      : constant uTUI.Points.Point :=
     uTUI.Points.Point'(9, 18);
   Power_Current_Units      : constant uTUI.Points.Point :=
     uTUI.Points.Point'(9, 26);

   procedure Format is
     new uTUI.Formatters.Format_Integer (Integer_32);

   ----------
   -- Draw --
   ----------

   overriding procedure Draw
     (Self   : in out Dashboard;
      Canvas : in out uTUI.Canvases.Canvas'Class)
   is
      Measurement : constant MPM.HW.INA226.Measurement :=
        MPM.HW.INA226.Latest_Measurement;
      Buffer      : uTUI.Code_Point_Array (1 .. 32);
      First       : Positive_32;
      Status      : uTUI.Formatters.Format_Status;

   begin
      Canvas.Fill
        ((Top    => 0,
          Right  => 0 + Self.Width,
          Bottom => 0 + Self.Height,
          Left   => 0),
         (Background => uTUI.Styles.Blue, others => <>));

      Canvas.Start_Text ((1, 2), (others => <>));
      Canvas.Put ("Motor Dashboard");
      Canvas.Start_Text ((2, 2), (others => <>));
      Canvas.Put ("---------------");

      Canvas.Start_Text ((4, 5), (others => <>));
      Canvas.Put ("Motor Driver");
      Canvas.Start_Text (Motor_Driver_Status_Label, (others => <>));
      Canvas.Put ("Status");
      Canvas.Start_Text (Motor_Driver_State_Label, (others => <>));
      Canvas.Put ("State");
      Canvas.Start_Text (Motor_Driver_Mode_Label, (others => <>));
      Canvas.Put ("Mode");

      if MPM.HW.Pin_Control.Is_DRV8874_Fault then
         Canvas.Start_Text (Motor_Driver_Status_Value, Fault_Style);
         Canvas.Put ("Fault");
      else
         Canvas.Start_Text (Motor_Driver_Status_Value, Good_Style);
         Canvas.Put ("Good");
      end if;

      Canvas.Start_Text (Motor_Driver_Mode_Value, (others => <>));

      case MPM.HW.Pin_Control.Get_DRV8874_Mode is
         when MPM.HW.Pin_Control.Sleep_Mode =>
            Canvas.Put ("Sleep");
         when MPM.HW.Pin_Control.Forward_Mode =>
            Canvas.Put ("Forward");
         when MPM.HW.Pin_Control.Reverse_Mode =>
            Canvas.Put ("Reverse");
         when MPM.HW.Pin_Control.Brake_Mode =>
            Canvas.Put ("Brake");
         when MPM.HW.Pin_Control.Coast_Mode =>
            Canvas.Put ("Coast");
      end case;

      Canvas.Start_Text (Power_Voltage_Label, (others => <>));
      Canvas.Put ("Power Voltage");
      Canvas.Start_Text (Power_Voltage_Units, (others => <>));
      Canvas.Put ("mV");
      --  Canvas.Put ("㎷");

      Canvas.Start_Text (Power_Current_Label, (others => <>));
      Canvas.Put ("Power Current");
      Canvas.Start_Text (Power_Current_Units, (others => <>));
      Canvas.Put ("mA");
      --  Canvas.Put ("㎃");

      if MPM.HW.Pin_Control.Is_DRV8874_Enabled then
         Canvas.Start_Text (Motor_Driver_State_Value, Enabled_Style);
         Canvas.Put ("Enabled");

      else
         Canvas.Start_Text (Motor_Driver_State_Value, (others => <>));
         Canvas.Put ("Disabled");
      end if;

      declare
         V : constant A0B.Types.Integer_32 :=
           A0B.Types.Integer_32 (Measurement.Bus_Voltage) * 1_250 / 1_000;

      begin
         Format
           (Value   => V,
            Profile => (Minimum_Digits => 1,
                        Sign           => uTUI.Formatters.Negative_Only,
                        Minus_Sign     => uTUI.MINUS_SIGN,
                        Plus_Sign      => uTUI.PLUS_SIGN,
                        Fill_Sign      => uTUI.SPACE,
                        Zero_Digit     => uTUI.DIGIT_ZERO,
                        Grouping       =>
                          (Primary_Group   => 3,
                           Secondary_Group => 3,
                           Separator       => uTUI.SPACE)),
            Output  => Buffer,
            First   => First,
            Status  => Status);

         Canvas.Start_Text
           ((Power_Voltage_Value.Row,
             Power_Voltage_Value.Column + 6
               - Column_Displacement (Buffer'Last - First)),
            (others => <>));

         for C of Buffer (First .. Buffer'Last) loop
            Canvas.Put (C);
         end loop;
      end;

      declare
         I : constant A0B.Types.Integer_32 :=
           A0B.Types.Integer_32 (Measurement.Shunt_Voltage) * 250 / 1_000;

      begin
         Format
           (Value   => I,
            Profile => (Minimum_Digits => 1,
                        Sign           => uTUI.Formatters.Negative_Only,
                        Minus_Sign     => uTUI.MINUS_SIGN,
                        Plus_Sign      => uTUI.PLUS_SIGN,
                        Fill_Sign      => uTUI.SPACE,
                        Zero_Digit     => uTUI.DIGIT_ZERO,
                        Grouping       =>
                          (Primary_Group   => 3,
                           Secondary_Group => 3,
                           Separator       => uTUI.SPACE)),
            Output  => Buffer,
            First   => First,
            Status  => Status);

         Canvas.Start_Text
           ((Power_Current_Value.Row,
             Power_Current_Value.Column + 6
               - Column_Displacement (Buffer'Last - First)),
            (others => <>));

         for C of Buffer (First .. Buffer'Last) loop
            Canvas.Put (C);
         end loop;
      end;
   end Draw;

   -----------------------
   -- On_Bounds_Changed --
   -----------------------

   overriding procedure On_Bounds_Changed (Self : in out Dashboard) is
   begin
      Self.Invalidate;
   end On_Bounds_Changed;

   --------------------------
   -- On_Code_Point_Target --
   --------------------------

   overriding function On_Code_Point_Target
     (Self       : in out Dashboard;
      Code_Point : uTUI.Code_Point) return Boolean is
   begin
      if Code_Point = uTUI.DIGIT_ZERO then
         MPM.HW.Pin_Control.Disable_DRV8874;

         Self.Invalidate (Draw_Area);

         return True;

      elsif Code_Point = uTUI.DIGIT_ONE then
         MPM.HW.Pin_Control.Set_DRV8874_Mode (MPM.HW.Pin_Control.Coast_Mode);

         Self.Invalidate (Draw_Area);

         return True;

      elsif Code_Point = uTUI.DIGIT_TWO then
         MPM.HW.Pin_Control.Set_DRV8874_Mode (MPM.HW.Pin_Control.Reverse_Mode);

         Self.Invalidate (Draw_Area);

         return True;

      elsif Code_Point = uTUI.DIGIT_THREE then
         MPM.HW.Pin_Control.Set_DRV8874_Mode (MPM.HW.Pin_Control.Forward_Mode);

         Self.Invalidate (Draw_Area);

         return True;

      elsif Code_Point = uTUI.DIGIT_FOUR then
         MPM.HW.Pin_Control.Set_DRV8874_Mode (MPM.HW.Pin_Control.Brake_Mode);

         Self.Invalidate (Draw_Area);

         return True;
      end if;

      return False;
   end On_Code_Point_Target;

   -------------------
   -- On_Key_Target --
   -------------------

   overriding function On_Key_Target
     (Self      : in out Dashboard;
      Key       : uTUI.Events.Key_Kind;
      Modifiers : uTUI.Events.Modifier_Set) return Boolean is
   begin
      Self.Invalidate (Draw_Area);

      return True;
   end On_Key_Target;

   ---------------
   -- On_Sensor --
   ---------------

   overriding procedure On_Sensor
     (Self   : in out Dashboard;
      Sensor : uTUI.Events.Sensor_Identifier) is
   begin
      Self.Invalidate (Draw_Area);
   end On_Sensor;

end uTUI.Widgets.MPM_Dashboards;
