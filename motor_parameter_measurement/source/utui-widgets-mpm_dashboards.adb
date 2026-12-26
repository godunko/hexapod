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
        uTUI.Extents.Extent'(6, 25));

   Enabled_Style : constant uTUI.Styles.Style :=
     (Foreground => uTUI.Styles.Bright_Yellow, others => <>);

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

      Canvas.Start_Text ((5, 5), (others => <>));
      Canvas.Put ("Power Voltage");
      Canvas.Start_Text ((5, 26), (others => <>));
      Canvas.Put ("mV");
      --  Canvas.Put ("㎷");

      Canvas.Start_Text ((6, 5), (others => <>));
      Canvas.Put ("Power Current");
      Canvas.Start_Text ((6, 26), (others => <>));
      Canvas.Put ("mA");
      --  Canvas.Put ("㎃");

      if MPM.HW.Pin_Control.Is_DRV8874_Enabled then
         Canvas.Start_Text ((4, 19), Enabled_Style);
         Canvas.Put ("Enabled");

      else
         Canvas.Start_Text ((4, 19), (others => <>));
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
           ((5, Column_Coordinate (18 + 6 - (Buffer'Last - First))),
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
           ((6, Column_Coordinate (18 + 6 - (Buffer'Last - First))),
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
         MPM.HW.Pin_Control.Enable_DRV8874;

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
