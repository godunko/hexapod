--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with uTUI.Extents;
with uTUI.Points;
with uTUI.Strings;
with uTUI.Styles;

with MPM.HW.INA226;

package body uTUI.Widgets.MPM_Dashboards is

   ----------
   -- Draw --
   ----------

   overriding procedure Draw
     (Self   : in out Dashboard;
      Canvas : in out uTUI.Canvases.Canvas'Class) is
   begin
      Self.Dirty := False;

      MPM.HW.INA226.Read;

      Canvas.Fill
        ((Top    => 0,
          Right  => 0 + Self.Width,
          Bottom => 0 + Self.Height,
          Left   => 0),
         (Background => uTUI.Styles.Blue, others => <>));

      Canvas.Start_Text ((1, 2), (others => <>));
      Canvas.Put ("Motor Dashboard");

      Canvas.Start_Text ((2, 4), (others => <>));
      Canvas.Put ("Power Voltage");

      Canvas.Start_Text ((3, 4), (others => <>));
      Canvas.Put ("Power Current");

      declare
         V_Bus : A0B.Types.Integer_16
           with Import, Address => MPM.HW.INA226.Bus'Address;
         V : constant A0B.Types.Integer_32 :=
           A0B.Types.Integer_32 (V_Bus) * 1_250 / 1_000;
         S : constant Wide_Wide_String :=
           A0B.Types.Integer_32'Wide_Wide_Image (V);
            --  A0B.Types.Unsigned_16'Wide_Wide_Image (MPM.HW.INA226.Bus);
      begin
         Canvas.Start_Text ((2, 17), (others => <>));
         Canvas.Put (uTUI.Strings.As_String_Literal_View (S));
      end;

      declare
         I_Shu : A0B.Types.Integer_16
           with Import, Address => MPM.HW.INA226.Shu'Address;
         I : constant A0B.Types.Integer_32 :=
           A0B.Types.Integer_32 (I_Shu) * 250 / 1_000;
         S : constant Wide_Wide_String :=
           A0B.Types.Integer_32'Wide_Wide_Image (I);
            --  A0B.Types.Unsigned_16'Wide_Wide_Image (MPM.HW.INA226.Shu);
      begin
         Canvas.Start_Text ((3, 17), (others => <>));
         Canvas.Put (uTUI.Strings.As_String_Literal_View (S));
      end;
   end Draw;

   -----------------------
   -- On_Bounds_Changed --
   -----------------------

   overriding procedure On_Bounds_Changed (Self : in out Dashboard) is
   begin
      Self.Dirty := True;
   end On_Bounds_Changed;

   --------------------------
   -- On_Code_Point_Target --
   --------------------------

   overriding function On_Code_Point_Target
     (Self       : in out Dashboard;
      Code_Point : uTUI.Code_Point) return Boolean is (False);

   -------------------
   -- On_Key_Target --
   -------------------

   overriding function On_Key_Target
     (Self      : in out Dashboard;
      Key       : uTUI.Events.Key_Kind;
      Modifiers : uTUI.Events.Modifier_Set) return Boolean is
   begin
      Self.Dirty := True;

      return True;
   end On_Key_Target;

      ----------------
   -- Query_Draw --
   ----------------

   overriding procedure Query_Draw
     (Self   : in out Dashboard;
      Bounds : out uTUI.Rectangles.Rectangle)
   is
      Origin : constant uTUI.Points.Point   := (Row => 0, Column => 0);
      Extent : constant uTUI.Extents.Extent :=
        (Rows => Self.Height, Columns => Self.Width);

   begin
      if Self.Dirty then
         Bounds :=
           uTUI.Rectangles.Construct
             (uTUI.Points.Point'(1, 2),
              uTUI.Extents.Extent'(3, 20));
         --  Bounds := uTUI.Rectangles.Construct (Origin, Extent);

      else
         Bounds := (others => <>);
      end if;
   end Query_Draw;

end uTUI.Widgets.MPM_Dashboards;
