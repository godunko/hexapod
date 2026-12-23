--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with uTUI.Extents;
with uTUI.Points;
with uTUI.Styles;

package body uTUI.Widgets.MPM_Dashboards is

   ----------
   -- Draw --
   ----------

   overriding procedure Draw
     (Self   : in out Dashboard;
      Canvas : in out uTUI.Canvases.Canvas'Class) is
   begin
      Self.Durty := False;

      Canvas.Fill
        ((Top    => 0,
          Right  => 0 + Self.Width,
          Bottom => 0 + Self.Height,
          Left   => 0),
         (Background => uTUI.Styles.Blue, others => <>));

      Canvas.Start_Text ((1, 2), (others => <>));
      Canvas.Put (Wide_Wide_Character'Pos ('M'));
      Canvas.Put (Wide_Wide_Character'Pos ('o'));
      Canvas.Put (Wide_Wide_Character'Pos ('t'));
      Canvas.Put (Wide_Wide_Character'Pos ('o'));
      Canvas.Put (Wide_Wide_Character'Pos ('r'));
      Canvas.Put (Wide_Wide_Character'Pos (' '));
      Canvas.Put (Wide_Wide_Character'Pos ('D'));
      Canvas.Put (Wide_Wide_Character'Pos ('a'));
      Canvas.Put (Wide_Wide_Character'Pos ('s'));
      Canvas.Put (Wide_Wide_Character'Pos ('h'));
      Canvas.Put (Wide_Wide_Character'Pos ('b'));
      Canvas.Put (Wide_Wide_Character'Pos ('o'));
      Canvas.Put (Wide_Wide_Character'Pos ('a'));
      Canvas.Put (Wide_Wide_Character'Pos ('r'));
      Canvas.Put (Wide_Wide_Character'Pos ('d'));
   end Draw;

   -----------------------
   -- On_Bounds_Changed --
   -----------------------

   overriding procedure On_Bounds_Changed (Self : in out Dashboard) is
   begin
      Self.Durty := True;
   end On_Bounds_Changed;

   --------------
   -- On_Event --
   --------------

   overriding procedure On_Event
     (Self  : in out Dashboard;
      Event : uTUI.Events.Event)
   is
      use type uTUI.Events.Event_Kind;

   begin
      if Event.Kind = uTUI.Events.Char then
         Self.Durty := True;
      end if;
   end On_Event;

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
      if Self.Durty then
         Bounds :=
           uTUI.Rectangles.Construct
             (uTUI.Points.Point'(1, 2),
              uTUI.Extents.Extent'(1, 15));
         --  Bounds := uTUI.Rectangles.Construct (Origin, Extent);

      else
         Bounds := (others => <>);
      end if;
   end Query_Draw;

end uTUI.Widgets.MPM_Dashboards;
