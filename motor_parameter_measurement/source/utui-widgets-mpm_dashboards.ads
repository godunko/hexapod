--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

package uTUI.Widgets.MPM_Dashboards is

   type Dashboard is limited new uTUI.Widgets.Widget with private;

private

   type Dashboard is limited new uTUI.Widgets.Widget with record
      Dirty : Boolean := True;
   end record;

   overriding procedure Query_Draw
     (Self   : in out Dashboard;
      Bounds : out uTUI.Rectangles.Rectangle);

   overriding procedure Draw
     (Self   : in out Dashboard;
      Canvas : in out uTUI.Canvases.Canvas'Class);

   overriding procedure On_Bounds_Changed (Self : in out Dashboard);

   overriding function On_Key_Target
     (Self      : in out Dashboard;
      Key       : uTUI.Events.Key_Kind;
      Modifiers : uTUI.Events.Modifier_Set) return Boolean;

   overriding function On_Code_Point_Target
     (Self       : in out Dashboard;
      Code_Point : uTUI.Code_Point) return Boolean;

end uTUI.Widgets.MPM_Dashboards;