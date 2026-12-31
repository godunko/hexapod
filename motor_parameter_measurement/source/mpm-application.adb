--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Callbacks.Generic_Parameterless;

with uTUI.Application;
with uTUI.Cell_Buffers;
with uTUI.Widgets.Shells;

with MPM.Dashboards;
with MPM.HW.INA226;

package body MPM.Application is

   procedure On_INA226_Changed;

   package On_INA226_Changed_Callbacks is
     new A0B.Callbacks.Generic_Parameterless (On_INA226_Changed);

   Cell_Buffer   : aliased uTUI.Cell_Buffers.Static_Cell_Buffer
                     (256, 256, 256);
   Output_Buffer : aliased uTUI.Code_Unit_Array := (1 .. 256 => <>);
   Application   : uTUI.Application.Core_Application
                     (Cell_Buffer'Access, Output_Buffer'Access);
   Shell         : aliased uTUI.Widgets.Shells.Shell;
   Root          : aliased MPM.Dashboards.Dashboard;

   --------------
   -- Finalize --
   --------------

   procedure Finalize renames uTUI.Application.Finalize;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      uTUI.Application.Initialize;

      uTUI.Widgets.Shells.Set_Root (Shell, Root'Unchecked_Access);
      uTUI.Application.Set_Shell (Shell'Unchecked_Access);

      MPM.HW.INA226.Initialize (On_INA226_Changed_Callbacks.Create);
   end Initialize;

   -----------------------
   -- On_INA226_Changed --
   -----------------------

   procedure On_INA226_Changed is
   begin
      uTUI.Application.Notify (0);
   end On_INA226_Changed;

   ---------
   -- Run --
   ---------

   procedure Run is
   begin
      uTUI.Application.Run (Application);
   end Run;

end MPM.Application;
