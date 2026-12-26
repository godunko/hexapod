--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

with A0B.Callbacks.Generic_Parameterless;

with uTUI.Application;
with uTUI.Widgets.Shells;

with MPM.Dashboards;
with MPM.HW.INA226;

package body MPM.Application is

   procedure On_INA226_Changed;

   package On_INA226_Changed_Callbacks is
     new A0B.Callbacks.Generic_Parameterless (On_INA226_Changed);

   Shell : aliased uTUI.Widgets.Shells.Shell;
   Root  : aliased MPM.Dashboards.Dashboard;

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

   procedure Run renames uTUI.Application.Run;

end MPM.Application;
