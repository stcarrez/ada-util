-----------------------------------------------------------------------
--  util-beans-objects-paths-tests -- Unit tests for dot-path navigation
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;

package Util.Beans.Objects.Paths.Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test the dot-path navigation on object trees.
   procedure Test_Paths (T : in out Test);

end Util.Beans.Objects.Paths.Tests;
