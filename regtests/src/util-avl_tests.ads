-----------------------------------------------------------------------
--  util-avl-tests -- Unit tests for the Util.AVL generic package
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;

package Util.AVL_Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test the Insert/Find/Contains/Length operations.
   procedure Test_Insert_Find (T : in out Test);

   --  Test the First/Last/Next/Previous iteration in key order.
   procedure Test_Iteration (T : in out Test);

   --  Test the Remove operation.
   procedure Test_Remove (T : in out Test);

   --  Test the Touch/Expire expiration queue.
   procedure Test_Expire (T : in out Test);

   --  Test the Clear operation.
   procedure Test_Clear (T : in out Test);

end Util.AVL_Tests;
