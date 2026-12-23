-----------------------------------------------------------------------
--  util-beans-objects-tests -- Unit tests for objects
--  Copyright (C) 2017, 2022 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Tests;

package Util.Beans.Objects.Tests is

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite);

   type Test is new Util.Tests.Test with null record;

   --  Test the creation, initialization and retrieval of objects holding arrays.
   procedure Test_Is_Array (T : in out Test);

   --  Test the Get_Count operation.
   procedure Test_Get_Count (T : in out Test);

   --  Test the Get_Value operation.
   procedure Test_Get_Value (T : in out Test);

   --  Test the Get_Value/Get_String/Get_Integer/Get_Boolean with a default value.
   procedure Test_Get_Value_Default (T : in out Test);

   --  Test the Ada 2022 for loop iteration over an object (Iterable aspect).
   procedure Test_For_Loop_Iterator (T : in out Test);

   --  Test the Is_Bean/Has_Value/Set_Value_Or_Raise operations.
   procedure Test_Bean_Access (T : in out Test);

   --  Test the Set_Value operation.
   procedure Test_Set_Value (T : in out Test);

   --  Test the "&" operator.
   procedure Test_And_Operator (T : in out Test);

   --  Test the Blob bean.
   procedure Test_Blob (T : in out Test);

end Util.Beans.Objects.Tests;
