-----------------------------------------------------------------------
--  util-beans-objects-tests -- Unit tests for objects
--  Copyright (C) 2017, 2021, 2022 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Test_Caller;
with Util.Beans.Objects.Maps;
with Util.Beans.Objects.Iterators;
with Util.Beans.Objects.Iterators.Interfaces;
package body Util.Beans.Objects.Tests is

   package Caller is new Util.Test_Caller (Test, "Beans.Objects");

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Beans.Objects.Is_Array",
                       Test_Is_Array'Access);
      Caller.Add_Test (Suite, "Test Util.Beans.Objects.Get_Count",
                       Test_Get_Count'Access);
      Caller.Add_Test (Suite, "Test Util.Beans.Objects.Get_Value",
                       Test_Get_Value'Access);
      Caller.Add_Test (Suite, "Test Util.Beans.Objects.Get_Value (default)",
                       Test_Get_Value_Default'Access);
      Caller.Add_Test (Suite, "Test Util.Beans.Objects for loop iterator",
                       Test_For_Loop_Iterator'Access);
      Caller.Add_Test (Suite, "Test Util.Beans.Objects Is_Bean/Has_Value",
                       Test_Bean_Access'Access);
      Caller.Add_Test (Suite, "Test Util.Beans.Objects.Set_Value",
                       Test_Set_Value'Access);
      Caller.Add_Test (Suite, "Test Util.Beans.Objects.&",
                       Test_And_Operator'Access);
      Caller.Add_Test (Suite, "Test Util.Beans.Objects.To_Blob",
                       Test_Blob'Access);
   end Add_Tests;

   --  ------------------------------
   --  Test the creation, initialization and retrieval of objects holding arrays.
   --  ------------------------------
   procedure Test_Is_Array (T : in out Test) is
      List  : Object_Array (1 .. 10);
      Value : Object;
   begin
      for I in List'Range loop
         List (I) := To_Object (I);
      end loop;
      Value := To_Object (List);
      T.Assert (not Is_Null (Value), "Array object must not be null");
      T.Assert (not Is_Empty (Value), "Array object must not be empty");
      T.Assert (Is_Array (Value), "Array object must be an array");
      for I in List'Range loop
         T.Assert (not Is_Array (List (I)), "Is_Array returned true for non array object");
      end loop;
      T.Assert (not Is_Array (Null_Object), "The Null_Object is not an array");
   end Test_Is_Array;

   --  ------------------------------
   --  Test the Get_Count operation.
   --  ------------------------------
   procedure Test_Get_Count (T : in out Test) is
      List  : Object_Array (1 .. 10);
      Value : Object;
   begin
      for I in List'Range loop
         List (I) := To_Object (I);
      end loop;
      Value := To_Object (List);
      Util.Tests.Assert_Equals (T, List'Length, Get_Count (Value), "Get_Count is invalid");
      Util.Tests.Assert_Equals (T, 0, Get_Count (Null_Object), "Get_Count is invalid");
   end Test_Get_Count;

   --  ------------------------------
   --  Test the Get_Value operation.
   --  ------------------------------
   procedure Test_Get_Value (T : in out Test) is
      List  : Object_Array (1 .. 10);
      Value : Object;
      Item  : Object;
   begin
      for I in List'Range loop
         List (I) := To_Object (I);
      end loop;
      Value := To_Object (List);
      for I in 1 .. Get_Count (Value) loop
         Item := Get_Value (Value, I);
         T.Assert (not Is_Null (Item), "Item at " & Positive'Image (I) & " is null");
      end loop;
   end Test_Get_Value;

   --  ------------------------------
   --  Test the Get_Value operation with a default value.
   --  ------------------------------
   procedure Test_Get_Value_Default (T : in out Test) is
      Value : constant Object := Maps.Create;
   begin
      Set_Value (Value, "username", To_Object (String '("joe")));
      Set_Value (Value, "age", To_Object (Integer (32)));
      Set_Value (Value, "admin", To_Object (True));

      --  Existing values are returned and converted.
      Util.Tests.Assert_Equals (T, "joe",
                                Get_String (Value, "username", "unknown"));
      Util.Tests.Assert_Equals (T, 32, Get_Integer (Value, "age", 0));
      T.Assert (Get_Boolean (Value, "admin", False), "admin must be true");

      --  Missing names return the default value.
      Util.Tests.Assert_Equals (T, "unknown",
                                Get_String (Value, "missing", "unknown"));
      Util.Tests.Assert_Equals (T, 7, Get_Integer (Value, "missing", 7));
      T.Assert (Get_Boolean (Value, "missing", True), "default must be true");
      Util.Tests.Assert_Equals (T, 42,
                                To_Integer (Get_Value (Value, "missing",
                                                       To_Object (Integer (42)))));

      --  A non bean object also returns the default value.
      declare
         Not_A_Bean : constant Object := To_Object (Integer (1));
      begin
         Util.Tests.Assert_Equals (T, "dflt",
                                   Get_String (Not_A_Bean, "name", "dflt"));
         Util.Tests.Assert_Equals (T, 9, Get_Integer (Not_A_Bean, "name", 9));
         T.Assert (not Get_Boolean (Not_A_Bean, "name", False),
                   "default must be false");
      end;
   end Test_Get_Value_Default;

   --  ------------------------------
   --  Test the Ada 2022 for loop iteration over an object.
   --  ------------------------------
   procedure Test_For_Loop_Iterator (T : in out Test) is
      Value : constant Object := Maps.Create;
      Count : Natural := 0;
      Sum   : Natural := 0;
   begin
      Set_Value (Value, "a", To_Object (Integer (1)));
      Set_Value (Value, "b", To_Object (Integer (2)));
      Set_Value (Value, "c", To_Object (Integer (3)));

      --  Ada 2022 generalized iteration over the iterator (Iterable aspect).
      for E of Iterators.First (Value) loop
         Count := Count + 1;
         Sum := Sum + To_Integer (E);
      end loop;
      Util.Tests.Assert_Equals (T, 3, Count, "Wrong element count in for loop");
      Util.Tests.Assert_Equals (T, 6, Sum, "Wrong element sum in for loop");

      --  Ada 2012 style iterator object (Iterate function in the child package).
      declare
         package OII renames
           Util.Beans.Objects.Iterators.Interfaces.Object_Iterator_Interfaces;
         It  : constant OII.Forward_Iterator'Class
           := Util.Beans.Objects.Iterators.Interfaces.Iterate (Value);
         Pos : Iterators.Iterator := It.First;
      begin
         Count := 0;
         while Iterators.Has_Element (Pos) loop
            Count := Count + 1;
            Pos := It.Next (Pos);
         end loop;
         Util.Tests.Assert_Equals (T, 3, Count, "Wrong element count in Iterate");
      end;

      --  The classic while loop still works.
      declare
         Iter : Iterators.Iterator := Iterators.First (Value);
      begin
         Count := 0;
         while Iterators.Has_Element (Iter) loop
            Count := Count + 1;
            Iterators.Next (Iter);
         end loop;
         Util.Tests.Assert_Equals (T, 3, Count, "Wrong element count in while loop");
      end;
   end Test_For_Loop_Iterator;

   --  ------------------------------
   --  Test the Is_Bean, Has_Value and Set_Value_Or_Raise operations.
   --  ------------------------------
   procedure Test_Bean_Access (T : in out Test) is
      Value      : constant Object := Maps.Create;
      Not_A_Bean : constant Object := To_Object (Integer (1));
   begin
      T.Assert (Is_Bean (Value), "Map object must be a bean");
      T.Assert (not Is_Bean (Not_A_Bean), "Integer object must not be a bean");
      T.Assert (not Is_Bean (Null_Object), "Null object must not be a bean");

      T.Assert (not Has_Value (Value, "username"), "username must not exist");
      Set_Value (Value, "username", To_Object (String '("joe")));
      T.Assert (Has_Value (Value, "username"), "username must exist");
      T.Assert (not Has_Value (Value, "missing"), "missing must not exist");
      T.Assert (not Has_Value (Not_A_Bean, "username"),
                "A non bean object has no value");

      Set_Value_Or_Raise (Value, "age", To_Object (Integer (32)));
      Util.Tests.Assert_Equals (T, 32, To_Integer (Get_Value (Value, "age")));

      begin
         Set_Value_Or_Raise (Not_A_Bean, "age", To_Object (Integer (1)));
         T.Fail ("Conversion_Error not raised for a non bean object");
      exception
         when Conversion_Error =>
            null;
      end;
   end Test_Bean_Access;

   --  ------------------------------
   --  Test the Set_Value operation.
   --  ------------------------------
   procedure Test_Set_Value (T : in out Test) is
      Value : constant Object := Maps.Create;
   begin
      Set_Value (Value, "username", To_Object (String '("joe")));
      Set_Value (Value, "age", To_Object (Integer (32)));
      Util.Tests.Assert_Equals (T, "joe", To_String (Get_Value (Value, "username")));
      Util.Tests.Assert_Equals (T, 32, To_Integer (Get_Value (Value, "age")));
   end Test_Set_Value;

   --  ------------------------------
   --  Test the "&" operator.
   --  ------------------------------
   procedure Test_And_Operator (T : in out Test) is
      S1 : constant Object := To_Object (Wide_Wide_String '("wide hello"));
      S2 : constant Object := To_Object (String '("normal hello"));
      S3 : constant Object := To_Object (String '(" "));
      I1 : constant Object := To_Object (Integer '(12345));
      R  : Object;
   begin
      R := S1 & S3 & I1 & S3 & S2;
      Util.Tests.Assert_Equals (T, "wide hello 12345 normal hello", To_String (R));
   end Test_And_Operator;

   --  ------------------------------
   --  Test the Blob bean.
   --  ------------------------------
   procedure Test_Blob (T : in out Test) is
      Blob  : constant Util.Blobs.Blob_Ref := Util.Blobs.Create_Blob (Size => 10);
      R     : Object;
      Blob2 : Util.Blobs.Blob_Ref;
   begin
      R := To_Object (Blob);
      T.Assert (not Is_Null (R), "Is_Null must be false");
      Blob2 := To_Blob (R);
      T.Assert (not Blob2.Is_Null, "Blob2 must not be null");
   end Test_Blob;

end Util.Beans.Objects.Tests;
