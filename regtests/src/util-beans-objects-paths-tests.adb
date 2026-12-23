-----------------------------------------------------------------------
--  util-beans-objects-paths-tests -- Unit tests for dot-path navigation
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Util.Test_Caller;
with Util.Beans.Objects.Maps;
package body Util.Beans.Objects.Paths.Tests is

   package Caller is new Util.Test_Caller (Test, "Beans.Objects.Paths");

   procedure Add_Tests (Suite : in Util.Tests.Access_Test_Suite) is
   begin
      Caller.Add_Test (Suite, "Test Util.Beans.Objects.Paths dot-path navigation",
                       Test_Paths'Access);
   end Add_Tests;

   procedure Test_Paths (T : in out Test) is
      Root : constant Object := Maps.Create;
   begin
      Set_Value (Root, "name", To_Object (String '("demo")));
      declare
         Db : constant Object := Maps.Create;
      begin
         Set_Value (Db, "host", To_Object (String '("localhost")));
         Set_Value (Db, "port", To_Object (Integer (5432)));
         Set_Value (Db, "tls", To_Object (True));
         Set_Value (Root, "db", Db);
      end;
      declare
         Servers : Object_Array (1 .. 2);
         S1      : constant Object := Maps.Create;
         S2      : constant Object := Maps.Create;
      begin
         Set_Value (S1, "name", To_Object (String '("s1")));
         Set_Value (S2, "name", To_Object (String '("s2")));
         Servers (1) := S1;
         Servers (2) := S2;
         Set_Value (Root, "servers", To_Object (Servers));
      end;
      declare
         Ab : constant Object := Maps.Create;
      begin
         Set_Value (Ab, "c", To_Object (Integer (42)));
         Set_Value (Root, "a.b", Ab);
      end;

      --  Simple and nested navigation.
      Util.Tests.Assert_Equals (T, "demo", Get_String (Root, "name", ""),
                                "Invalid name");
      Util.Tests.Assert_Equals (T, "localhost", Get_String (Root, "db.host", ""),
                                "Invalid db.host");
      Util.Tests.Assert_Equals (T, 5432, Get_Integer (Root, "db.port", 0),
                                "Invalid db.port");
      T.Assert (Get_Boolean (Root, "db.tls", False), "Invalid db.tls");
      T.Assert (Has_Value (Root, "db.host"), "db.host must exist");
      T.Assert (not Has_Value (Root, "db.missing"), "db.missing must not exist");

      --  Array navigation with 0-based index.
      Util.Tests.Assert_Equals (T, "s1", Get_String (Root, "servers.0.name", ""),
                                "Invalid servers.0.name");
      Util.Tests.Assert_Equals (T, "s2", Get_String (Root, "servers.1.name", ""),
                                "Invalid servers.1.name");

      --  Escaped dot in a property name.
      Util.Tests.Assert_Equals (T, 42, Get_Integer (Root, "a\.b.c", 0),
                                "Invalid a\.b.c");

      --  Missing paths return the default value.
      Util.Tests.Assert_Equals (T, "?", Get_String (Root, "db.missing.deep", "?"),
                                "Missing path must return the default");
      Util.Tests.Assert_Equals (T, 7, Get_Integer (Root, "missing", 7),
                                "Missing path must return the default");
      T.Assert (Get_Boolean (Root, "x.y", True),
                "Missing path must return the default");
      T.Assert (Is_Null (Get_Value (Root, "missing.path")),
                "Missing path must be the null object");
      T.Assert (Is_Null (Get_Value (Root, "")),
                "Empty path must be the null object");

      --  Wrong kind: index out of range, name on an array, index on a map.
      Util.Tests.Assert_Equals (T, "?", Get_String (Root, "servers.5.name", "?"),
                                "Index out of range must return the default");
      T.Assert (Is_Null (Get_Value (Root, "servers.name")),
                "Name on an array must be the null object");
      T.Assert (Is_Null (Get_Value (Root, "db.0")),
                "Index on a map must be the null object");

      --  An existing value that cannot be converted raises Conversion_Error.
      begin
         Util.Tests.Assert_Equals (T, 0, Get_Integer (Root, "db.host", 0),
                                   "Invalid conversion");
         T.Fail ("Conversion_Error not raised for db.host as integer");
      exception
         when Conversion_Error | Constraint_Error =>
            null;
      end;
   end Test_Paths;

end Util.Beans.Objects.Paths.Tests;
