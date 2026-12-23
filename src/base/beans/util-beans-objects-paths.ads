-----------------------------------------------------------------------
--  util-beans-objects-paths -- Dot-path navigation in object trees
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

--  == Dot-path navigation ==
--  The `Util.Beans.Objects.Paths` package navigates an `Object` tree by using a
--  dot-separated path, similar to a simple JSONPath.  It works on any bean tree,
--  in particular on the object tree built by `Util.Serialize.IO.JSON`.
--
--  A path is made of segments separated by a dot (`.`).  Each segment is the name
--  of a property of a map/bean object.  When the current object is an array, a
--  segment made only of digits selects the array element, starting at 0:
--
--    db.host            the "host" property of the "db" object
--    servers.0.name     the "name" property of the first "servers" element
--    a\.b.c             the "c" property of the "a.b" object ('\' escapes the dot)
--
--  Example:
--
--    with Util.Serialize.IO.JSON;
--    with Util.Beans.Objects.Paths;
--    ...
--    declare
--       Root : Util.Beans.Objects.Object;
--    begin
--       Util.Serialize.IO.JSON.Read ("config.json", Root);
--       Put_Line (Util.Beans.Objects.Paths.Get_String (Root, "db.host",
--                                                      "localhost"));
--       Put_Line (Util.Beans.Objects.Paths.Get_Integer (Root, "db.port", 5432)'Image);
--    end;
--
--  When a segment is missing, or the current object does not have the expected
--  kind (a name on an array, an index on a map), the navigation stops and the
--  operations return the null object or the default value.  Only a final value
--  that exists but cannot be converted raises an exception: **Conversion_Error**
--  (a malformed number or boolean string raises **Constraint_Error**).
--
--  Note: in this package, `Get_Value (Root, Path)` and `Has_Value (Root, Path)`
--  hide the homonymous operations of `Util.Beans.Objects`.  Use the qualified name
--  `Util.Beans.Objects.Get_Value (Value, Name)` when the single name variant is
--  needed.
package Util.Beans.Objects.Paths is

   --  Get the object identified by the dot-separated path.
   --  Returns the null object if a segment is missing or has the wrong kind.
   function Get_Value (Root : in Object;
                       Path : in String) return Object;

   --  Returns True if the path identifies an existing non-null object.
   function Has_Value (Root : in Object;
                       Path : in String) return Boolean;

   --  Get the object identified by the path and convert it to a string.
   --  Returns **Default** if the path does not identify an object.
   --  Raises **Conversion_Error** if the object cannot be converted to a string.
   function Get_String (Root    : in Object;
                        Path    : in String;
                        Default : in String) return String;

   --  Get the object identified by the path and convert it to an integer.
   --  Returns **Default** if the path does not identify an object.
   --  Raises **Conversion_Error** if the object cannot be converted to an integer.
   function Get_Integer (Root    : in Object;
                         Path    : in String;
                         Default : in Integer) return Integer;

   --  Get the object identified by the path and convert it to a boolean.
   --  Returns **Default** if the path does not identify an object.
   --  Raises **Conversion_Error** if the object cannot be converted to a boolean.
   function Get_Boolean (Root    : in Object;
                         Path    : in String;
                         Default : in Boolean) return Boolean;

end Util.Beans.Objects.Paths;
