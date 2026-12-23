-----------------------------------------------------------------------
--  bean_access -- Safe access to Ada bean properties
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Text_IO;
with Util.Beans.Objects;
with Util.Beans.Objects.Iterators;
with Util.Beans.Objects.Maps;

--  Example of safe access to bean properties: check a name with `Has_Value`,
--  read properties with the defaulted `Get_String`/`Get_Integer`/`Get_Boolean`
--  operations, set them with `Set_Value_Or_Raise`, and iterate over a map
--  bean with the Ada 2022 `for ... of` loop.
procedure Bean_Access is

   package UBO renames Util.Beans.Objects;

   procedure Show (Person : in UBO.Object);

   procedure Show (Person : in UBO.Object) is
   begin
      --  Read properties, using the default value when the name is missing.
      Ada.Text_IO.Put_Line ("name  = " & UBO.Get_String (Person, "name", "unknown"));
      Ada.Text_IO.Put_Line ("age   = " & UBO.Get_Integer (Person, "age", 0)'Image);
      Ada.Text_IO.Put_Line ("admin = "
                            & UBO.Get_Boolean (Person, "admin", False)'Image);

      --  Check that a property exists and holds a non-null value.
      if UBO.Has_Value (Person, "email") then
         Ada.Text_IO.Put_Line ("email = " & UBO.Get_String (Person, "email", ""));
      else
         Ada.Text_IO.Put_Line ("email = <none>");
      end if;
   end Show;

begin
   declare
      Person : constant UBO.Object := UBO.Maps.Create;
   begin
      --  Set_Value_Or_Raise raises Conversion_Error if the object is not a bean.
      UBO.Set_Value_Or_Raise (Person, "name", UBO.To_Object (String '("John")));
      UBO.Set_Value_Or_Raise (Person, "age", UBO.To_Object (Integer (32)));
      UBO.Set_Value_Or_Raise (Person, "admin", UBO.To_Object (Boolean (True)));

      Show (Person);

      --  Iterate over the map values with the Ada 2022 for loop.
      Ada.Text_IO.Put_Line ("values:");
      for E of UBO.Iterators.First (Person) loop
         Ada.Text_IO.Put_Line ("  - " & UBO.To_String (E));
      end loop;

      --  The classic while loop also gives access to the key of each entry.
      Ada.Text_IO.Put_Line ("entries:");
      declare
         Iter : UBO.Iterators.Iterator := UBO.Iterators.First (Person);
      begin
         while UBO.Iterators.Has_Element (Iter) loop
            Ada.Text_IO.Put_Line
              ("  " & UBO.Iterators.Key (Iter) & " = "
               & UBO.To_String (UBO.Iterators.Element (Iter)));
            UBO.Iterators.Next (Iter);
         end loop;
      end;
   end;
end Bean_Access;
